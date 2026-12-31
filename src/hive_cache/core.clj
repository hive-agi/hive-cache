;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-cache.core
  "L2 — concurrency + safety primitives for the hive-cache layer.

   Stratified: pure cache mechanics — no domain knowledge, no protocol ADTs,
   no event subscriptions, no config schema (those live in other layers).

   Deliverables
   ─────────────
   • with-single-flight  — dedup concurrent identical computes (promise registry)
   • bounded-cache       — size-capped LRU / LU cache atom via core.cache
   • cache-gate          — circuit-breaker; skips cache when error-rate > threshold
   • safe-deref          — nil-tolerant atom deref convention

   Clock is injected: `now-ms` is ^:dynamic so callers and tests pin time
   via binding/with-redefs rather than reading JVM statics here."
  (:require [clojure.core.cache.wrapped :as cw]
            [hive.events               :as ev]
            [hive-dsl.result :refer [rescue]]))

;; ============================================================================
;; Clock — injectable, DIP-compliant
;; ============================================================================

(defn ^:dynamic now-ms
  "Current epoch time in milliseconds.
   Override via `with-redefs` in tests to pin time without JVM static access."
  ^long []
  (System/currentTimeMillis))

;; ============================================================================
;; A. with-single-flight
;; ============================================================================

(def ^:private in-flight
  "Promise registry: {key promise}.
   Key inserted before compute; removed in finally after delivery."
  (atom {}))

(defrecord ^:private SFError [cause])

(defn with-single-flight
  "Dedup concurrent computes for the same `key`.

   First caller computes via `compute-fn`; subsequent concurrent callers
   receive the same result by deref-ing the shared promise.

   Thread-safety: swap! atomicity guarantees exactly one caller wins the
   registry slot. Others see the existing promise and block on deref.

   On compute failure: first caller delivers a SFError marker, removes
   the registry entry, and re-throws. Waiters receive the marker and
   throw their own ex-info so the exception is not shared by reference.

   Emits :cache/single-flight-dedup on every dedup (swallowed if bus
   is not wired — following hive-ttracking.events/publish convention)."
  [key compute-fn]
  (let [my-p   (promise)
        ;; swap-vals! returns [old-val new-val]
        old    (first (swap-vals! in-flight
                                  (fn [m]
                                    (if (contains? m key)
                                      m                      ; another in-flight — leave unchanged
                                      (assoc m key my-p))))) ; we're first
        exist  (get old key)]
    (if exist
      ;; ── Waiter path ──────────────────────────────────────────────────────
      (do
        (rescue nil
          (ev/dispatch [:cache/single-flight-dedup {:key key}]))   ; bus not wired — swallow
        (let [v @exist]
          (if (instance? SFError v)
            (throw (ex-info "single-flight compute failed" {:key key} (:cause v)))
            v)))
      ;; ── Compute path ─────────────────────────────────────────────────────
      (try
        (let [result (compute-fn)]
          (deliver my-p result)
          result)
        (catch Throwable t
          (deliver my-p (->SFError t))
          (throw t))
        (finally
          (swap! in-flight dissoc key))))))

;; ============================================================================
;; B. bounded-cache
;; ============================================================================

(defn bounded-cache
  "Return an atom holding a size-capped cache (clojure.core.cache.wrapped).

   Options
   ────────
   :max-entries  — maximum retained entries (default 256)
   :eviction     — :lru (default), :lu, or :lfu
                   :lru uses lru-cache-factory (strict LRU)
                   :lu / :lfu use lu-cache-factory (Least Used; :lfu is alias
                   — core.cache 1.1.234 ships LU, not true LFU)

   Returned atom: interact exclusively via clojure.core.cache.wrapped/*
   functions (lookup, miss, evict, has?, through-cache) — never swap!/reset!
   directly, or LRU bookkeeping breaks.

   Example
   ────────
     (def c (bounded-cache {:max-entries 512}))
     (cw/miss   c :k v)          ; store
     (cw/lookup c :k)            ; retrieve (nil on miss)
     (cw/has?   c :k)            ; membership
     (cw/evict  c :k)            ; explicit eviction"
  ([] (bounded-cache {}))
  ([{:keys [max-entries eviction]
     :or   {max-entries 256 eviction :lru}}]
   (case eviction
     (:lu :lfu) (cw/lu-cache-factory  {} :limit     max-entries)
     (cw/lru-cache-factory {} :threshold max-entries))))

;; ============================================================================
;; C. cache-gate  (circuit-breaker)
;; ============================================================================

(defn- empty-gate-state []
  {:recent-results []   ; ring-buffer of boolean: true=error, false=ok
   :open?          false
   :open-until     nil
   :tripped?       false})

(defn make-cache-gate
  "Create a cache-gate (circuit-breaker) map.

   Options
   ────────
   :threshold  — error rate (0.0–1.0) to trip; default 0.2
   :window     — rolling sample size before threshold applies; default 50
   :window-ms  — duration (ms) gate stays open after tripping; default 30000
   :clock-fn   — nullary fn returning epoch-ms; default `now-ms` (injectable)

   Returns a map {:state atom :threshold :window :window-ms :clock-fn}.

   Usage
   ──────
     (def g (make-cache-gate {}))
     (gate-open?    g)          ; true → skip cache, return :error
     (gate-record!  g error?)   ; record outcome after attempt
     (gate-stats    g)          ; diagnostic snapshot"
  ([] (make-cache-gate {}))
  ([{:keys [threshold window window-ms clock-fn]
     :or   {threshold 0.2 window 50 window-ms 30000 clock-fn now-ms}}]
   {:state     (atom (empty-gate-state))
    :threshold threshold
    :window    window
    :window-ms window-ms
    :clock-fn  clock-fn}))

(defn gate-open?
  "Return true when the circuit is open (cache bypassed).

   Auto-resets once the open window has elapsed (checked lazily on every call)."
  [{:keys [state clock-fn]}]
  (let [{:keys [open? open-until]} @state]
    (if open?
      (if (< (clock-fn) open-until)
        true
        ;; Window expired — close the gate
        (do (swap! state assoc :open? false :open-until nil :tripped? false)
            false))
      false)))

(defn gate-record!
  "Record the outcome of a cache attempt.

   `error?` — true if the attempt produced an error.

   Atomically appends to rolling window (trimmed to :window size) and
   trips the gate when:
     • window is full (sample-count >= :window)  AND
     • error-rate >= :threshold

   On trip: emits :cache/gate-tripped (swallowed if bus not wired)
   and returns :tripped. Otherwise returns nil."
  [{:keys [state threshold window window-ms clock-fn]} error?]
  (let [new-s (swap! state
                     (fn [{:keys [recent-results open?] :as s}]
                       (let [results  (conj recent-results error?)
                             trimmed  (if (> (count results) window)
                                        (subvec (vec results)
                                                (- (count results) window))
                                        results)
                             n        (count trimmed)
                             rate     (if (zero? n)
                                        0.0
                                        (/ (double (count (filter identity trimmed)))
                                           n))
                             trip?    (and (not open?)
                                           (>= n window)
                                           (>= rate threshold))]
                         (cond-> (assoc s :recent-results trimmed :tripped? false)
                           trip? (assoc :open?     true
                                        :open-until (+ (clock-fn) window-ms)
                                        :tripped?   true)))))]
    (when (:tripped? new-s)
      (let [n    (count (:recent-results new-s))
            rate (if (zero? n) 0.0
                     (/ (double (count (filter identity (:recent-results new-s)))) n))]
        (rescue nil
          (ev/dispatch [:cache/gate-tripped {:threshold threshold :rate rate}])))
      :tripped)))

(defn gate-stats
  "Diagnostic snapshot of gate state.
   Returns {:open? :open-until :sample-count :error-rate :threshold}."
  [{:keys [state threshold clock-fn]}]
  (let [{:keys [open? open-until recent-results]} @state
        n    (count recent-results)
        rate (if (zero? n) 0.0
                 (/ (double (count (filter identity recent-results))) n))]
    {:open?        open?
     :open-until   open-until
     :sample-count n
     :error-rate   rate
     :threshold    threshold
     :now-ms       (clock-fn)}))

;; Alias kept for the plan spec (cache-gate == make-cache-gate)
(def cache-gate make-cache-gate)

;; ============================================================================
;; D. safe-deref
;; ============================================================================

(defn safe-deref
  "Nil-tolerant deref for atom refs.
   Returns (deref atom-ref) when non-nil, or nil when atom-ref is nil."
  [atom-ref]
  (some-> atom-ref deref))
