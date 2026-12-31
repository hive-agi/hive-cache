;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-cache.atom-impl
  "L2 — Default IHiveCache implementation backed by per-domain bounded-cache atoms.

   Stratified placement: effectful (atoms + cache mechanics), no event
   subscriptions and no domain knowledge beyond the closed domain enum.
   L3 (cache.events) wires invalidation; the impl just exposes the verbs.

   One bounded-cache atom per domain (:memory :kanban :kg :detector). This
   gives true namespace eviction (`invalidate-ns`) at O(1) by reset!-ing the
   single bucket, and clean per-domain stats without re-scanning a flat map.

   Lookup contract: TOTAL — every error path returns :cache-lookup/error
   with a registered taxonomy keyword. Caller never sees a thrown exception.

   Single-flight is layered over this protocol at the call site via
   hive-cache.core/with-single-flight; the impl is intentionally
   single-flight-naive."
  (:require [clojure.core.cache.wrapped :as cw]
            [hive-dsl.adt                  :as adt]
            [hive-cache.config   :as config]
            [hive-cache.core     :as cache-core]
            [hive-cache.protocol :as p]
            [hive-dsl.result :refer [rescue]]))

;; =============================================================================
;; Domain extraction
;; =============================================================================

(def ^:private domain-of
  "Map ADT key to closed domain enum. Source of truth for invalidate-ns."
  {:cache-key/memory   :memory
   :cache-key/kanban   :kanban
   :cache-key/kg       :kg
   :cache-key/detector :detector})

(defn- key-domain
  "Extract the closed-enum domain keyword from a CacheKey ADT value.
   Returns nil for malformed inputs — callers route to :error."
  [k]
  (when (map? k)
    (get domain-of (adt/adt-variant k))))

;; =============================================================================
;; Stats counters
;; =============================================================================

(defn- empty-domain-stats []
  {:size 0 :hits 0 :misses 0 :evictions 0})

(defn- empty-stats []
  (into {} (map (fn [d] [d (empty-domain-stats)])) (vals domain-of)))

(defn- bump!
  "Atomically increment a counter for domain. fkey is :hits | :misses | :evictions."
  [stats-atom domain fkey]
  (swap! stats-atom update-in [domain fkey] (fnil inc 0)))

;; =============================================================================
;; Implementation
;; =============================================================================

(defrecord HiveCache [buckets stats clock-fn]
  p/IHiveCache
  (lookup [_ k]
    (try
      (let [domain (key-domain k)
            bucket (get buckets domain)]
        (cond
          (nil? domain)
          (p/cache-lookup :cache-lookup/error {:cause :cache/key-malformed})

          (nil? bucket)
          (p/cache-lookup :cache-lookup/error {:cause :cache/backend-unavailable})

          :else
          (let [entry (cw/lookup bucket k)]
            (cond
              (nil? entry)
              (do (bump! stats domain :misses)
                  (p/cache-lookup :cache-lookup/miss))

              (p/fresh? entry (clock-fn))
              (do (bump! stats domain :hits)
                  (p/cache-lookup :cache-lookup/hit {:entry entry}))

              :else
              (do (bump! stats domain :misses)
                  (p/cache-lookup :cache-lookup/stale {:entry entry}))))))
      (catch Throwable _
        (p/cache-lookup :cache-lookup/error {:cause :cache/lookup-error}))))

  (store [_ k v ttl-ms]
    (rescue nil
      (when-let [domain (key-domain k)]
              (when-let [bucket (get buckets domain)]
                (let [entry (p/make-cache-entry v (clock-fn) ttl-ms)]
                  (cw/miss bucket k entry)
                  (swap! stats assoc-in [domain :size] (count @bucket)))))
      nil))

  (invalidate-key [_ k]
    (rescue nil
      (when-let [domain (key-domain k)]
              (when-let [bucket (get buckets domain)]
                (when (cw/has? bucket k)
                  (cw/evict bucket k)
                  (bump! stats domain :evictions)
                  (swap! stats assoc-in [domain :size] (count @bucket)))))
      nil))

  (invalidate-ns [_ ns-prefix]
    (rescue nil
      (let [domain (cond-> ns-prefix (string? ns-prefix) keyword)]
              (when-let [bucket (get buckets domain)]
                (let [evicted (count @bucket)]
                  (swap! bucket empty)
                  (swap! stats update domain
                         (fn [s] (-> s
                                     (assoc :size 0)
                                     (update :evictions (fnil + 0) evicted)))))))
      nil))

  (stats [_]
    (let [s @stats
          totals (reduce-kv
                   (fn [acc _ d]
                     (-> acc
                         (update :size      (fnil + 0) (:size d))
                         (update :hits      (fnil + 0) (:hits d))
                         (update :misses    (fnil + 0) (:misses d))
                         (update :evictions (fnil + 0) (:evictions d))))
                   {:size 0 :hits 0 :misses 0 :evictions 0}
                   s)]
      (assoc totals :by-domain s))))

;; =============================================================================
;; Constructor
;; =============================================================================

(defn make-cache
  "Build a default IHiveCache impl from resolved config.

   Opts:
     :config     resolved cache config map (default: (config/get-cache-config))
     :clock-fn   nullary fn returning epoch-ms (default: cache-core/now-ms,
                 already injectable via with-redefs)

   One bounded-cache per domain; sizes/eviction policy come from each
   domain slice in the config."
  ([] (make-cache {}))
  ([{:keys [config clock-fn]
     :or   {clock-fn cache-core/now-ms}}]
   (let [cfg     (or config (config/get-cache-config))
         buckets (into {}
                       (map (fn [domain]
                              (let [d (get cfg domain)]
                                [domain
                                 (cache-core/bounded-cache
                                  {:max-entries (:max-entries d 256)
                                   :eviction    (:eviction d :lru)})])))
                       (vals domain-of))]
     (->HiveCache buckets (atom (empty-stats)) clock-fn))))

;; =============================================================================
;; Default singleton (lazy, hot-reload-safe)
;; =============================================================================

(defonce ^:private default-cache (atom nil))

(defn default-impl
  "Return the process-wide default cache impl, creating on first access.

   Hot-reload safe: defonce of the holder atom; the impl is rebuilt only
   when nil. Tests that need isolation should use (make-cache) directly."
  []
  (or @default-cache
      (swap! default-cache (fn [c] (or c (make-cache))))))

(defn reset-default!
  "Reset the default singleton — for tests + config hot-reload."
  []
  (reset! default-cache nil)
  nil)
