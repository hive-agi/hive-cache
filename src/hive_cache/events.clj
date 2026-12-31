;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-cache.events
  "L3 — Event-driven invalidation wiring for hive-cache layer.

   Subscribes to upstream lifecycle events on the hive.events bus and
   translates them into IHiveCache invalidate-ns / invalidate-key calls
   against the default cache singleton.

   Wiring is best-effort: every handler swallows resolve-failures so
   carto/memory paths stay alive when the cache is not loaded.

   Subscribed events
   ──────────────────
   :carto/scan-finished  → invalidate-ns :detector
                           (scope-aware bump tracked via corpus-version atom
                            owned by L2; mass eviction fallback is the
                            simplest correct invalidation)
   :memory/added         → invalidate-ns :memory  (corpus-version bump)
   :memory/edited        → invalidate-ns :memory
   :memory/deleted       → invalidate-ns :memory
   :kanban/created       → invalidate-ns :kanban
   :kanban/updated       → invalidate-ns :kanban
   :kanban/deleted       → invalidate-ns :kanban
   :kg/edge-added        → invalidate-ns :kg
   :kg/snapshot          → invalidate-ns :kg

   Idempotency
   ────────────
   register-handlers! is safe to call repeatedly — re-frame's
   register-handler! replaces same-id handlers atomically, so
   reload-all does not double-fire."
  (:require [hive.events                      :as ev]
            [hive-cache.atom-impl   :as ai]
            [hive-cache.protocol    :as p]
            [taoensso.timbre                  :as log]
            [hive-dsl.result :refer [rescue]]))

;; =============================================================================
;; Helpers
;; =============================================================================

;; =============================================================================
;; Corpus versions — per-domain monotonic counters bumped on invalidation.
;; Embedded into CacheKey :corpus-version field at construction time so that
;; stale keys can never hit a refreshed bucket even if eviction races with
;; concurrent computes. Pure atoms; no clock dependency.
;; =============================================================================

(def ^:private corpus-versions
  (atom {:memory   "0"
         :kanban   "0"
         :kg       "0"
         :detector "0"}))

(defn current-corpus-version
  "Return the current corpus-version string for `domain`.

   Stable between invalidations — callers building CacheKey values
   should snapshot this once when computing the key."
  [domain]
  (get @corpus-versions domain "0"))

(defn- bump-corpus-version!
  "Atomic monotonic bump. New value = (str (inc (parse old))). Keys
   capture the old value, so any in-flight lookup sees a miss after
   bump+evict — preventing post-invalidation hit on a stale entry."
  [domain]
  (swap! corpus-versions update domain
         (fn [v]
           (str (inc (rescue 0
                       (Long/parseLong (or v "0"))))))))

(def ^:private detector-corpus-versions
  "Per-scope corpus version for the :detector domain. Footprint-aware
   refinement (Step 1b) — `:carto/scan-finished` for project-id P bumps
   only `(get-in @detector-corpus-versions P)`, leaving other scopes'
   detector caches intact.

   Cache keys for the detector domain encode `(global / scope)` as their
   corpus-version field; either bump invalidates."
  (atom {}))

(defn current-detector-version
  "Current per-scope detector corpus version (string). Defaults to \"0\"
   when the scope hasn't been invalidated yet."
  [scope]
  (get @detector-corpus-versions (str scope) "0"))

(defn- bump-detector-version!
  "Atomic monotonic bump for a single scope's detector cache. Same
   string-int contract as bump-corpus-version!."
  [scope]
  (let [s (str scope)]
    (swap! detector-corpus-versions update s
           (fn [v]
             (str (inc (rescue 0
                         (Long/parseLong (or v "0")))))))))

(defn invalidate-detector-scope!
  "Synchronously invalidate the detector cache for a single `scope` by
   bumping its per-scope corpus version. Bus-independent: the scan/sync
   completion path calls this directly so the next detector run for `scope`
   recomputes, without depending on async event-bus delivery."
  [scope]
  (bump-detector-version! scope)
  nil)

(defn- safe-invalidate-ns!
  "Invalidate domain on the default cache impl. Swallows all errors —
   invalidation is best-effort and must never break the upstream emitter."
  [domain]
  (try
    (p/invalidate-ns (ai/default-impl) domain)
    (bump-corpus-version! domain)
    (catch Throwable t
      (log/debug t "cache invalidate-ns failed" domain))))

(defn- handler-fn
  "Build a re-frame-style :event-fx handler that invalidates the named
   domain. cofx and event payload are ignored — bulk eviction is
   correctness-by-mass-action."
  [domain]
  (fn [_cofx _event]
    (safe-invalidate-ns! domain)
    {}))

(defn- scan-finished-handler
  "Custom :carto/scan-finished handler — bumps the per-scope detector
   version for the project-id in the payload. Falls back to mass-evict
   when the payload lacks `:project-id` (back-compat)."
  [_cofx [_event-kw payload]]
  (let [scope (some-> payload :project-id str not-empty)]
    (try
      (if scope
        (bump-detector-version! scope)
        (safe-invalidate-ns! :detector))
      (catch Throwable t
        (log/debug t "scan-finished-handler failed" scope))))
  {})

;; =============================================================================
;; Registration
;; =============================================================================

(def ^:private subscriptions
  "Event keyword → cache domain to invalidate. Closed table — extend here
   when adding new domains. Source of truth for tests.

   `:carto/scan-finished` is intentionally absent — it has a custom
   scope-aware handler (`scan-finished-handler`) that bumps only the
   project-id's per-scope detector version instead of mass-evicting the
   entire `:detector` domain (Step 1b)."
  {:memory/added        :memory
   :memory/edited       :memory
   :memory/deleted      :memory
   :kanban/created      :kanban
   :kanban/updated      :kanban
   :kanban/deleted      :kanban
   :kg/edge-added       :kg
   :kg/snapshot         :kg})

(defn register-handlers!
  "Register cache invalidation handlers with the hive.events bus.

   Idempotent — safe across :reload-all. Returns the count of handlers
   wired. Logs once per failure category but never throws."
  []
  (let [n (atom 0)]
    (doseq [[event-kw domain] subscriptions]
      (try
        (ev/reg-event-fx event-kw (handler-fn domain))
        (swap! n inc)
        (catch Throwable t
          (log/debug t "register-handlers! failed for" event-kw))))
    ;; Custom scope-aware handler for :carto/scan-finished (Step 1b).
    (try
      (ev/reg-event-fx :carto/scan-finished scan-finished-handler)
      (swap! n inc)
      (catch Throwable t
        (log/debug t "register-handlers! failed for :carto/scan-finished")))
    @n))

(defn unregister-handlers!
  "Remove cache invalidation handlers. Test/dev hook."
  []
  (doseq [event-kw (keys subscriptions)]
    (rescue nil
      (ev/remove-handler! event-kw)))
  (rescue nil
    (ev/remove-handler! :carto/scan-finished))
  nil)

;; =============================================================================
;; Init guard — register on namespace load (defonce)
;; =============================================================================

(defonce ^:private ^:no-doc _wired?
  (do (register-handlers!) true))