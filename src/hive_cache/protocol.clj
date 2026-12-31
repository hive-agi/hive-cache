;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-cache.protocol
  "L0 — Pure ADTs and IHiveCache protocol for hive-cache layer.

   Stratified: zero I/O, zero state, zero atoms.
   All time injection via now-ms parameter (DIP axiom — never call java.time
   or System/currentTimeMillis here; caller injects via hive-ttracking facade).

   Canonical reference for downstream layers:
     L1  hive-cache.config   — defconfig TTL/eviction schema
     L2  hive-cache.core     — atom + core.cache impl, with-single-flight
     L3  hive-cache.events   — invalidation event subscriptions
     L3  hive-cache.interceptor — cache-around tool interceptor

   ADTs (hive-dsl.adt conventions):
     CacheKey     — discriminated by domain (:memory|:kanban|:kg)
                    :memory variant carries :embedding-model for Chroma isolation
     CacheEntry   — stored value with TTL metadata and hit counter
     CacheLookup  — closed result taxonomy :hit|:miss|:stale|:error

   Protocol:
     IHiveCache   — unified interface

   Freshness:
     fresh?       — pure TTL predicate; clock injected by caller (DIP)"
  (:require [hive-dsl.adt :refer [defadt]]
            [hive-dsl.result.taxonomy :as taxonomy]
            [clojure.spec.alpha :as s]))

;; =============================================================================
;; Error Taxonomy — cache-specific categories
;; =============================================================================

(taxonomy/register!
 #{:cache/lookup-error
   :cache/store-error
   :cache/invalidation-error
   :cache/backend-unavailable
   :cache/key-malformed})

;; =============================================================================
;; CacheKey ADT — discriminated by domain
;; =============================================================================

(defadt CacheKey
  "Cache key discriminated by domain.

   :cache-key/memory   — carries :embedding-model for Chroma model-version isolation.
                         Invalidated by corpus-version bump on :memory/added events.
   :cache-key/kanban   — keyed by project scope + op. Invalidated on :kanban/* events.
   :cache-key/kg       — keyed by KG traversal op + scope. Invalidated on :kg/* events.
   :cache-key/detector — carto detector results. Keyed by detector-name +
                         scope + args-digest + corpus-version. Invalidated on
                         :carto/scan-finished (corpus bump) or scope-targeted
                         invalidate-ns from L3 events."
  [:cache-key/memory   {:op              string?
                        :args-digest     string?
                        :scope           string?
                        :corpus-version  string?
                        :embedding-model string?}]
  [:cache-key/kanban   {:op              string?
                        :args-digest     string?
                        :scope           string?
                        :corpus-version  string?}]
  [:cache-key/kg       {:op              string?
                        :args-digest     string?
                        :scope           string?
                        :corpus-version  string?}]
  [:cache-key/detector {:detector-name  string?
                        :args-digest    string?
                        :scope          string?
                        :corpus-version string?}])

;; =============================================================================
;; CacheEntry ADT — stored value + TTL metadata
;; =============================================================================

(defadt CacheEntry
  "Stored cache entry. Single-variant product type (hive-dsl.adt convention).

   :value      — the cached computation result (any Clojure value)
   :stored-at  — epoch-ms of storage; injected by caller via hive-ttracking/now-ms
   :ttl-ms     — positive lifetime in milliseconds; defaults from L1 defconfig
                 (:memory 300000, :kanban 60000, :kg 30000)
   :hits       — warm-path access counter for LRU/LFU eviction priority"
  [:cache-entry/v {:value        any?
                   :stored-at    int?
                   :ttl-ms       pos-int?
                   :hits         nat-int?}])

(defn make-cache-entry
  "Convenience constructor for CacheEntry.
   stored-at injected by caller — NEVER call System/currentTimeMillis here (DIP)."
  [value stored-at ttl-ms]
  (cache-entry :cache-entry/v
               {:value     value
                :stored-at stored-at
                :ttl-ms    ttl-ms
                :hits      0}))

;; =============================================================================
;; CacheLookup ADT — closed lookup result taxonomy
;; =============================================================================

(defadt CacheLookup
  "Closed result taxonomy for cache lookup operations.

   :cache-lookup/hit    — found and TTL-fresh; :entry is the CacheEntry ADT value.
   :cache-lookup/miss   — not found (cold path, compute and store).
   :cache-lookup/stale  — found but TTL exceeded; :entry available for stale-serve
                          while recompute runs (background refresh pattern).
   :cache-lookup/error  — lookup threw; :cause is a registered error category keyword."
  [:cache-lookup/hit   {:entry cache-entry?}]
  :cache-lookup/miss
  [:cache-lookup/stale {:entry cache-entry?}]
  [:cache-lookup/error {:cause keyword?}])

;; =============================================================================
;; IHiveCache Protocol — unified cache interface
;;
;; =============================================================================

(defprotocol IHiveCache
  "Unified cache protocol for the hive ecosystem.

   Contract invariants (all implementations must honour):
   - lookup         : TOTAL — always returns CacheLookup ADT, never throws
   - store          : idempotent key semantics (overwrite on re-store)
   - invalidate-key : idempotent — no-op if key absent, never throws
   - invalidate-ns  : bulk evict by domain/scope prefix (namespace-level)
   - stats          : returns plain map {:size :hits :misses :evictions}

   Single-flight (thundering-herd prevention) wraps this protocol at L2
   via hive-cache.core/with-single-flight — NOT part of the protocol itself.

   Event invalidation subscriptions wire against this protocol at L3
   via hive-cache.events — NOT part of the protocol itself."
  (lookup
    [this k]
    "Look up CacheKey k. Returns CacheLookup ADT (:hit|:miss|:stale|:error).
     TOTAL: catches all exceptions and returns :cache-lookup/error.")
  (store
    [this k v ttl-ms]
    "Store value v under CacheKey k with ttl-ms lifetime. Returns nil.
     Overwrites existing entry if present (idempotent key semantics).")
  (invalidate-key
    [this k]
    "Evict the single entry for CacheKey k. Idempotent — no-op if absent.")
  (invalidate-ns
    [this ns-prefix]
    "Bulk evict all entries whose domain matches ns-prefix.
     ns-prefix: keyword — one of :memory, :kanban, :kg, :detector.
     Always pass a keyword; L3 event handlers must not pass raw strings.
     Used by L3 event handlers for domain-wide invalidation.")
  (stats
    [this]
    "Return cache stats map.
     Shape: {:size nat-int? :hits nat-int? :misses nat-int? :evictions nat-int?}"))

;; =============================================================================
;; Freshness Predicate — pure, clock injected (DIP)
;; =============================================================================

(defn fresh?
  "Pure TTL freshness predicate.

   entry   — CacheEntry ADT value or any map with :stored-at (int?) and :ttl-ms (pos-int?).
   now-ms  — current epoch milliseconds. MUST be injected by caller.
             NEVER call System/currentTimeMillis or java.time inside this fn (DIP axiom).
             Obtain via: (hive-ttracking.facade/now-ms) at the call site.

   Returns true  iff (now-ms - stored-at) < ttl-ms  (strictly within window).
   Returns false for any nil, non-numeric, or zero-TTL fields (safe default)."
  [entry now-ms]
  (let [stored-at (:stored-at entry)
        ttl-ms    (:ttl-ms entry)]
    (boolean
     (and (integer? now-ms)
          (integer? stored-at)
          (integer? ttl-ms)
          (pos? ttl-ms)
          (< (- now-ms stored-at) ttl-ms)))))

;; =============================================================================
;; Spec / boundary instrumentation
;; =============================================================================

;; ADT type predicates — generated by defadt macro from names above
(s/def ::cache-key    cache-key?)
(s/def ::cache-entry  cache-entry?)
(s/def ::cache-lookup cache-lookup?)

;; Primitive arg specs
(s/def ::now-ms   integer?)
(s/def ::ttl-ms   pos-int?)

;; Stats map spec — flat counters required; :by-domain breakdown optional
;; :by-domain is populated by L2 core.clj; L3 metrics events read it for per-domain telemetry.
;; Shape when present: {:memory {:size :hits :misses :evictions} :kanban {...} :kg {...}}
(s/def ::size      nat-int?)
(s/def ::hits      nat-int?)
(s/def ::misses    nat-int?)
(s/def ::evictions nat-int?)
(s/def ::domain-stats (s/keys :req-un [::size ::hits ::misses ::evictions]))
(s/def ::by-domain (s/map-of #{:memory :kanban :kg :detector} ::domain-stats))
(s/def ::stats-map (s/keys :req-un [::size ::hits ::misses ::evictions]
                           :opt-un [::by-domain]))
