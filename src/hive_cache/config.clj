;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-cache.config
  "L1 — Cache configuration schema and HCR (Hierarchy Context Resolution) resolver.

   PURE CONFIGURATION LAYER. No state, no I/O beyond reading EDN,
   no event subscriptions, no interceptors, no ADT extension.

   Source priority (highest → lowest):
     1. :caller-overrides passed at call-site
     2. child .hive-project.edn :cache block (deepest directory)
     3. ancestor .hive-project.edn :cache blocks (walked up filesystem)
     4. default-cache-config

   Hot-reload safe — no defonce. All vars are plain def, clj-reload compatible.

   Public API:
     (get-cache-config)               → resolved config map
     (get-cache-config {:dir d})      → config starting walk from d
     (get-domain-config domain)       → domain slice with defaults applied
     (get-domain-config domain opts)  → domain slice from specific context
     (cache-enabled? domain)          → boolean shortcut
     (cache-enabled? domain opts)     → boolean shortcut with opts
     (validate-cache-config m)        → {:ok m} | {:err humanized-errors}

   Schema exported as cache-config-schema for L4 property tests."
  (:require [clojure.edn :as edn]
            [malli.core  :as m]
            [malli.error :as me]
            [hive-dsl.result :refer [rescue]]))

;; =============================================================================
;; Canonical Defaults
;; No defonce — hot-reload safe. Override via .hive-project.edn :cache (HCR).
;; =============================================================================

(def default-cache-config
  "All canonical defaults for the cache layer.

   TTL notes:
     :memory   300 000 ms — embedding ~50-200 ms latency → 5 min ROI high
     :kanban    60 000 ms — Datahike filter+sort, moderate freshness need
     :kg        30 000 ms — traversal recomputed often, lower tolerance
     :detector 600 000 ms — carto detectors are expensive (PageRank,
                            BFS taint, struct-dup) and the underlying KG
                            only changes on scan; conservative 10 min.
                            Per-detector overrides live in :detector :tiers
                            (cheap → 60 s; expensive → 600 s).

   corpus-version is NOT here; it is owned by L2 hive-cache.core."
  {:enabled? true
   :memory   {:enabled?          true
              :ttl-ms            300000
              :max-entries       512
              :eviction          :lru
              :invalidation-mode :both
              :embedding-model   "default"}
   :kanban   {:enabled?          true
              :ttl-ms            60000
              :max-entries       256
              :eviction          :lru
              :invalidation-mode :both}
   :kg       {:enabled?          true
              :ttl-ms            30000
              :max-entries       256
              :eviction          :lru
              :invalidation-mode :both}
   :detector {:enabled?          true
              :ttl-ms            600000
              :max-entries       512
              :eviction          :lru
              :invalidation-mode :both
              :tiers             {:cheap     #{:api-bloat :dyn-dispatch
                                               :literal-resolve
                                               :inline-cand :move-cand
                                               :coverage-gap :spec-coverage}
                                  :expensive #{:keystone :struct-dup
                                               :shape-index :purity-taint
                                               :dead-code :churn
                                               :cycle-detect
                                               :protocol-impl-gap
                                               :test-cov}}
              ;; :expensive must exceed the consumer's scheduled sweep period
              ;; (hive-carto's :expensive-period-ms, 900000) or entries expire
              ;; between sweeps and interactive callers pay the detector inline.
              :tier-ttl-ms       {:cheap     60000
                                  :expensive 1800000}}
   :gate     {:threshold  0.2
              :window     50
              :window-ms  30000}})

;; =============================================================================
;; Malli Schema
;; =============================================================================

(def ^:private domain-base-schema
  "Malli schema for :kanban and :kg domain slices (no :embedding-model)."
  [:map {:closed true}
   [:enabled?          :boolean]
   [:ttl-ms            pos-int?]
   [:max-entries       pos-int?]
   [:eviction          [:enum :lru :lfu]]
   [:invalidation-mode [:enum :event :ttl :both]]])

(def ^:private detector-schema
  "Malli schema for :detector domain — adds :tiers + :tier-ttl-ms knobs."
  [:map {:closed true}
   [:enabled?          :boolean]
   [:ttl-ms            pos-int?]
   [:max-entries       pos-int?]
   [:eviction          [:enum :lru :lfu]]
   [:invalidation-mode [:enum :event :ttl :both]]
   [:tiers             [:map {:closed true}
                        [:cheap     [:set :keyword]]
                        [:expensive [:set :keyword]]]]
   [:tier-ttl-ms       [:map {:closed true}
                        [:cheap     pos-int?]
                        [:expensive pos-int?]]]])

(def cache-config-schema
  "Malli schema for the fully-resolved cache config map.
   Exported for L4 property tests and callers that need schema pinning."
  [:map {:closed true}
   [:enabled? :boolean]
   [:memory   (conj domain-base-schema [:embedding-model :string])]
   [:kanban   domain-base-schema]
   [:kg       domain-base-schema]
   [:detector detector-schema]
   [:gate     [:map {:closed true}
               [:threshold [:and double? pos?]]
               [:window    pos-int?]
               [:window-ms pos-int?]]]])

(defn validate-cache-config
  "Validate m against cache-config-schema.
   Returns {:ok m} on success, {:err humanized-errors} on failure.
   Uses Malli me/humanize for readable field-level error messages."
  [m]
  (if (m/validate cache-config-schema m)
    {:ok m}
    {:err (me/humanize (m/explain cache-config-schema m))}))

;; =============================================================================
;; EDN Walker + HCR
;; =============================================================================

(defn- read-project-edn
  "Read .hive-project.edn at dir. Returns parsed EDN map or nil.
   Swallows parse errors silently — malformed files are treated as absent."
  [^String dir]
  (let [f (java.io.File. dir ".hive-project.edn")]
    (when (.exists f)
      (rescue nil
              (edn/read-string (slurp f))))))

(defn- parent-path
  "Return absolute path string of dir's parent directory, or nil at root."
  [^String dir]
  (when-let [p (.getParentFile (java.io.File. dir))]
    (.getAbsolutePath p)))

(defn walk-parent-chain
  "Walk from start-dir up the filesystem, collecting .hive-project.edn maps.
   Returns a seq ROOT-FIRST (child last = highest HCR priority).
   Walk stops when no .hive-project.edn is found or filesystem root is reached.

   Exported (public) so tests can inject :chain-fn without a real filesystem."
  [start-dir]
  (loop [dir   (str start-dir)
         chain []]
    (if (nil? dir)
      chain
      (let [edn (read-project-edn dir)]
        ;; cons prepends current dir's edn → result is root-first
        (recur (parent-path dir)
               (if edn (cons edn chain) chain))))))

(defn- deep-merge-domains
  "Deep-merge two cache config maps one level deep.
   Domain sub-maps (e.g. :memory, :kanban) are shallow-merged;
   scalar top-level keys (e.g. :enabled?) are replaced.
   override wins on all key conflicts."
  [base override]
  (reduce-kv
   (fn [acc k v]
     (assoc acc k
            (if (and (map? v) (map? (get acc k)))
              (merge (get acc k) v)
              v)))
   base
   override))

(defn- hcr-apply
  "Fold chain (root-first seqof EDN maps) onto default-cache-config.
   Only :cache blocks in each EDN map are applied; other keys ignored."
  [chain]
  (reduce
   (fn [acc edn-map]
     (if-let [cache (:cache edn-map)]
       (deep-merge-domains acc cache)
       acc))
   default-cache-config
   chain))

;; =============================================================================
;; Public API
;; =============================================================================

(defn get-cache-config
  "Return resolved cache config map (defaults merged with HCR chain + overrides).

   Opts (all optional):
     :dir              — start directory for .hive-project.edn walk.
                         Defaults to (System/getProperty \"user.dir\").
     :caller-overrides — map merged on top of HCR result (highest priority).
                         Same shape as cache-config: {:memory {:ttl-ms 600000}}.
     :chain-fn         — 0-arity fn returning seq of EDN maps.
                         Skips filesystem walk entirely. Used in tests."
  ([] (get-cache-config {}))
  ([{:keys [dir caller-overrides chain-fn]
     :or   {dir              (System/getProperty "user.dir")
            caller-overrides {}}}]
   (let [chain  (if chain-fn (chain-fn) (walk-parent-chain dir))
         merged (hcr-apply chain)]
     (deep-merge-domains merged caller-overrides))))

(defn get-domain-config
  "Return config slice for domain (with all defaults applied).

   domain — :memory | :kanban | :kg | :gate
   opts   — same options as get-cache-config."
  ([domain]         (get-domain-config domain {}))
  ([domain opts]    (get (get-cache-config opts) domain)))

(defn cache-enabled?
  "Return true iff global :enabled? is true AND domain :enabled? is true.

   domain — :memory | :kanban | :kg | :detector
   Note: :gate has no :enabled? flag; always returns false for :gate.
   opts   — same options as get-cache-config."
  ([domain]      (cache-enabled? domain {}))
  ([domain opts]
   (let [cfg (get-cache-config opts)]
     (boolean (and (:enabled? cfg)
                   (:enabled? (get cfg domain)))))))

(def tier-hint-fn
  "Registered detector-tier classifier, or nil.
   Contract: (fn [detector-kw]) -> :cheap | :expensive | nil."
  (atom nil))

(defn register-tier-hint!
  "Register the classifier `detector-tier` consults when the resolved
   config's :tiers mapping is silent. f: detector-kw -> :cheap | :expensive
   | nil. Passing nil clears the registration. Returns f."
  [f]
  (reset! tier-hint-fn f))

(defn detector-tier
  "Classify detector-name (keyword) into :cheap | :expensive.

   Resolution order:
     1. Explicit `:tiers` mapping in resolved config (HCR-aware) — wins.
     2. The classifier registered via `register-tier-hint!`, when it
        returns non-nil. A throwing classifier is treated as silent.
     3. `:expensive` fallback."
  ([detector-name] (detector-tier detector-name {}))
  ([detector-name opts]
   (let [tiers (:tiers (get-domain-config :detector opts))
         k     (if (keyword? detector-name)
                 detector-name
                 (keyword (str detector-name)))]
     (cond
       (contains? (:cheap tiers) k)     :cheap
       (contains? (:expensive tiers) k) :expensive
       :else
       (or (rescue nil
                   (when-let [f @tier-hint-fn]
                     (f k)))
           :expensive)))))

(defn detector-ttl-ms
  "TTL for a detector (ms). Reads :tier-ttl-ms slice indexed by tier;
   falls back to the domain default :ttl-ms when no tier mapping found."
  ([detector-name] (detector-ttl-ms detector-name {}))
  ([detector-name opts]
   (let [cfg  (get-domain-config :detector opts)
         tier (detector-tier detector-name opts)]
     (or (get-in cfg [:tier-ttl-ms tier])
         (:ttl-ms cfg)))))
