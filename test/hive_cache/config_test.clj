;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-cache.config-test
  "Smoke + contract tests for hive-cache.config (L1).

   Coverage:
     T1 — default config resolves cleanly (no :cache block in edn)
     T2 — :cache block in .hive-project.edn overrides defaults
     T3 — HCR: child directory override beats parent (two fixture dirs)
     T4 — cache-enabled? false when domain :enabled? false
     T5 — cache-enabled? false when global :enabled? false
     T6 — schema accepts valid default config
     T7 — schema rejects negative ttl-ms
     T8 — schema rejects unknown eviction mode
     T9 — schema rejects negative gate threshold
     T10 — get-domain-config returns correct domain slice
     T11 — caller-overrides win over HCR"
  (:require [clojure.test :refer [deftest is testing]]
            [hive-cache.config :as cfg]))

;; =============================================================================
;; Temp Fixture Helpers
;; =============================================================================

(defn- make-temp-dir
  "Create a fresh temp directory under /tmp. Returns java.io.File."
  []
  (let [d (java.io.File. (str "/tmp/cache-cfg-test-" (System/nanoTime)))]
    (.mkdirs d)
    d))

(defn- write-project-edn!
  "Write EDN map as .hive-project.edn inside dir (java.io.File)."
  [^java.io.File dir data]
  (spit (java.io.File. dir ".hive-project.edn") (pr-str data)))

(defn- rm-rf!
  "Recursively delete dir (java.io.File) and all contents."
  [^java.io.File dir]
  (doseq [^java.io.File f (reverse (file-seq dir))]
    (.delete f)))

;; =============================================================================
;; T1 — Default config resolves cleanly when no :cache block present
;; =============================================================================

(deftest t1-default-when-no-cache-block
  (testing "project edn with no :cache block → returns canonical defaults"
    (let [d (make-temp-dir)]
      (try
        (write-project-edn! d {:project-id "test-no-cache"})
        (let [cfg (cfg/get-cache-config {:dir (.getAbsolutePath d)})]
          (is (= cfg/default-cache-config cfg)
              "should match defaults exactly when no :cache block"))
        (finally (rm-rf! d))))))

;; =============================================================================
;; T2 — :cache block in .hive-project.edn overrides defaults
;; =============================================================================

(deftest t2-edn-override-wins-over-default
  (testing ":cache block overrides specific fields while preserving others"
    (let [d (make-temp-dir)]
      (try
        (write-project-edn! d {:project-id "test-override"
                                :cache       {:memory {:ttl-ms 999999}}})
        (let [cfg (cfg/get-cache-config {:dir (.getAbsolutePath d)})]
          (is (= 999999 (get-in cfg [:memory :ttl-ms]))
              "overridden ttl-ms must win")
          (is (= 512 (get-in cfg [:memory :max-entries]))
              "unspecified fields must retain defaults")
          (is (= 60000 (get-in cfg [:kanban :ttl-ms]))
              "unrelated domain must retain defaults"))
        (finally (rm-rf! d))))))

;; =============================================================================
;; T3 — HCR: child directory override beats parent
;; =============================================================================

(deftest t3-hcr-child-beats-parent
  (testing "child .hive-project.edn :cache wins over parent's :cache"
    (let [parent-dir (make-temp-dir)
          child-dir  (java.io.File. parent-dir "child")]
      (.mkdirs child-dir)
      (try
        ;; Parent defines ttl-ms 100 000
        (write-project-edn! parent-dir
                             {:project-id "test-parent"
                              :cache       {:memory {:ttl-ms 100000}}})
        ;; Child overrides ttl-ms 200 000
        (write-project-edn! child-dir
                             {:project-id "test-child"
                              :parent     "test-parent"
                              :cache       {:memory {:ttl-ms 200000}}})
        (let [cfg (cfg/get-cache-config {:dir (.getAbsolutePath child-dir)})]
          (is (= 200000 (get-in cfg [:memory :ttl-ms]))
              "child ttl-ms must beat parent")
          (is (= 512 (get-in cfg [:memory :max-entries]))
              "default not overridden in either parent or child must hold"))
        (finally
          (rm-rf! parent-dir))))))

(deftest t3b-hcr-parent-applies-when-child-silent
  (testing "parent :cache applies when child has no :cache block"
    (let [parent-dir (make-temp-dir)
          child-dir  (java.io.File. parent-dir "child")]
      (.mkdirs child-dir)
      (try
        ;; Parent sets kg ttl-ms
        (write-project-edn! parent-dir
                             {:project-id "test-parent-kg"
                              :cache       {:kg {:ttl-ms 99000}}})
        ;; Child has no :cache block
        (write-project-edn! child-dir
                             {:project-id "test-child-no-cache"
                              :parent     "test-parent-kg"})
        (let [cfg (cfg/get-cache-config {:dir (.getAbsolutePath child-dir)})]
          (is (= 99000 (get-in cfg [:kg :ttl-ms]))
              "parent kg ttl-ms must flow through to child"))
        (finally
          (rm-rf! parent-dir))))))

;; =============================================================================
;; T4 — cache-enabled? false when domain :enabled? false
;; =============================================================================

(deftest t4-cache-enabled-false-when-domain-disabled
  (testing "cache-enabled? false when domain :enabled? is false"
    (let [chain-fn (constantly [{:cache {:memory {:enabled? false}}}])]
      (is (false? (cfg/cache-enabled? :memory {:chain-fn chain-fn}))
          ":memory disabled → cache-enabled? must be false")))
  (testing "cache-enabled? true when domain :enabled? is true (default)"
    (let [chain-fn (constantly [])]
      (is (true? (cfg/cache-enabled? :memory {:chain-fn chain-fn}))
          "all defaults enabled → cache-enabled? must be true"))))

;; =============================================================================
;; T5 — cache-enabled? false when global :enabled? false
;; =============================================================================

(deftest t5-cache-enabled-false-when-global-disabled
  (testing "global :enabled? false → cache-enabled? false for any domain"
    (let [chain-fn (constantly [{:cache {:enabled? false}}])]
      (is (false? (cfg/cache-enabled? :memory {:chain-fn chain-fn})))
      (is (false? (cfg/cache-enabled? :kanban {:chain-fn chain-fn})))
      (is (false? (cfg/cache-enabled? :kg     {:chain-fn chain-fn}))))))

;; =============================================================================
;; T6-T9 — Schema validation
;; =============================================================================

(deftest t6-schema-accepts-valid-default
  (testing "default-cache-config passes cache-config-schema"
    (let [result (cfg/validate-cache-config cfg/default-cache-config)]
      (is (:ok result)
          (str "default config must be schema-valid; got: " (pr-str result))))))

(deftest t7-schema-rejects-negative-ttl-ms
  (testing "negative :ttl-ms in :memory rejected by schema"
    (let [bad    (assoc-in cfg/default-cache-config [:memory :ttl-ms] -1)
          result (cfg/validate-cache-config bad)]
      (is (:err result)
          "negative ttl-ms must fail schema validation")))
  (testing "zero :ttl-ms also rejected (pos-int? requires > 0)"
    (let [bad    (assoc-in cfg/default-cache-config [:kanban :ttl-ms] 0)
          result (cfg/validate-cache-config bad)]
      (is (:err result)
          "zero ttl-ms must fail schema validation"))))

(deftest t8-schema-rejects-unknown-eviction-mode
  (testing "eviction :fifo not in #{:lru :lfu} → schema rejects"
    (let [bad    (assoc-in cfg/default-cache-config [:memory :eviction] :fifo)
          result (cfg/validate-cache-config bad)]
      (is (:err result)
          "unknown eviction mode must fail schema validation"))))

(deftest t9-schema-rejects-bad-gate-threshold
  (testing "negative threshold rejected"
    (let [bad    (assoc-in cfg/default-cache-config [:gate :threshold] -0.1)
          result (cfg/validate-cache-config bad)]
      (is (:err result)
          "negative threshold must fail schema validation")))
  (testing "zero threshold rejected (pos? excludes 0.0)"
    (let [bad    (assoc-in cfg/default-cache-config [:gate :threshold] 0.0)
          result (cfg/validate-cache-config bad)]
      (is (:err result)
          "zero threshold must fail schema validation"))))

;; =============================================================================
;; T10 — get-domain-config returns correct slice
;; =============================================================================

(deftest t10-get-domain-config
  (testing "get-domain-config :memory returns :memory slice"
    (let [chain-fn (constantly [])
          dom      (cfg/get-domain-config :memory {:chain-fn chain-fn})]
      (is (= (get cfg/default-cache-config :memory) dom))))
  (testing "get-domain-config :gate returns gate slice"
    (let [chain-fn (constantly [])
          dom      (cfg/get-domain-config :gate {:chain-fn chain-fn})]
      (is (= {:threshold 0.2 :window 50 :window-ms 30000} dom)))))

;; =============================================================================
;; T11 — caller-overrides win over HCR
;; =============================================================================

(deftest t11-caller-overrides-win
  (testing "caller-overrides beat HCR edn :cache block"
    (let [chain-fn       (constantly [{:cache {:memory {:ttl-ms 100000}}}])
          caller-ovr     {:memory {:ttl-ms 42000}}
          cfg            (cfg/get-cache-config {:chain-fn         chain-fn
                                                :caller-overrides caller-ovr})]
      (is (= 42000 (get-in cfg [:memory :ttl-ms]))
          "caller-overrides must win over chain-fn HCR result"))))
