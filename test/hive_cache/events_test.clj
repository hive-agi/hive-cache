;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-cache.events-test
  "Tests for cache/events — focuses on Step 1b's scope-targeted detector
   invalidation. The pre-1b behavior (mass-evict + bump global :detector
   on every scan-finished) is preserved as the no-scope fallback."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-cache.events :as cev]
            [hive.events :as ev]))

;; =============================================================================
;; Per-scope detector corpus version
;; =============================================================================

(deftest detector-version-defaults-to-zero-string
  (testing "current-detector-version returns \"0\" for any unseen scope"
    (is (= "0" (cev/current-detector-version "fresh-scope-no-bump")))
    (is (= "0" (cev/current-detector-version "another-fresh-scope")))))

;; =============================================================================
;; Step 1b — scan-finished invalidates only the affected scope
;; =============================================================================

(deftest scan-finished-bumps-only-target-scope
  (testing "scan-finished for scope A leaves scope B untouched"
    (let [a (str "step1b-A-" (random-uuid))
          b (str "step1b-B-" (random-uuid))
          a-before (cev/current-detector-version a)
          b-before (cev/current-detector-version b)]
      (ev/dispatch [:carto/scan-finished {:project-id a}])
      (Thread/sleep 50)
      (let [a-after (cev/current-detector-version a)
            b-after (cev/current-detector-version b)]
        (is (not= a-before a-after)
            "scope-A version must change after its own scan-finished")
        (is (= b-before b-after)
            "scope-B version must NOT change when only A finished scanning")))))

(deftest scan-finished-without-scope-falls-back-to-mass-evict
  (testing "missing :project-id → safe-invalidate-ns! :detector (back-compat)"
    (let [scope    (str "step1b-fallback-" (random-uuid))
          v-before (cev/current-corpus-version :detector)]
      (ev/dispatch [:carto/scan-finished {}])
      (Thread/sleep 50)
      (let [v-after (cev/current-corpus-version :detector)]
        (is (not= v-before v-after)
            "missing project-id must fall back to global :detector bump"))
      ;; Per-scope versions for unrelated scopes stay at default until
      ;; they're targeted directly.
      (is (= "0" (cev/current-detector-version scope))))))

;; =============================================================================
;; Cache-key encoding — global / scope composite
;; =============================================================================

