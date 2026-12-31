;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-cache.digest-test
  "Smoke tests for args->digest.
   Full property suite (generative, 200+ iterations) lives in W4."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-cache.digest :as digest]))

;; =============================================================================
;; Shape / format invariants
;; =============================================================================

(deftest digest-returns-hex-string-test
  (testing "returns a 64-char lowercase hex string (SHA-256)"
    (let [d (digest/args->digest {:a 1})]
      (is (string? d)              "is a string")
      (is (= 64 (count d))         "64 hex chars = 256 bits")
      (is (re-matches #"[0-9a-f]+" d) "lowercase hex only"))))

;; =============================================================================
;; Determinism
;; =============================================================================

(deftest digest-deterministic-test
  (testing "same input → same digest (call twice)"
    (is (= (digest/args->digest {:a 1 :b 2})
           (digest/args->digest {:a 1 :b 2}))))

  (testing "keyword input is deterministic"
    (is (= (digest/args->digest :search)
           (digest/args->digest :search))))

  (testing "nil input is deterministic"
    (is (= (digest/args->digest nil)
           (digest/args->digest nil)))))

;; =============================================================================
;; Map key order canonicalization — the critical property
;; =============================================================================

(deftest digest-map-order-canonical-test
  (testing "flat map: key insertion order does not affect digest"
    (is (= (digest/args->digest {:a 1 :b 2})
           (digest/args->digest {:b 2 :a 1}))))

  (testing "nested map: key order canonicalized at all levels"
    (is (= (digest/args->digest {:x {:a 1 :b 2} :y 3})
           (digest/args->digest {:y 3 :x {:b 2 :a 1}}))))

  (testing "deeply nested maps"
    (is (= (digest/args->digest {:a {:b {:c 1 :d 2}}})
           (digest/args->digest {:a {:b {:d 2 :c 1}}})))))

;; =============================================================================
;; Distinctness — different inputs → different digests
;; =============================================================================

(deftest digest-distinct-test
  (testing "different values produce different digests"
    (is (not= (digest/args->digest {:a 1})
              (digest/args->digest {:a 2})))
    (is (not= (digest/args->digest {:a 1})
              (digest/args->digest {:b 1})))
    (is (not= (digest/args->digest [:a :b])
              (digest/args->digest [:b :a])
              ) "vector order IS significant"))

  (testing "nil vs empty map vs empty vec are distinct"
    (let [d-nil  (digest/args->digest nil)
          d-map  (digest/args->digest {})
          d-vec  (digest/args->digest [])]
      (is (not= d-nil d-map))
      (is (not= d-nil d-vec))
      (is (not= d-map d-vec)))))

;; =============================================================================
;; Variety of input types
;; =============================================================================

(deftest digest-various-types-test
  (testing "keyword"
    (is (string? (digest/args->digest :foo))))

  (testing "string"
    (is (string? (digest/args->digest "hello"))))

  (testing "integer"
    (is (string? (digest/args->digest 42))))

  (testing "vector with mixed content"
    (is (string? (digest/args->digest [:a {:b 1} #{:x :y}]))))

  (testing "set with keywords"
    (is (string? (digest/args->digest #{:a :b :c}))))

  (testing "nested structure"
    (is (string? (digest/args->digest {:domain :memory
                                       :op     "search"
                                       :args   {:query "foo" :limit 10}})))))
