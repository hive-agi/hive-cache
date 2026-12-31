;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-cache.protocol-test
  "Smoke tests for L0 cache ADTs and freshness predicate.
   Full property suite lives in W4 (hive-test.generators)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-cache.protocol :as proto]
            [hive-dsl.adt :as adt]))

;; =============================================================================
;; CacheKey ADT
;; =============================================================================

(deftest cache-key-memory-test
  (testing ":memory variant constructs and has correct shape"
    (let [k (proto/cache-key :cache-key/memory
                             {:op "search" :args-digest "abc123" :scope "p1"
                              :corpus-version "v1" :embedding-model "nomic-v1"})]
      (is (proto/cache-key? k) "type predicate")
      (is (adt/adt? k)         "is an ADT value")
      (is (= :CacheKey         (:adt/type k)))
      (is (= :cache-key/memory (:adt/variant k)))
      (is (= "search"          (:op k)))
      (is (= "nomic-v1"        (:embedding-model k))))))

(deftest cache-key-kanban-test
  (testing ":kanban variant constructs without :embedding-model"
    (let [k (proto/cache-key :cache-key/kanban
                             {:op "list" :args-digest "xyz" :scope "p1"
                              :corpus-version "v1"})]
      (is (proto/cache-key? k))
      (is (= :cache-key/kanban (:adt/variant k)))
      (is (nil? (:embedding-model k)) "no embedding-model on kanban key"))))

(deftest cache-key-kg-test
  (testing ":kg variant constructs"
    (let [k (proto/cache-key :cache-key/kg
                             {:op "traverse" :args-digest "def" :scope "p1"
                              :corpus-version "v1"})]
      (is (proto/cache-key? k))
      (is (= :cache-key/kg (:adt/variant k))))))

;; =============================================================================
;; CacheEntry ADT
;; =============================================================================

(deftest cache-entry-defadt-test
  (testing "raw defadt constructor"
    (let [e (proto/cache-entry :cache-entry/v
                               {:value {:result [:a :b]} :stored-at 1000
                                :ttl-ms 300000 :hits 0})]
      (is (proto/cache-entry? e))
      (is (= :cache-entry/v (:adt/variant e)))
      (is (= {:result [:a :b]} (:value e)))
      (is (= 300000 (:ttl-ms e))))))

(deftest make-cache-entry-test
  (testing "convenience constructor sets sensible defaults"
    (let [e (proto/make-cache-entry :my-value 5000 60000)]
      (is (proto/cache-entry? e))
      (is (= :my-value (:value e)))
      (is (= 5000      (:stored-at e)))
      (is (= 60000     (:ttl-ms e)))
      (is (= 0         (:hits e)) "hits starts at zero")))

  (testing "nil value is allowed (any?)"
    (let [e (proto/make-cache-entry nil 1000 300000)]
      (is (proto/cache-entry? e))
      (is (nil? (:value e))))))

;; =============================================================================
;; CacheLookup ADT
;; =============================================================================

(deftest cache-lookup-hit-test
  (testing ":hit carries the entry"
    (let [entry (proto/make-cache-entry {:data 42} 1000 300000)
          hit   (proto/cache-lookup :cache-lookup/hit {:entry entry})]
      (is (proto/cache-lookup? hit))
      (is (= :cache-lookup/hit (:adt/variant hit)))
      (is (proto/cache-entry? (:entry hit))))))

(deftest cache-lookup-miss-test
  (testing ":miss has no data fields"
    (let [miss (proto/cache-lookup :cache-lookup/miss)]
      (is (proto/cache-lookup? miss))
      (is (= :cache-lookup/miss (:adt/variant miss))))))

(deftest cache-lookup-stale-test
  (testing ":stale carries the stale entry for optional stale-serve"
    (let [entry (proto/make-cache-entry :old 1000 1)
          stale (proto/cache-lookup :cache-lookup/stale {:entry entry})]
      (is (proto/cache-lookup? stale))
      (is (= :cache-lookup/stale (:adt/variant stale)))
      (is (= :old (get-in stale [:entry :value]))))))

(deftest cache-lookup-error-test
  (testing ":error carries a cause keyword"
    (let [err (proto/cache-lookup :cache-lookup/error {:cause :cache/lookup-error})]
      (is (proto/cache-lookup? err))
      (is (= :cache-lookup/error  (:adt/variant err)))
      (is (= :cache/lookup-error  (:cause err))))))

;; =============================================================================
;; fresh? predicate — pure, now-ms injected
;; =============================================================================

(deftest fresh?-within-ttl-test
  (testing "entry well within TTL is fresh"
    (let [e (proto/make-cache-entry :v 1000 300000)]
      (is (proto/fresh? e 1000)   "at store time")
      (is (proto/fresh? e 100000) "mid-window")
      (is (proto/fresh? e 300999) "one ms before expiry"))))

(deftest fresh?-past-ttl-test
  (testing "entry past TTL is not fresh"
    (let [e (proto/make-cache-entry :v 1000 300000)]
      (is (not (proto/fresh? e 301000))  "exactly at expiry boundary")
      (is (not (proto/fresh? e 301001))  "one ms past expiry")
      (is (not (proto/fresh? e 1000000)) "far future"))))

(deftest fresh?-boundary-test
  (testing "boundary: (now-ms - stored-at) = ttl-ms is NOT fresh (strict <)"
    (let [e (proto/make-cache-entry :v 0 1000)]
      (is (proto/fresh? e 999)  "one below boundary")
      (is (not (proto/fresh? e 1000)) "exactly at boundary → not fresh"))))

(deftest fresh?-safe-on-bad-input-test
  (testing "returns false (never throws) on malformed entries"
    (is (not (proto/fresh? {} 1000))                         "empty map")
    (is (not (proto/fresh? {:stored-at nil :ttl-ms nil} 0)) "nil fields")
    (is (not (proto/fresh? {:stored-at 0 :ttl-ms 0} 0))    "zero ttl — not fresh")
    (is (not (proto/fresh? nil 1000))                        "nil entry")))

(deftest fresh?-no-direct-clock-call-test
  (testing "now-ms is a pure parameter — different callers see different results"
    (let [e   (proto/make-cache-entry :v 1000 5000)
          t1? (proto/fresh? e 3000)    ; within TTL
          t2? (proto/fresh? e 10000)]  ; past TTL
      (is t1?)
      (is (not t2?)))))
