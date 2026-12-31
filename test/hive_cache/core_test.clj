;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-cache.core-test
  "Inline TDD smoke tests for hive-cache.core (L2 concurrency primitives).

   Tests
   ──────
   T1  with-single-flight: 20 concurrent callers → exactly 1 underlying compute
   T2  bounded-cache: LRU evicts oldest-inserted under size pressure
   T3  cache-gate: trips after threshold; auto-resets after window-ms
   T4  safe-deref: nil-tolerant

   Thread-pool note (T1):
   Clojure's future thread pool has ~24 threads in this env. Tests use 20
   futures + a deliberate 50ms sleep inside compute-fn so all threads pile up
   behind the in-flight promise before compute returns."
  (:require [clojure.test              :refer [deftest is testing]]
            [hive-cache.core :as cc]
            [clojure.core.cache.wrapped :as cw]))

;; ── T1: with-single-flight ──────────────────────────────────────────────────

(deftest single-flight-collapses-to-one-compute
  (testing "20 concurrent callers to same key → exactly 1 underlying compute"
    (let [counter (atom 0)
          key     (str "sf-conc-" (random-uuid))
          ;; 50ms pause gives all 20 threads time to pile up on the promise
          compute (fn []
                    (Thread/sleep 50)
                    (swap! counter inc)
                    :result)
          futures (doall (repeatedly 20 #(future (cc/with-single-flight key compute))))
          results (mapv deref futures)]
      (is (= 1 @counter)
          "exactly 1 underlying compute despite 20 concurrent callers")
      (is (every? #{:result} results)
          "every caller receives the computed value"))))

(deftest single-flight-allows-sequential-recompute
  (testing "after in-flight lands, next call computes fresh"
    (let [counter (atom 0)
          key     (str "sf-seq-" (random-uuid))
          compute (fn [] (swap! counter inc) :ok)]
      (cc/with-single-flight key compute)
      (cc/with-single-flight key compute)
      (is (= 2 @counter)
          "sequential calls each compute independently"))))

;; ── T2: bounded-cache ───────────────────────────────────────────────────────

(deftest bounded-cache-evicts-oldest-insertion-lru
  (testing "LRU evicts oldest-inserted entry when max-entries exceeded"
    (let [c (cc/bounded-cache {:max-entries 3 :eviction :lru})]
      (cw/miss c :a 1)
      (cw/miss c :b 2)
      (cw/miss c :c 3)
      (cw/miss c :d 4)   ; :a is oldest-inserted → evicted
      (is (false? (cw/has? c :a)) ":a evicted (oldest insertion)")
      (is (true?  (cw/has? c :b)) ":b retained")
      (is (true?  (cw/has? c :c)) ":c retained")
      (is (true?  (cw/has? c :d)) ":d retained (newest)"))))

(deftest bounded-cache-lfu-variant
  (testing ":lfu (lu) eviction alias works, returns an atom"
    (let [c (cc/bounded-cache {:max-entries 5 :eviction :lfu})]
      (is (instance? clojure.lang.Atom c))
      (cw/miss c :x 99)
      (is (= 99 (cw/lookup c :x))))))

(deftest bounded-cache-defaults
  (testing "0-arity constructor returns a usable atom"
    (let [c (cc/bounded-cache)]
      (is (instance? clojure.lang.Atom c))
      (cw/miss c :k :v)
      (is (= :v (cw/lookup c :k))))))

;; ── T3: cache-gate ──────────────────────────────────────────────────────────

(deftest cache-gate-trips-on-threshold
  (testing "gate trips when error rate >= threshold over full window"
    (let [clock (atom 1000)
          g     (cc/make-cache-gate {:threshold 0.5
                                     :window    4
                                     :window-ms 500
                                     :clock-fn  #(deref clock)})]
      (cc/gate-record! g false)
      (cc/gate-record! g false)
      (cc/gate-record! g true)
      (is (not (cc/gate-open? g)) "gate closed before window full (3/4 samples)")
      (cc/gate-record! g true)   ; 4th sample — 50% error rate — TRIP
      (is (cc/gate-open? g)      "gate tripped at 50% error rate, window=4"))))

(deftest cache-gate-stays-closed-below-threshold
  (testing "gate stays closed when error rate < threshold"
    (let [g (cc/make-cache-gate {:threshold 0.5 :window 4 :window-ms 500})]
      (cc/gate-record! g false)
      (cc/gate-record! g false)
      (cc/gate-record! g false)
      (cc/gate-record! g true)
      (is (not (cc/gate-open? g)) "25% error rate — gate stays closed"))))

(deftest cache-gate-auto-resets-after-window
  (testing "gate auto-resets once window-ms elapses"
    (let [clock (atom 1000)
          g     (cc/make-cache-gate {:threshold 0.5
                                     :window    4
                                     :window-ms 500
                                     :clock-fn  #(deref clock)})]
      (dotimes [_ 4] (cc/gate-record! g true))
      (is (cc/gate-open? g) "gate open after 100% error rate")
      (reset! clock 1501)  ; past open-until = 1000 + 500
      (is (not (cc/gate-open? g)) "gate auto-resets after window elapses"))))

(deftest cache-gate-stats-snapshot
  (testing "gate-stats returns diagnostic snapshot"
    (let [g (cc/make-cache-gate {:threshold 0.3 :window 10 :window-ms 1000})]
      (cc/gate-record! g false)
      (cc/gate-record! g true)
      (let [s (cc/gate-stats g)]
        (is (= 2 (:sample-count s)))
        (is (= 0.5 (:error-rate s)))
        (is (false? (:open? s)))
        (is (= 0.3 (:threshold s)))))))

;; ── T4: safe-deref ──────────────────────────────────────────────────────────

(deftest safe-deref-nil-tolerant
  (testing "nil atom-ref → nil, no throw"
    (is (nil? (cc/safe-deref nil))))
  (testing "non-nil atom-ref derefs normally"
    (is (= {:x 1} (cc/safe-deref (atom {:x 1}))))))
