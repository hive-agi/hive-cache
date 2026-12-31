;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-cache.mem-guard-trifecta-test
  "Contract for the mem-guard pure decision core (`pressure-level`) plus
   smoke tests for the IO samplers. mem-guard is the heap-pressure governor
   that lets the scan throttle/abort instead of OOM-dying (incident
   2026-05-20). The decision is pure → golden + property + mutation; the IO
   (Runtime/GC-bean sampling) is invariant-smoke-tested only.

   Facets:
     - Golden: pressure-level over representative (heap-frac, gc-overhead)
       points + watermark boundaries.
     - Property: totality + level ∈ #{:ok :soft :hard} over random snapshots.
     - Mutation: always-ok / ignore-hard / ignore-gc must disagree with golden.
     - Unit: monotonicity in heap-frac; IO samplers return sane shapes."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-cache.mem-guard :as mg]))

(def ^:private wm mg/default-watermarks) ; {:soft 0.80 :hard 0.92 :gc-overhead-frac 0.50}

(def ^:private gen-args
  "Arg-vector generator for the 2-arity pressure-level: [snapshot watermarks]."
  (gen/let [hf  (gen/double* {:min 0.0 :max 1.0 :NaN? false :infinite? false})
            gco (gen/double* {:min 0.0 :max 1.0 :NaN? false :infinite? false})]
    [{:heap-frac hf :gc-overhead-frac gco} wm]))

(defn- level-ok? [lvl] (contains? #{:ok :soft :hard} lvl))

(deftrifecta pressure-level-contract
  hive-cache.mem-guard/pressure-level
  {:apply?        true
   :golden-path   "test/golden/cartography/mem-guard-pressure.edn"
   :cases
   {:ok-low                      [{:heap-frac 0.50} wm]
    :soft-mid                    [{:heap-frac 0.85} wm]
    :hard-high                   [{:heap-frac 0.95} wm]
    :soft-boundary               [{:heap-frac 0.80} wm]
    :hard-boundary               [{:heap-frac 0.92} wm]
    :gc-thrash-escalate-ok->soft [{:heap-frac 0.10 :gc-overhead-frac 0.99} wm]
    :gc-thrash-escalate-mid      [{:heap-frac 0.70 :gc-overhead-frac 0.60} wm]
    :gc-below-thresh-no-escalate [{:heap-frac 0.70 :gc-overhead-frac 0.40} wm]
    :gc-escalate-soft->hard      [{:heap-frac 0.85 :gc-overhead-frac 0.55} wm]}
   :gen           gen-args
   :pred          level-ok?
   :property-type :pred-fn          ; 2-arity target → apply the [snapshot wm] arg-vector
   :num-tests     200
   :mutations
   [["always-ok"   (fn [_] :ok)]
    ["ignore-hard" (fn [args]
                     (let [lvl (apply mg/pressure-level args)]
                       (if (= :hard lvl) :soft lvl)))]
    ["ignore-gc"   (fn [[snap wm*]]
                     ;; drop the gc-overhead escalation entirely
                     (mg/pressure-level (dissoc snap :gc-overhead-frac) wm*))]]})

(def ^:private level-rank {:ok 0 :soft 1 :hard 2})

(deftest pressure-level-monotonic-in-heap-frac
  (testing "higher heap-frac never yields a lower pressure level (fixed gco=0)"
    (let [fracs  (range 0.0 1.01 0.05)
          levels (map #(mg/pressure-level {:heap-frac %} wm) fracs)
          ranks  (map level-rank levels)]
      (is (apply <= ranks)
          (str "non-monotonic: " (vec (map vector fracs levels)))))))

(deftest pressure-level-degenerate-config
  (testing "soft>=hard never produces :soft — heap-frac jumps :ok->:hard"
    (let [bad {:soft 0.90 :hard 0.90 :gc-overhead-frac 0.5}]
      (is (= :ok   (mg/pressure-level {:heap-frac 0.85} bad)))
      (is (= :hard (mg/pressure-level {:heap-frac 0.90} bad))))))

(deftest io-samplers-smoke
  (testing "raw-heap reports a positive max and used<=max"
    (let [{:keys [used-bytes max-bytes]} (mg/raw-heap)]
      (is (pos? max-bytes))
      (is (<= 0 used-bytes max-bytes))))
  (testing "raw-gc-time-ms is non-negative"
    (is (<= 0 (mg/raw-gc-time-ms))))
  (testing "heap-snapshot frac in [0,1] and carries delta inputs"
    (let [s (mg/heap-snapshot)]
      (is (<= 0.0 (:heap-frac s) 1.0))
      (is (number? (:gc-time-ms s)))
      (is (number? (:wall-ms s)))))
  (testing "check returns a level keyword + heap-pct in [0,100]"
    (let [{:keys [level heap-pct]} (mg/check nil wm)]
      (is (contains? #{:ok :soft :hard} level))
      (is (<= 0 heap-pct 100)))))
