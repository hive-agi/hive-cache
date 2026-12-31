;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-cache.mem-guard-post-gc-test
  "Contract for the post-GC reading admission gates decide on
   (`check-post-gc`). The pure core (`old-gen-pool`, `post-gc-heap`,
   `post-gc-reading`) is driven with synthetic pool rows; the IO
   (`raw-heap-pools`, `check-post-gc`) is smoke-tested against this JVM.

   Why it exists: Runtime total-free counts garbage no collection has
   reclaimed yet, so a spawn gate reading it saw 80% and 95% a minute apart on
   the same live set. The post-GC
   occupancy of the old generation moves only when what survives collection
   does."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-cache.mem-guard :as mg]))

(def ^:private gib (* 1024 1024 1024))

(def ^:private wm mg/default-watermarks) ; {:soft 0.80 :hard 0.92 ...}

(defn- g1-pools
  "Heap pools as a G1 JVM reports them, old gen holding `old-post-gc` bytes
   after its last collection."
  [old-post-gc]
  [{:name "G1 Eden Space" :post-gc-used-bytes 0 :max-bytes -1}
   {:name "G1 Old Gen" :post-gc-used-bytes old-post-gc :max-bytes (* 6 gib)}
   {:name "G1 Survivor Space" :post-gc-used-bytes (* 8 1024 1024) :max-bytes -1}])

(defn- snap
  "A heap snapshot with `used` of `max*` bytes in use right now."
  [used max*]
  {:used-bytes used :max-bytes max*})

(deftest old-gen-pool-picks-the-tenured-pool
  (testing "G1: the old gen, not eden or survivor"
    (is (= "G1 Old Gen" (:name (mg/old-gen-pool (g1-pools gib))))))
  (testing "Parallel, Serial and generational ZGC names are recognised"
    (doseq [n ["PS Old Gen" "Tenured Gen" "CMS Old Gen" "ZGC Old Generation"]]
      (is (= n (:name (mg/old-gen-pool [{:name "Eden" :post-gc-used-bytes 0 :max-bytes -1}
                                        {:name n :post-gc-used-bytes 10 :max-bytes 100}])))
          n)))
  (testing "a single-pool heap (ZGC, Shenandoah) stands for itself"
    (is (= "ZHeap" (:name (mg/old-gen-pool [{:name "ZHeap" :post-gc-used-bytes 10 :max-bytes 100}]))))))

(deftest old-gen-pool-without-a-reading-is-nil
  (testing "an old gen never collected reports 0: no reading, not an empty heap"
    (is (nil? (mg/old-gen-pool (g1-pools 0)))))
  (testing "a pool that reports no collection usage at all"
    (is (nil? (mg/old-gen-pool [{:name "G1 Old Gen" :post-gc-used-bytes nil :max-bytes 100}]))))
  (testing "several pools, none of them old"
    (is (nil? (mg/old-gen-pool [{:name "Eden" :post-gc-used-bytes 5 :max-bytes 100}
                                {:name "Survivor" :post-gc-used-bytes 5 :max-bytes 100}]))))
  (testing "no pools"
    (is (nil? (mg/old-gen-pool [])))))

(deftest post-gc-heap-bounds
  (testing "the pool's own max bounds it"
    (is (= {:used-bytes gib :max-bytes (* 6 gib) :pool "G1 Old Gen"}
           (mg/post-gc-heap (g1-pools gib) (* 8 gib)))))
  (testing "an unbounded pool falls back to the heap max"
    (is (= (* 8 gib)
           (:max-bytes (mg/post-gc-heap [{:name "ZHeap" :post-gc-used-bytes 1 :max-bytes -1}]
                                        (* 8 gib)))))))

(deftest post-gc-reading-ignores-uncollected-garbage
  (testing "93% in use now, 50% survives collection: :ok on the post-GC basis"
    (let [r (mg/post-gc-reading (snap (* 0.93 6 gib) (* 6 gib)) (g1-pools (* 3 gib)) wm)]
      (is (= :ok (:level r)))
      (is (= :post-gc (:basis r)))
      (is (= 50 (:heap-pct r) (:post-gc-pct r)))
      (is (= 93 (:now-pct r)))
      (is (= "G1 Old Gen" (:pool r)))))
  (testing "a live set past the hard watermark is :hard whatever the instant reads"
    (let [r (mg/post-gc-reading (snap (* 0.40 6 gib) (* 6 gib)) (g1-pools (* 0.95 6 gib)) wm)]
      (is (= :hard (:level r)))
      (is (= 95 (:heap-pct r)))
      (is (= 40 (:now-pct r))))))

(deftest post-gc-reading-falls-back-to-the-instant
  (testing "no pool reports a post-GC figure: decided on now, flagged :instant"
    (let [r (mg/post-gc-reading (snap (* 0.95 6 gib) (* 6 gib)) (g1-pools 0) wm)]
      (is (= :hard (:level r)))
      (is (= :instant (:basis r)))
      (is (= 95 (:heap-pct r) (:now-pct r)))
      (is (nil? (:post-gc-pct r)))
      (is (nil? (:pool r)))))
  (testing "nil watermarks use the defaults"
    (is (= :soft (:level (mg/post-gc-reading (snap 85 100) [] nil))))))

(deftest post-gc-reading-total
  (testing "any snapshot and old-gen reading yields a level and pcts in [0,100]"
    (let [p (prop/for-all [now  (gen/choose 0 100)
                           post (gen/choose 0 100)]
              (let [r (mg/post-gc-reading (snap now 100)
                                          [{:name "G1 Old Gen" :post-gc-used-bytes post :max-bytes 100}]
                                          wm)]
                (and (contains? #{:ok :soft :hard} (:level r))
                     (<= 0 (:heap-pct r) 100)
                     (<= 0 (:now-pct r) 100)
                     (= (:heap-pct r) (if (pos? post) post now))
                     (= (:level r) (mg/pressure-level {:heap-frac (/ (:heap-pct r) 100.0)} wm)))))
          res (tc/quick-check 200 p)]
      (is (:pass? res) (pr-str (select-keys res [:fail :shrunk]))))))

(deftest io-post-gc-smoke
  (testing "raw-heap-pools reports this JVM's heap pools"
    (let [pools (mg/raw-heap-pools)]
      (is (seq pools))
      (is (every? (comp string? :name) pools))))
  (testing "check-post-gc returns a level, a basis and pcts in [0,100]"
    (let [{:keys [level basis heap-pct now-pct]} (mg/check-post-gc wm)]
      (is (contains? #{:ok :soft :hard} level))
      (is (contains? #{:post-gc :instant} basis))
      (is (<= 0 heap-pct 100))
      (is (<= 0 now-pct 100)))))
