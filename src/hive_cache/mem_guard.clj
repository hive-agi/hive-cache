;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-cache.mem-guard
  "Heap-pressure governor for the cartography scan pipeline.

   Why: a 577-file scan materialised the whole scope's live set at once and
   drove the JVM to 99% heap → G1 old-gen death-spiral → OOM → service death
   (2026-05-20). This namespace lets the scan SAMPLE heap/GC pressure between
   bounded work units and decide: keep going, throttle (force GC + yield), or
   gracefully abort the rest — bounding by available memory, not just by a
   fixed chunk count.

   Stratified-Design / CPPB / ACD layering:
     - Data         — inert maps: a heap `snapshot` and a `watermarks` config.
     - Calculations — PURE decision fns: `heap-frac`, `gc-overhead`,
                      `pressure-level`, `should-abort?`, `old-gen-pool`,
                      `post-gc-heap`, `post-gc-reading`. No IO. Golden+property
                      testable with synthetic snapshots.
     - Actions      — the ONLY IO: `raw-heap`, `raw-gc-time-ms`, `heap-snapshot`,
                      `check` (sample Runtime + GC beans), `raw-heap-pools`,
                      `check-post-gc` (the same, decided on post-GC old-gen
                      occupancy, for admission gates). Each delegates the
                      decision to the pure core.

   Self-contained: JDK `Runtime` only — the `java.lang.management` reading is
   soft-resolved through `hive-cache.mem-guard.jvm` — NO hive-mcp,
   NO config dep (callers inject watermarks). Mirrors, does not import, the
   slots/breaker pure/IO split. Thresholds are passed in so the decision stays
   pure; `config/heap-watermarks` resolves env/config overrides at the caller."
  (:require [clojure.string :as str]))

;; =============================================================================
;; Data — watermark config (heap fraction used/max, in [0.0, 1.0])
;; =============================================================================

(def default-watermarks
  "Authoritative defaults. `:soft` → throttle (GC + yield, keep going).
   `:hard` → graceful abort of the remaining work units. `:gc-overhead-frac`
   → if a sampling window spends more than this fraction of wall time in GC,
   escalate the level one notch (the 476-collections/613s old-gen signal that
   preceded the OOM). carto-config mirrors these literals as env defaults."
  {:soft 0.80
   :hard 0.92
   :gc-overhead-frac 0.50})

;; =============================================================================
;; Calculations — pure, no IO
;; =============================================================================

(defn heap-frac
  "used/max as a double in [0,1]. Guards max<=0 (unbounded heap) → 0.0."
  [{:keys [used-bytes max-bytes]}]
  (if (and (number? max-bytes) (pos? max-bytes) (number? used-bytes))
    (double (/ used-bytes max-bytes))
    0.0))

(defn gc-overhead
  "Fraction of a wall-clock window spent in GC: Δgc-time / Δwall, clamped to
   [0,1]. Returns 0.0 when Δwall<=0 (no window) — first sample has no prior."
  [prev-gc-ms now-gc-ms prev-wall-ms now-wall-ms]
  (let [dwall (- (long now-wall-ms) (long prev-wall-ms))
        dgc   (max 0 (- (long now-gc-ms) (long prev-gc-ms)))]
    (if (pos? dwall)
      (min 1.0 (double (/ dgc dwall)))
      0.0)))

(defn pressure-level
  "Pure decision: snapshot-derived pressure → :ok | :soft | :hard.
   `:heap-frac` (0..1) vs soft/hard watermarks sets the base level; a window
   spending ≥ `:gc-overhead-frac` of wall time in GC escalates one notch
   (:ok→:soft, :soft→:hard). Monotonic in heap-frac. Degenerate config
   (soft>=hard) never yields :soft — heap-frac jumps straight :ok→:hard."
  [{hf :heap-frac gco :gc-overhead-frac :or {gco 0.0}}
   {:keys [soft hard] gc-thresh :gc-overhead-frac
    :or {soft (:soft default-watermarks)
         hard (:hard default-watermarks)
         gc-thresh (:gc-overhead-frac default-watermarks)}}]
  (let [hf   (double (or hf 0.0))
        base (cond (>= hf hard) :hard
                   (>= hf soft) :soft
                   :else        :ok)
        thrash? (and (number? gco) (pos? gco) (>= gco gc-thresh))]
    (if thrash?
      (case base :ok :soft, :soft :hard, :hard :hard)
      base)))

(defn should-abort?
  "Pure. True iff the level demands a graceful abort of remaining work."
  [level]
  (= :hard level))

(defn- old-gen-name?
  "True for the name of the heap pool that holds what survived collection:
   G1 Old Gen, PS Old Gen, Tenured Gen (Serial), CMS Old Gen, ZGC Old
   Generation."
  [pool-name]
  (let [n (str/lower-case (str pool-name))]
    (or (str/includes? n "old") (str/includes? n "tenured"))))

(defn old-gen-pool
  "Pure. Of `pools` (`hive-cache.mem-guard.jvm/heap-pools` rows), the one
   whose post-GC occupancy stands for the heap a collection RETAINED: a pool
   named old/tenured with a post-GC reading; else, when the heap is a single
   pool (single-generation ZGC, Shenandoah), that pool. A post-GC reading of
   0 means the pool has not been collected yet (the JVM starts it at 0), so
   it counts as no reading. nil when no pool qualifies."
  [pools]
  (let [read? (fn [{n :post-gc-used-bytes}] (and (number? n) (pos? n)))]
    (or (first (filter #(and (read? %) (old-gen-name? (:name %))) pools))
        (when (= 1 (count pools))
          (first (filter read? pools))))))

(defn post-gc-heap
  "Pure. {:used-bytes :max-bytes :pool} of the `old-gen-pool`'s post-GC
   occupancy, or nil when no pool qualifies. The pool's own max bounds it; an
   unbounded pool (max -1) is bounded by `heap-max-bytes`."
  [pools heap-max-bytes]
  (when-let [{:keys [name post-gc-used-bytes max-bytes]} (old-gen-pool pools)]
    {:used-bytes post-gc-used-bytes
     :max-bytes  (if (and (number? max-bytes) (pos? max-bytes))
                   max-bytes
                   heap-max-bytes)
     :pool       name}))

(defn- frac->pct [frac]
  (int (Math/round (* 100.0 (double frac)))))

(defn post-gc-reading
  "Pure. The reading `check-post-gc` returns, from a heap `snap`
   ({:used-bytes :max-bytes}, as `heap-snapshot` makes) and `pools`
   (`hive-cache.mem-guard.jvm/heap-pools` rows).

   The level is decided on the post-GC fraction when a pool reports one
   (:basis :post-gc), else on the instantaneous fraction (:basis :instant).
   The instantaneous figure is Runtime total-free: it counts garbage no
   collection has reclaimed yet, so it swings by tens of points between two
   GC cycles while the post-GC figure moves only when what survives
   collection does.

   {:level :basis :heap-pct (the fraction the level was decided on)
    :now-pct :post-gc-pct (nil without a post-GC reading) :pool :snapshot}"
  [snap pools watermarks]
  (let [post      (post-gc-heap pools (:max-bytes snap))
        now-frac  (heap-frac snap)
        post-frac (when post (heap-frac post))
        frac      (or post-frac now-frac)]
    {:level       (pressure-level {:heap-frac frac} (or watermarks default-watermarks))
     :basis       (if post :post-gc :instant)
     :heap-pct    (frac->pct frac)
     :now-pct     (frac->pct now-frac)
     :post-gc-pct (when post-frac (frac->pct post-frac))
     :pool        (:pool post)
     :snapshot    snap}))

;; =============================================================================
;; Actions — IO (Runtime + GC MXBeans). Thin; decision delegated to pure core.
;; =============================================================================

(defn raw-heap
  "IO. Live heap byte counts from Runtime. {:used-bytes :max-bytes
   :total-bytes :free-bytes}."
  []
  (let [rt    (Runtime/getRuntime)
        total (.totalMemory rt)
        free  (.freeMemory rt)
        max*  (.maxMemory rt)]
    {:used-bytes  (- total free)
     :max-bytes   max*
     :total-bytes total
     :free-bytes  free}))

(defonce ^:private -gc-time-ms
  (delay
    (try
      (requiring-resolve 'hive-cache.mem-guard.jvm/gc-time-ms)
      (catch Exception _no-management-on-host nil))))

(defn raw-gc-time-ms
  "IO. Cumulative GC time (ms) summed across all collector beans (young+old).
   Skips beans reporting -1 (time unavailable), and reports 0 on a host
   carrying no `java.lang.management`."
  []
  (if-let [gc-time @-gc-time-ms]
    (gc-time)
    0))

(defn heap-snapshot
  "IO. Compose a snapshot for `pressure-level`. Carries :gc-time-ms + :wall-ms
   so the NEXT snapshot can derive the GC-overhead delta against this one."
  []
  (let [h    (raw-heap)
        gc   (raw-gc-time-ms)
        wall (System/currentTimeMillis)]
    (assoc h
           :heap-frac  (heap-frac h)
           :gc-time-ms gc
           :wall-ms    wall
           :ts         wall)))

(defn check
  "IO orchestration (mirrors breaker/attempt). Samples a fresh snapshot,
   derives gc-overhead vs `prev` (nil on the first call), and returns
   {:level kw :snapshot s :heap-pct int :gc-overhead double}. Thread the
   returned `:snapshot` back in as `prev` on the next call to keep the
   GC-overhead window rolling."
  [prev watermarks]
  (let [snap (heap-snapshot)
        gco  (if prev
               (gc-overhead (:gc-time-ms prev) (:gc-time-ms snap)
                            (:wall-ms prev) (:wall-ms snap))
               0.0)
        level (pressure-level {:heap-frac (:heap-frac snap) :gc-overhead-frac gco}
                              (or watermarks default-watermarks))]
    {:level       level
     :snapshot    snap
     :heap-pct    (int (Math/round (* 100.0 (double (:heap-frac snap)))))
     :gc-overhead gco}))

(defonce ^:private -heap-pools
  (delay
    (try
      (requiring-resolve 'hive-cache.mem-guard.jvm/heap-pools)
      (catch Exception _no-management-on-host nil))))

(defn raw-heap-pools
  "IO. Every heap pool's post-GC occupancy
   (`hive-cache.mem-guard.jvm/heap-pools`); [] on a host carrying no
   `java.lang.management`."
  []
  (if-let [pools @-heap-pools]
    (pools)
    []))

(defn check-post-gc
  "IO orchestration for admission gates. Like `check`, but the level is
   decided on the heap the last old-gen collection RETAINED rather than on
   Runtime total-free, which counts uncollected garbage (see
   `post-gc-reading`). Falls back to the instantaneous reading, flagged
   :basis :instant, when no heap pool reports a post-GC figure. Takes no
   `prev`: a gate asks once, it does not sample a loop, so there is no
   GC-overhead window."
  ([] (check-post-gc nil))
  ([watermarks]
   (post-gc-reading (heap-snapshot) (raw-heap-pools) watermarks)))
