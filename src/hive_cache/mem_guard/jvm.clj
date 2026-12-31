(ns hive-cache.mem-guard.jvm
  "The `java.lang.management` boundary of `hive-cache.mem-guard`.

   Split out because a host without `ManagementFactory` fails to ANALYSE the
   static call, which kills the whole namespace rather than the one reading.
   `hive-cache.mem-guard` resolves this namespace softly and reports 0 where it
   is absent — the same value it already reports for beans whose collection
   time is unavailable."
  (:import [java.lang.management ManagementFactory GarbageCollectorMXBean
            MemoryPoolMXBean MemoryType MemoryUsage]))

(defn gc-time-ms
  "Cumulative GC time (ms) summed across all collector beans (young+old).
   Skips beans reporting -1 (time unavailable)."
  []
  (reduce (fn [acc ^GarbageCollectorMXBean b]
            (let [t (.getCollectionTime b)]
              (if (neg? t) acc (+ acc t))))
          0
          (ManagementFactory/getGarbageCollectorMXBeans)))

(defn heap-pools
  "Every HEAP memory pool, as [{:name s :post-gc-used-bytes n|nil
   :max-bytes n}]. `:post-gc-used-bytes` is `MemoryPoolMXBean/getCollectionUsage`:
   the pool's occupancy right after the last collection that reclaimed it,
   nil for a pool that does not report one. `:max-bytes` is -1 when the pool
   is unbounded."
  []
  (into []
        (keep (fn [^MemoryPoolMXBean p]
                (when (and (.isValid p) (= MemoryType/HEAP (.getType p)))
                  (let [^MemoryUsage u  (.getUsage p)
                        ^MemoryUsage cu (.getCollectionUsage p)]
                    {:name               (.getName p)
                     :post-gc-used-bytes (when cu (.getUsed cu))
                     :max-bytes          (if u (.getMax u) -1)}))))
        (ManagementFactory/getMemoryPoolMXBeans)))
