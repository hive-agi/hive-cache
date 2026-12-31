;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-cache.digest
  "L0 — Pure deterministic digest for CacheKey :args-digest field.

   Stratified: zero I/O, zero state, zero atoms.
   Deterministic across JVM restarts (does NOT use clojure.core/hash,
   which is identity-hash-based and non-deterministic across restarts).

   Strategy:
     1. canonical-str  — recursively normalise maps (sorted keys) and sets
                         (elements sorted by pr-str) to produce a stable string
     2. sha256-hex     — SHA-256 of the canonical string (UTF-8)
     3. args->digest   — public API composing the two steps above

   Key guarantee:
     (args->digest {:a 1 :b 2}) = (args->digest {:b 2 :a 1})
     i.e. map key insertion order does not affect the digest.

   Used by L2 (hive-cache.core) and callers building CacheKey values."
  (:require [clojure.string :as str])
  (:import [java.security MessageDigest]))

;; =============================================================================
;; Canonical serialisation — private implementation detail
;; =============================================================================

(defn- canonical-str
  "Produce a canonical, deterministic string from any Clojure value.

   Rules:
   - Maps:   sorted by (pr-str key) → '{' k1 v1 k2 v2 ... '}'
   - Sets:   elements sorted by their own canonical-str → '#{ e1 e2 ... }'
   - Vecs:   element order preserved   → '[' e1 e2 ... ']'
   - Seqs:   element order preserved   → '(' e1 e2 ... ')'
   - Scalar: (pr-str x) passthrough

   IMPORTANT: this is a private serialisation format used ONLY as digest input.
   Do not depend on its textual form for any other purpose — it may change."
  [x]
  (cond
    (map? x)
    (let [sorted-pairs (sort-by (comp pr-str first) (seq x))
          inner        (str/join " "
                                 (map (fn [[k v]]
                                        (str (canonical-str k) " " (canonical-str v)))
                                      sorted-pairs))]
      (str "{" inner "}"))

    (set? x)
    (let [sorted-elems (sort (map canonical-str x))]
      (str "#{" (str/join " " sorted-elems) "}"))

    (vector? x)
    (str "[" (str/join " " (map canonical-str x)) "]")

    (sequential? x)
    (str "(" (str/join " " (map canonical-str x)) ")")

    :else
    (pr-str x)))

;; =============================================================================
;; SHA-256 hex digest
;; =============================================================================

(defn- sha256-hex
  "Return a 64-char lowercase hex SHA-256 of s (UTF-8 encoded).
   Pure: MessageDigest is stateless between calls — new instance per call."
  ^String [^String s]
  (let [md    (MessageDigest/getInstance "SHA-256")
        bytes (.digest md (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) bytes))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn args->digest
  "Pure fn: any Clojure value → 64-char lowercase hex digest string.

   Deterministic across JVM restarts — suitable for use in persistent CacheKey values.
   Map key order is canonicalized:
     (args->digest {:a 1 :b 2}) = (args->digest {:b 2 :a 1})

   args may be any printable Clojure value: map, vector, keyword, string, nil, …
   Returns a 64-character lowercase hex string (SHA-256).

   Pure: no I/O, no atoms, no time. Property-friendly for generative testing."
  [args]
  (-> args canonical-str sha256-hex))
