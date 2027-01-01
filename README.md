<img src="doc/art/cache-banner.png" width="100%" alt="hive-cache: a bee takes honey from a comb whose cells are filled to different levels">

# hive-cache

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-cache.svg)](https://clojars.org/io.github.hive-agi/hive-cache)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-cache)](https://cljdoc.org/d/io.github.hive-agi/hive-cache/CURRENT)
[![CI](https://github.com/hive-agi/hive-cache/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-cache/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

Caching substrate for the hive ecosystem: the `IHiveCache` protocol and its
ADTs, a deterministic cache-key digest, HCR-resolved cache configuration,
bounded / single-flight cache mechanics, an atom-backed default
implementation, event-driven invalidation, and a heap-pressure governor.

A shared **leaf**: `hive-knowledge` and `hive-carto` both depend on it, and it
depends on neither.

## Install

```clojure
io.github.hive-agi/hive-cache {:mvn/version "0.2.1"}
```

## Layers

| ns | layer | role |
|---|---|---|
| `hive-cache.protocol` | L0 | `IHiveCache` + `CacheKey` / `CacheEntry` / `CacheLookup` ADTs; pure |
| `hive-cache.digest` | L0 | deterministic SHA-256 `args->digest`; pure |
| `hive-cache.config` | L1 | cache-config schema + `.hive-project.edn` HCR resolver |
| `hive-cache.core` | L2 | `with-single-flight`, `bounded-cache`, `cache-gate` |
| `hive-cache.atom-impl` | L2 | per-domain bounded-cache atoms implementing `IHiveCache` |
| `hive-cache.events` | L3 | invalidation subscriptions on the `hive.events` bus |
| `hive-cache.mem-guard` | — | JDK-only heap/GC pressure sampling and throttle/abort decisions |

## Extension seams

`config/register-tier-hint!` — register a footprint-derived detector-tier
classifier. `detector-tier` consults it only when the resolved config's
`:tiers` mapping is silent, then falls back to `:expensive`.

## Deps

Leaf deps only: `core.cache`, `malli`, `timbre`, `hive-dsl`, `hive-events`.
No dependency on `hive-knowledge` or `hive-carto`.

## License

[MIT + No Capture License 1.1](LICENSE) (`LicenseRef-MITNC-1.1`). Source-available,
not OSI open source.
