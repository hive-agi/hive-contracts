# hive-contracts

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-contracts.svg)](https://clojars.org/io.github.hive-agi/hive-contracts)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-contracts)](https://cljdoc.org/d/io.github.hive-agi/hive-contracts/CURRENT)
[![CI](https://github.com/hive-agi/hive-contracts/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-contracts/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

The contracts between hive components: `cljc` protocols and Malli schemas for
roles, agents, workflows, storage and the event backbone. A component depends on
this library and not on the component that provides the behaviour.

## Install

```clojure
io.github.hive-agi/hive-contracts {:mvn/version "0.3.1"}
```

## What is in it

| namespace | contents |
|---|---|
| `hive-contracts.ports` | the storage, graph and code-intelligence ports |
| `hive-contracts.registry` | where a provider registers its implementation |
| `hive-contracts.lattice` | join and meet lattices, and the check of their laws |
| `hive-contracts.workflow.*` | workflow AST, planner, facts, progress |
| `hive-contracts.agent.*`, `hive-contracts.role.*` | agent sessions and roles |
| `hive-contracts.candidate.*` | candidate worlds and their lifecycle |
| `hive-contracts.store.conformance` | the check a storage provider runs on itself |

Each port in `hive-contracts.ports` has a Noop implementation. A reader never
throws when no provider is present: absence is a value. A writer on a storage
port does throw, because a silent write is a lost write.

## Compatibility

A release only adds names. `freeze-policy.edn` holds the rule, and
`clojure -T:build freeze-check` checks it.

## Test

```
clojure -M:test
```

## License

[MIT + No Capture License 1.1](LICENSE) (`LicenseRef-MITNC-1.1`). Source-available,
not OSI open source.
