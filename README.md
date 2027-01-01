# hive-workflows

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-workflows.svg)](https://clojars.org/io.github.hive-agi/hive-workflows)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-workflows)](https://cljdoc.org/d/io.github.hive-agi/hive-workflows/CURRENT)
[![CI](https://github.com/hive-agi/hive-workflows/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-workflows/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

Workflows as data for [hive-mcp](https://github.com/hive-agi/hive-mcp). A workflow is a
tree of seven operations (`seq`, `par`, `gate`, `loop`, `let`, `call`, `pure`). You write
the tree, or you state a goal and a planner writes it. An engine runs it, and any step can
be a team of agents.

## Install

```clojure
io.github.hive-agi/hive-workflows {:mvn/version "0.2.1"}
```

## Run a goal

A verb says what it needs and what it gives. The planner orders the verbs that reach the
goal, and fails at compile time when nothing reaches it.

```clojure
(require '[hive-spi.workflow.engine :as spi]
         '[hive-workflows.engine :as engine]
         '[hive-dsl.result :as result])

(def verbs
  {:demo/scan   {:provides #{[:carto/scanned]} :cost 1}
   :demo/test   {:requires #{[:carto/scanned]} :provides #{[:tests/green]} :cost 1}
   :demo/commit {:requires #{[:tests/green]} :provides #{[:work/committed]} :cost 1}})

(def e (engine/combinator-engine))
(def w (spi/load-workflow e nil {:goal {:goal #{[:work/committed]} :init #{}}
                                 :verb-index verbs}))

(:dependency-order (spi/validate-workflow e w))
;; => [[:demo/scan] [:demo/test] [:demo/commit]]

(spi/execute-workflow
 e w {:dispatch-method (fn [_verb args _ctx] (result/ok {:ran (:step/id args)}))})
```

`:dispatch-method` is where the work happens. Inside hive-mcp the registered strategies
fill it; in a test you pass a function.

## Addons

Each part mounts by itself. hive-mcp finds them through `META-INF/hive-addons`.

| Addon | What it adds |
|---|---|
| `hive.workflows.engine` | the engine above, in the host's engine slot; off unless you configure it |
| `hive.workflows.goal` | `swarm goal-plan`, `goal-run`, `goal-schema` |
| `hive.workflows.strategy` | the dispatch strategies `dag-wave`, `saa`, `forge-belt` |
| `hive.workflows.saa` | plan store and forge dispatch for survey, abstract, act |
| `hive.workflows.belt` | agents work kanban cards in parallel, one git worktree per card, and a second tier checks and merges |
| `hive.workflows.team` | persona teams that deliberate, vote and record the decision |
| `hive.workflows.progress` | live progress and agent transcripts over a WebSocket |
| `hive.workflows.resources` | stored workflows and live verbs as read-only MCP resources |

## Test

    clojure -M:test


## License

[MIT + No Capture License 1.1](LICENSE) (`LicenseRef-MITNC-1.1`). Source-available,
not OSI open source.
