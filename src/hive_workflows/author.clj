(ns hive-workflows.author
  "Fail-loud authoring validation for wf-IR. Before a workflow authored from EDN
   is accepted, every :verb referenced by a call and every NAMED predicate in a
   gate/loop must be known. Unknown references are rejected loud, not run to a
   silent Noop."
  (:require [hive-dsl.result :as result :refer [rescue]]
            [hive-workflows.ir :as ir]
            [hive-workflows.method :as method]
            [hive-workflows.vocab.federation :as federation]
            [hive-workflows.algebra.refs :as refs]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn ast-refs
  "Return {:verbs #{kw} :predicates #{kw}} of every verb + named predicate the
   AST references. A projection of the shared wf-IR fold, not its own walk — see
   hive-workflows.algebra.refs."
  [ast]
  (refs/refs ast))

(defn live-known
  "Build the known-reference set from the verbs the EVALUATOR can actually
   dispatch AND resolve, plus the caller's named predicates.

   Two filters, and both are load-bearing:

   1. NAMESPACE. `eval/dispatch-verb` accepts exactly `fx` and `method` and
      returns :wf/unknown-verb-ns for anything else. Unioning the raw home ids
      was inverted in both directions — the homes publish BARE keywords (`:db`,
      not `:fx/db`) plus whole families eval cannot dispatch (:forge-ext,
      :saa-port, :plan-field) — so the whitelist admitted 298 references that
      die at run time while rejecting every spelling that routes.

   2. RESOLVABILITY. An `:fx/*` verb is resolved by stripping back to the raw
      registry id, so only an fx id with NO namespace of its own round-trips:
      `:db` -> `:fx/db` -> `:db`. The 22 namespaced fx ids (`:kanban/notify-done`
      and friends) have no addressable spelling — `:fx/notify-done` strips to
      `:notify-done`, which is not registered — so admitting them would author
      a reference that cannot run.

   The same round-trip rule governs the LIVE registry methods (method/live-methods):
   dispatch does `(lookup (keyword (name verb)))`, so `:popper` -> `:method/popper`
   -> `:popper` round-trips and is admitted, while a namespaced registry key like
   `:wf/default` is dropped — `:method/default` strips to `:default`, which is not
   that key.

   An authored AST is persisted to the store and written to KG memory before it
   is ever evaluated, so an unrunnable reference admitted here fails long after
   it is cheap to catch.

   `predicates` (optional) is the set of named predicates the caller declares
   available at run time (eval resolves these from ctx :predicates).
   `registry-methods` (optional) is the live host registry's method keys; it
   defaults to `method/live-methods` and is injectable so a test can author
   against a registry it controls."
  ([] (live-known #{}))
  ([predicates] (live-known predicates (method/live-methods)))
  ([predicates registry-methods]
   (let [homes (federation/home-verbs)
         fx    (into #{}
                     (comp (remove namespace)
                           (map #(keyword "fx" (name %))))
                     (get homes :fx))
         hot   (into #{}
                     (comp (remove namespace)
                           (map #(keyword "method" (name %))))
                     registry-methods)
         meths (into hot
                     (map #(keyword "method" (name %)))
                     (into (set (get homes :method)) (keys method/strategies)))]
     {:verbs      (into fx meths)
      :predicates (set predicates)})))

(defn validate-ast
  "Validate `ast` against `known` {:verbs #{kw} :predicates #{kw}}. Returns a
   hive-dsl Result: ok {:verbs :predicates} (the referenced sets), or err
   :author/unknown-refs {:unknown-verbs [...] :unknown-predicates [...]}."
  [ast {:keys [verbs predicates] :or {verbs #{} predicates #{}}}]
  (let [refs           (ast-refs ast)
        unknown-verbs  (into [] (remove verbs) (:verbs refs))
        unknown-preds  (into [] (remove predicates) (:predicates refs))]
    (if (and (empty? unknown-verbs) (empty? unknown-preds))
      (result/ok {:verbs (:verbs refs) :predicates (:predicates refs)})
      (result/err :author/unknown-refs
                  {:unknown-verbs unknown-verbs :unknown-predicates unknown-preds}))))

(defn author-workflow
  "Parse `ast-edn` into a validated wf-IR node, then fail-loud-check its verb +
   predicate references against `known`. Returns a hive-dsl Result: ok
   {:ast <node> :refs {...}} or err :author/invalid-ast | :author/unknown-refs."
  [ast-edn known]
  (let [ast (rescue nil (ir/edn->ast ast-edn))]
    (if (nil? ast)
      (result/err :author/invalid-ast {:explanation (rescue nil (ir/explain ast-edn))})
      (let [v (validate-ast ast known)]
        (if (result/ok? v)
          (result/ok {:ast ast :refs (:ok v)})
          v)))))
