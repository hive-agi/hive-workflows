(ns hive-workflows.ir
  "wf-IR catamorphism seam: the IWorkflowAlgebra protocol, the `fold` recursion
   scheme, and the `defworkflow` authoring macro. Re-exports the authoring
   surface (constructors, method combinators, render/parse) from
   hive-workflows.ir.ops."
  (:require [hive-workflows.ir.ops :as ops]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; Authoring surface — re-export from hive-workflows.ir.ops
;;; ===========================================================================

(def ops         ops/ops)
(def seq*        ops/seq*)
(def par*        ops/par*)
(def gate*       ops/gate*)
(def loop*       ops/loop*)
(def let*        ops/let*)
(def call*       ops/call*)
(def pure*       ops/pure*)
(def forge-belt* ops/forge-belt*)
(def dag-wave*   ops/dag-wave*)
(def saa*        ops/saa*)
(def render      ops/render)
(def parse       ops/parse)
(def valid?      ops/valid?)
(def explain     ops/explain)
(def ->edn       ops/->edn)
(def edn->ast    ops/edn->ast)

;;; ===========================================================================
;;; Catamorphism — IWorkflowAlgebra + fold
;;; ===========================================================================

(defprotocol IWorkflowAlgebra
  "Per-op handlers for a fold over the seven-op wf-IR. `fold` dispatches on
   :wf/op and hands each handler the node, the current ctx, and `descend` —
   a (fn [child ctx] -> result) — so the handler controls child order, ctx
   threading, branch selection, and short-circuit."
  (a-seq  [this node ctx descend])
  (a-par  [this node ctx descend])
  (a-gate [this node ctx descend])
  (a-loop [this node ctx descend])
  (a-let  [this node ctx descend])
  (a-call [this node ctx descend])
  (a-pure [this node ctx descend]))

(defn fold
  "Drive algebra `alg` over wf-IR `node` from initial `ctx`, returning the
   algebra's result. Dispatch is closed over the seven-op set; an unknown op
   throws."
  ([alg node] (fold alg node {}))
  ([alg node ctx]
   (let [descend (fn descend [child ctx*] (fold alg child ctx*))]
     (case (:wf/op node)
       :wf.op/seq  (a-seq  alg node ctx descend)
       :wf.op/par  (a-par  alg node ctx descend)
       :wf.op/gate (a-gate alg node ctx descend)
       :wf.op/loop (a-loop alg node ctx descend)
       :wf.op/let  (a-let  alg node ctx descend)
       :wf.op/call (a-call alg node ctx descend)
       :wf.op/pure (a-pure alg node ctx descend)
       (throw (ex-info "Unknown wf/op"
                       {:error :ir/unknown-op
                        :op    (:wf/op node)
                        :wf/id (:wf/id node)}))))))

;;; ===========================================================================
;;; Authoring macro
;;; ===========================================================================

(defmacro defworkflow
  "Author a workflow AST bound to `name`. Body forms — each a (op args child...)
   sexp — are wrapped in an implicit top-level seq and parsed into a validated
   wf-IR node map at load time."
  [name & body]
  `(def ~name (ops/parse (list* (symbol "seq") {} '~(vec body)))))
