(ns hive-workflows.ir.ops
  "wf-IR authoring surface: the op vocabulary, the smart constructors
   (re-exported from the hive-spi carrier), the derived method combinators,
   and the compact sexp render/parse round-trip. Pure — depends only on the
   hive-spi AST carrier."
  (:require [hive-contracts.workflow.ast :as ast]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; Op set
;;; ===========================================================================

(def ops
  "The closed set of the seven primitive :wf/op keywords."
  ast/ops)

;;; ===========================================================================
;;; Smart constructors — re-exported from hive-contracts.workflow.ast
;;; ===========================================================================

(def seq*  ast/seq*)
(def par*  ast/par*)
(def gate* ast/gate*)
(def loop* ast/loop*)
(def let*  ast/let*)
(def call* ast/call*)
(def pure* ast/pure*)

(def valid?    ast/valid?)
(def explain   ast/explain)
(def ->edn     ast/->edn)
(def edn->ast  ast/edn->ast)

;;; ===========================================================================
;;; Derived method combinators — sugar over the primitives, NOT new ops
;;; ===========================================================================

(defn forge-belt*
  "Loop a :method/forge-belt call until the :tests-pass? predicate holds."
  ([args] (forge-belt* args {}))
  ([args meta-]
   (ast/loop* {:until :tests-pass?}
              [(ast/call* (assoc args :verb :method/forge-belt))]
              meta-)))

(defn dag-wave*
  "Sequential waves, each a parallel fan-out of :method/dag-wave calls.
   `waves` is a vector of vectors of call-arg maps."
  [waves]
  (ast/seq* {}
            (mapv (fn [stage]
                    (ast/par* {} (mapv #(ast/call* (assoc % :verb :method/dag-wave))
                                       stage)))
                  waves)))

(defn saa*
  "A single :method/saa call leaf."
  [args]
  (ast/call* (assoc args :verb :method/saa)))

;;; ===========================================================================
;;; Compact sexp surface — render / parse round-trip
;;; ===========================================================================

(defn render
  "Project a wf-IR node to a compact sexp EDN form (op-sym args child...).
   :wf/id is dropped (re-derivable); :wf/meta is not part of the code surface."
  [node]
  (list* (symbol (name (:wf/op node)))
         (:wf/args node)
         (mapv render (:wf/children node))))

(defn parse
  "Read a compact sexp EDN form (op-sym args child...) into a validated wf-IR
   node. Re-derives :wf/id; :wf/meta defaults to {}. Throws on an invalid
   result via hive-contracts.workflow.ast/edn->ast."
  [form]
  (let [[op args & kids] form]
    (ast/edn->ast
     {:wf/op       (keyword "wf.op" (name op))
      :wf/args     (or args {})
      :wf/children (mapv parse kids)
      :wf/id       []
      :wf/meta     {}})))
