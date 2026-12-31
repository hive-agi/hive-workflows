(ns hive-workflows.algebra.describe
  "DescribeAlgebra: a pure static fold from wf-IR to a description tree that
   structurally mirrors the AST. Backs `workflow describe` and carto edge
   derivation; cannot drift from the AST because it IS a fold of it."
  (:require [hive-workflows.ir :as ir]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- describe-node
  "Description map for `node` given its already-described children."
  [node child-descs]
  {:op       (:wf/op node)
   :id       (:wf/id node)
   :args     (:wf/args node)
   :children child-descs})

(defn- described-children [node ctx descend]
  (mapv #(descend % ctx) (:wf/children node)))

(defrecord DescribeAlgebra []
  ir/IWorkflowAlgebra
  (a-seq  [_ node ctx descend] (describe-node node (described-children node ctx descend)))
  (a-par  [_ node ctx descend] (describe-node node (described-children node ctx descend)))
  (a-gate [_ node ctx descend] (describe-node node (described-children node ctx descend)))
  (a-loop [_ node ctx descend] (describe-node node (described-children node ctx descend)))
  (a-let  [_ node ctx descend] (describe-node node (described-children node ctx descend)))
  (a-call [_ node ctx descend] (describe-node node (described-children node ctx descend)))
  (a-pure [_ node ctx descend] (describe-node node (described-children node ctx descend))))

(defn describe
  "Fold `ast` into its description tree (op/id/args/children mirror of the AST)."
  [ast]
  (ir/fold (->DescribeAlgebra) ast {}))
