(ns hive-workflows.algebra.refs
  "RefsAlgebra — a third interpreter over the ONE wf-IR: folds an AST into the
   verbs and named predicates it references. Same `ir/fold`, same seven ops as
   EvalAlgebra and DescribeAlgebra, so a new op cannot be added without this
   projection being confronted with it."
  (:require [hive-workflows.ir :as ir]))

(def ^:private empty-refs {:verbs #{} :predicates #{}})

(defn- child-refs
  "Union of the refs folded out of `node`'s children."
  [node ctx descend]
  (reduce (fn [acc c] (merge-with into acc (descend c ctx)))
          empty-refs
          (:wf/children node [])))

(defn- add-ref
  "Conj `v` under `k` when it is a NAMED reference; an inline fn predicate is not."
  [acc k v]
  (cond-> acc (keyword? v) (update k conj v)))

(defrecord RefsAlgebra []
  ir/IWorkflowAlgebra
  (a-seq  [_ node ctx descend] (child-refs node ctx descend))
  (a-par  [_ node ctx descend] (child-refs node ctx descend))
  (a-gate [_ node ctx descend] (add-ref (child-refs node ctx descend)
                                        :predicates (get-in node [:wf/args :when])))
  (a-loop [_ node ctx descend] (add-ref (child-refs node ctx descend)
                                        :predicates (get-in node [:wf/args :until])))
  (a-let  [_ node ctx descend] (child-refs node ctx descend))
  (a-call [_ node ctx descend] (add-ref (child-refs node ctx descend)
                                        :verbs (get-in node [:wf/args :verb])))
  (a-pure [_ node ctx descend] (child-refs node ctx descend)))

(defn refs
  "Fold `ast` into {:verbs #{kw} :predicates #{kw}} — every verb and named
   predicate the AST references. A gate folds BOTH branches: this is static
   reference collection, not evaluation."
  [ast]
  (ir/fold (->RefsAlgebra) ast {}))
