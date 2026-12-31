(ns hive-workflows.frontend.plan
  "IPlanCompiler — lowers a Plan-EDN {:id :title :steps [{:id :depends-on :method}]
   :default-method} into wf-IR: a Kahn topological grouping of the :depends-on DAG
   becomes a seq of par-waves of :method/* calls."
  (:require [hive-dsl.result :as result]
            [hive-contracts.workflow.ports :as ports]
            [hive-workflows.dag :as dag]
            [hive-workflows.ir :as ir]
            [hive-workflows.verify.soundness :as soundness]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def kahn-waves
  "Backward-compat alias — canonical home is hive-workflows.dag/kahn-waves.
   Group plan `steps` into Kahn dependency waves (vector of vectors of steps)."
  dag/kahn-waves)

(defn- step->call [default-method step]
  (ir/call* (merge (dissoc step :id :depends-on :method)
                   {:verb    (keyword "method" (name (or (:method step) default-method)))
                    :step/id (:id step)})))

(defn- wave->par [default-method wave]
  (ir/par* {} (mapv #(step->call default-method %) wave)))

(defn compile-plan*
  "Pure Plan-EDN -> wf-IR (seq of par-waves). Carries {:plan/id :plan/source} in
   :wf/meta of the root seq node."
  [{:keys [id steps default-method]} _opts]
  (ir/seq* {}
           (mapv #(wave->par (or default-method :dag-wave) %) (kahn-waves steps))
           {:plan/id id :plan/source :plan-edn}))

;; ---------------------------------------------------------------------------
;; Structural rules: each is `steps -> seq of {:path :message}`, pure, and the
;; report lists their errors in the order of `structural-rules`.

(defn- duplicate-id-errors
  [steps]
  (->> (map :id steps)
       frequencies
       (keep (fn [[id n]]
               (when (> n 1)
                 {:path [:steps] :message (str "duplicate step id " id)})))))

(defn- dangling-dependency-errors
  [steps]
  (let [id-set (set (map :id steps))]
    (for [s steps, d (:depends-on s) :when (not (id-set d))]
      {:path [:steps (:id s) :depends-on] :message (str "unknown dependency " d)})))

(defn- cycle-errors
  [steps]
  (try (kahn-waves steps) nil
       (catch clojure.lang.ExceptionInfo e
         (when (= :graph/cycle (:error (ex-data e)))
           [{:path [:steps] :message "dependency cycle"}]))))

(def ^:private structural-rules
  [duplicate-id-errors dangling-dependency-errors cycle-errors])

(defn- structural-errors
  [steps]
  (vec (mapcat #(% steps) structural-rules)))

(def ^:private soundness-messages
  "Rendering per soundness error id; an id outside the table renders as its name."
  {:plan/unsound     (fn [{:keys [step-id missing wave-idx]}]
                       (str "unsound: step " step-id " requires unmet " missing
                            " (wave " wave-idx ")"))
   :plan/opaque-verb (fn [{:keys [verb step-id wave-idx]}]
                       (str "opaque verb " verb " at step " step-id
                            " (wave " wave-idx ")"))})

(defn- soundness-error
  "The validation error one failed check-soundness Result folds into."
  [res]
  (let [render (get soundness-messages (:error res) (comp str :error))]
    {:path [:steps (:step-id res)] :message (render res)}))

(defn- report
  [errors]
  {:valid? (empty? errors) :errors (vec errors) :warnings []})

(defn validate-plan*
  "Structural Plan-EDN check: duplicate step ids, dangling :depends-on, cycles.
   Pure; never throws. With `opts` {:check-soundness? true :verb-index vi
   :init FactSet :opaque :skip|:reject} it ALSO folds a plan-soundness verdict
   (hive-workflows.verify.soundness/check-soundness) into :errors / :valid?.
   Opt-in: the 1-arity structural contract is unchanged."
  ([plan] (validate-plan* plan nil))
  ([{:keys [steps]} {:keys [check-soundness? verb-index init opaque]}]
   (let [errors (structural-errors steps)]
     (if (and check-soundness? (empty? errors))
       (let [res (soundness/check-soundness steps (or init #{}) verb-index
                                            {:opaque (or opaque :skip)})]
         (report (cond-> errors
                   (not (result/ok? res)) (conj (soundness-error res)))))
       (report errors)))))

(defrecord PlanCompiler []
  ports/IPlanCompiler
  (compile-plan  [_ plan-edn opts] (compile-plan* plan-edn opts))
  (validate-plan [_ plan-edn]      (validate-plan* plan-edn)))

(defn plan-compiler [] (->PlanCompiler))

(defn plan-edn->ir
  "Compile a Plan-EDN map to wf-IR via a fresh PlanCompiler."
  ([plan-edn] (plan-edn->ir plan-edn {}))
  ([plan-edn opts] (compile-plan* plan-edn opts)))
