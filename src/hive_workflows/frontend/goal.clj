(ns hive-workflows.frontend.goal
  "GoalCompiler front-end — compile a propositional GoalSpec to wf-IR by
   injecting an IGoalPlanner (DIP; default NaivePlanner), wrapping its emitted
   steps as a Plan-EDN {:id \"goal-<stable-hash>\" :steps :default-method}, and
   lowering that through the EXISTING plan front-end (compile-plan*). The root
   :wf/meta carries {:plan/source :goal-edn :goal <goal-facts> :proof <proof>}
   so every step stays provenance-linkable. A :goal/no-plan from the planner
   passes through as a fail-loud Result err at COMPILE time (never at run time).

   API (pure; total via hive-dsl Result where a planner failure is possible):
     (goal-plan-id goal-spec)              -> stable \"goal-<hex>\" plan id
     (goal->plan-edn goal-spec opts)       -> Result Plan-EDN | :goal/no-plan
     (plan-edn->goal-ir goal-spec ped opts)-> wf-IR (pure; no planner run)
     (compile-goal goal-spec opts)         -> Result wf-IR | :goal/no-plan
   opts keys (all optional): :planner (IGoalPlanner, default NaivePlanner),
   :verb-index (verb-id -> {:requires :provides :deletes :cost}),
   :default-method (dispatch method kw stamped on every compiled call,
   default :dag-wave)."
  (:require [hive-dsl.result :as result]
            [hive-contracts.workflow.planner :as planner]
            [hive-workflows.frontend.plan :as plan]
            [hive-workflows.planner.naive :as naive]
            [hive-workflows.facts :as wf-facts]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn goal-plan-id
  "Stable Plan-EDN id for `goal-spec`: \"goal-<hex>\" over its {:goal :init}
   value identity (order-independent; equal specs -> equal id)."
  [goal-spec]
  (let [g (planner/coerce-goal-spec goal-spec)]
    (str "goal-" (Integer/toHexString (hash [(set (:goal g)) (set (:init g))])))))

(defn- resolve-init
  "Resolve a GoalSpec `:init` value to a Result of a concrete FactSet. `init` is
   either a FactSet (returned ok as-is) or {:sources [IFactSource ...]} collected
   live via `wf-facts/collect` under `ctx`. An init-source err propagates."
  [init ctx]
  (if (and (map? init) (contains? init :sources))
    (wf-facts/collect (:sources init) ctx)
    (result/ok init)))

(defn goal->plan-edn
  "Run the injected planner over `goal-spec` and wrap its GoalPlan as a Plan-EDN
   {:id :steps :default-method :proof :cost}. The `goal-spec` :init may be a
   FactSet or {:sources [IFactSource ...]} — the latter is resolved live against
   opts :ctx (union-merged, fail-loud) before planning. Result err (:goal/no-plan
   or an init-source err) passes through unchanged. See the ns docstring for opts."
  ([goal-spec] (goal->plan-edn goal-spec {}))
  ([goal-spec {:keys [verb-index default-method] :as opts}]
   (result/bind
    (resolve-init (:init goal-spec) (:ctx opts))
    (fn [init-fs]
      (let [gs   (assoc goal-spec :init init-fs)
            impl (or (:planner opts) naive/default-planner)]
        (result/map-ok
         (planner/plan-goal impl gs verb-index opts)
         (fn [{:keys [steps proof cost]}]
           {:id             (goal-plan-id gs)
            :steps          steps
            :default-method (or default-method :dag-wave)
            :proof          proof
            :cost           cost})))))))

(defn plan-edn->goal-ir
  "Lower a goal-sourced Plan-EDN to wf-IR via compile-plan*, then stamp the root
   :wf/meta with goal provenance {:plan/source :goal-edn :goal <facts> :proof
   <proof>}. Pure — no planner run."
  [goal-spec plan-edn opts]
  (-> (plan/compile-plan* plan-edn opts)
      (update :wf/meta merge
              {:plan/source :goal-edn
               :goal        (set (:goal (planner/coerce-goal-spec goal-spec)))
               :proof       (:proof plan-edn)})))

(defn compile-goal
  "Compile `goal-spec` to wf-IR by planning then lowering, gating the emitted
   Plan-EDN through `plan/validate-plan*` with soundness checking on. Returns a
   Result: ok wf-IR (root :wf/meta carries goal + proof) | err :goal/no-plan
   {:unsatisfiable [Fact ...]} | err :goal/unsound-plan {:errors [...]} —
   fail-loud at COMPILE time. `:opaque` (:skip default | :reject) is read from
   opts, falling back to the GoalSpec."
  ([goal-spec] (compile-goal goal-spec {}))
  ([goal-spec opts]
   (result/bind
    (resolve-init (:init goal-spec) (:ctx opts))
    (fn [init-fs]
      (let [gs (assoc goal-spec :init init-fs)]
        (result/bind
         (goal->plan-edn gs opts)
         (fn [plan-edn]
           (let [verdict (plan/validate-plan*
                          plan-edn
                          {:check-soundness? true
                           :verb-index       (:verb-index opts)
                           :init             init-fs
                           :opaque           (or (:opaque opts) (:opaque goal-spec))})]
             (if (:valid? verdict)
               (result/ok (plan-edn->goal-ir gs plan-edn opts))
               (result/err :goal/unsound-plan {:errors (:errors verdict)}))))))))))