(ns hive-workflows.frontend.goal-test
  "GoalCompiler front-end: GoalSpec -> injected IGoalPlanner -> Plan-EDN ->
   EXISTING compile-plan* -> wf-IR. Pure. Proves goal->IR lowering, :wf/meta
   goal+proof provenance, soundness-by-construction of the emitted plan, a
   stable order-independent plan id, planner injectability (DIP), and fail-loud
   :goal/no-plan at COMPILE time."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-contracts.workflow.ast :as ast]
            [hive-contracts.workflow.planner :as planner]
            [hive-workflows.frontend.goal :as goal]
            [hive-workflows.verify.soundness :as soundness]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private verb-index
  "Linear scan->test->commit chain plus an independent notify verb."
  {:demo/scan   {:provides #{[:carto/scanned]} :cost 1}
   :demo/test   {:requires #{[:carto/scanned]} :provides #{[:tests/green]} :cost 1}
   :demo/commit {:requires #{[:tests/green]} :provides #{[:work/committed]} :cost 1}
   :demo/notify {:provides #{[:human/notified]} :cost 1}})

(def ^:private goal-spec
  {:goal #{[:work/committed] [:human/notified]} :init #{}})

(deftest compile-goal-lowers-goal-to-ir
  (testing "goal -> IR: ok Result wrapping a valid wf-IR seq root"
    (let [res (goal/compile-goal goal-spec {:verb-index verb-index})]
      (is (result/ok? res))
      (let [ir (:ok res)]
        (is (ast/valid? ir) "compiled node conforms to WorkflowAST")
        (is (= :wf.op/seq (:wf/op ir)))))))

(deftest wf-meta-carries-goal-and-proof
  (testing ":wf/meta root provenance {:plan/source :goal-edn :goal :proof}"
    (let [ir (:ok (goal/compile-goal goal-spec {:verb-index verb-index}))
          m  (:wf/meta ir)]
      (is (= :goal-edn (:plan/source m)))
      (is (= (:goal goal-spec) (:goal m)) ":goal facts round-trip into meta")
      (is (= #{[:work/committed] [:human/notified] [:tests/green] [:carto/scanned]}
             (set (vals (:proof m))))
          ":proof names the Fact each step establishes")
      (is (= [:work/committed] (get-in m [:proof :demo/commit]))))))

(deftest emitted-plan-is-sound-by-construction
  (testing "the compiled plan passes the G2 soundness checker with :verb reader"
    (let [ped (:ok (goal/goal->plan-edn goal-spec {:verb-index verb-index}))]
      (is (result/ok? (soundness/check-soundness (:steps ped) #{} verb-index)))
      (is (= {:demo/scan   []
              :demo/test   [:demo/scan]
              :demo/commit [:demo/test]
              :demo/notify []}
             (into {} (map (juxt :id :depends-on)) (:steps ped)))
          ":depends-on wires each step to its precondition producer"))))

(deftest plan-id-is-stable-and-order-independent
  (testing "goal-plan-id is a value function of {:goal :init}, not fact order"
    (is (re-matches #"goal-[0-9a-f]+" (goal/goal-plan-id goal-spec)))
    (is (= (goal/goal-plan-id goal-spec)
           (goal/goal-plan-id {:goal #{[:human/notified] [:work/committed]} :init #{}})))
    (is (not= (goal/goal-plan-id goal-spec)
              (goal/goal-plan-id {:goal #{[:work/committed]} :init #{}})))))

(deftest unsatisfiable-goal-fails-loud-at-compile
  (testing ":goal/no-plan err names the unprovidable fact; compile never throws"
    (let [res (goal/compile-goal {:goal #{[:nope/impossible]} :init #{}}
                                 {:verb-index verb-index})]
      (is (result/err? res))
      (is (planner/no-plan? res))
      (is (= :goal/no-plan (:error res)))
      (is (= [[:nope/impossible]] (:unsatisfiable res))))))

(deftest planner-is-injectable-dip
  (testing "an injected IGoalPlanner overrides the default NaivePlanner"
    (let [stub (reify planner/IGoalPlanner
                 (plan-goal [_ _gs _vi _opts]
                   (result/ok {:steps [{:id :only :verb :only :depends-on []}]
                               :proof {:only [:stub/done]} :cost 1})))
          ir   (:ok (goal/compile-goal goal-spec {:planner stub :verb-index verb-index}))]
      (is (= :goal-edn (get-in ir [:wf/meta :plan/source])))
      (is (= {:only [:stub/done]} (get-in ir [:wf/meta :proof])))
      (is (= 1 (count (:wf/children ir))) "stub's single step -> one wave"))))
