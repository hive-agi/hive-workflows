(ns hive-workflows.demo.goal-verbs-e2e-test
  "GOAL-G7 full E2E over the demo verb pack: GoalSpec -> planner -> Plan-EDN
   (two chains; notify parallelizes into wave 0) -> soundness ok -> wf-IR ->
   ev/run with a fake :dispatch-method that flips a world FactSet -> the
   :workflow/* lifecycle captured through a sink, steps dispatched in dependency
   order. Also covers injected step-failure, fail-loud unsatisfiable goals, and
   the manual replan (refresh init facts, recompile, diff plans)."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-spi.workflow.engine :as spi]
            [hive-spi.workflow.events :as wev]
            [hive-workflows.dag :as dag]
            [hive-workflows.demo.goal-verbs :as demo]
            [hive-workflows.engine :as engine]
            [hive-workflows.frontend.goal :as goal]
            [hive-workflows.verify.soundness :as sound]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- variants [events] (mapv :adt/variant events))

(defn- well-nested?
  "True iff the :workflow/step-* substream is a balanced, properly-nested
   bracket sequence: running depth never negative and closes at zero (the nested
   DFS emission a flat FSM cannot model)."
  [vs]
  (loop [d 0, vs vs]
    (if-let [v (first vs)]
      (case v
        :workflow/step-started   (recur (inc d) (rest vs))
        :workflow/step-completed (if (pos? d) (recur (dec d) (rest vs)) false)
        (recur d (rest vs)))
      (zero? d))))

(defn- failing-dispatch [fail-vid recorded]
  (fn [_verb args _ctx]
    (let [vid (:step/id args)]
      (swap! recorded conj vid)
      (if (= vid fail-vid) (r/err :demo/step-failed {:verb vid}) (r/ok {:ran vid})))))

;;; ===========================================================================
;;; plan / soundness / lowering
;;; ===========================================================================

(deftest planner-emits-two-chains-notify-parallelizes
  (testing "goal -> plan: scan->test->commit chain plus an independent notify;
            notify shares the first dependency wave with scan"
    (let [ped   (goal/goal->plan-edn demo/goal-spec {:verb-index demo/verb-index})
          plan  (:ok ped)
          steps (:steps plan)
          waves (mapv (fn [w] (set (map :id w))) (dag/kahn-waves steps))]
      (is (r/ok? ped))
      (is (= #{:demo/scan :demo/test :demo/commit :demo/notify} (set (map :id steps))))
      (is (= 3 (count waves)))
      (is (= #{:demo/scan :demo/notify} (first waves))
          "notify parallelizes into wave 0 alongside scan (two independent chains)")
      (is (= #{:demo/test} (second waves)))
      (is (= #{:demo/commit} (nth waves 2)))
      (is (= 4 (:cost plan)) "cost = sum of the four distinct verb costs")
      (is (= demo/scanned (get-in plan [:proof :demo/scan]))
          "proof maps each step to the fact it establishes"))))

(deftest emitted-plan-is-sound
  (testing "the emitted plan passes the soundness checker against the demo verb-index"
    (let [plan (:ok (goal/goal->plan-edn demo/goal-spec {:verb-index demo/verb-index}))
          res  (sound/check-soundness (:steps plan) (:init demo/goal-spec) demo/verb-index)]
      (is (r/ok? res))
      (is (true? (get-in res [:ok :sound]))))))

(deftest compile-goal-lowers-to-ir-with-provenance
  (testing "compile-goal -> wf-IR carrying goal + proof provenance in root :wf/meta"
    (let [ir-r (goal/compile-goal demo/goal-spec {:verb-index demo/verb-index})
          ir   (:ok ir-r)]
      (is (r/ok? ir-r))
      (is (= :wf.op/seq (:wf/op ir)))
      (is (= :goal-edn (get-in ir [:wf/meta :plan/source])))
      (is (= (:goal demo/goal-spec) (get-in ir [:wf/meta :goal])))
      (is (= demo/notified (get-in ir [:wf/meta :proof :demo/notify]))))))

;;; ===========================================================================
;;; live-shape run through the engine (fake dispatch + event sink)
;;; ===========================================================================

(deftest e2e-run-captures-workflow-events-in-dep-order
  (testing "goal -> plan -> IR -> ev/run: steps dispatched in dependency order,
            the fake world reaches the goal, and the :workflow/* lifecycle is
            captured via the sink"
    (let [world    (atom #{})
          recorded (atom [])
          events   (atom [])
          e        (engine/combinator-engine)
          w        (spi/load-workflow e nil {:goal demo/goal-spec :verb-index demo/verb-index})
          res      (spi/execute-workflow e w {:dispatch-method (demo/fake-dispatch world recorded)
                                              :sink (fn [ev] (swap! events conj ev))})
          vs       (variants @events)
          pos      (fn [k] (.indexOf ^java.util.List @recorded k))]
      (is (:loaded? w))
      (is (:success? res))
      (is (= #{:demo/scan :demo/test :demo/commit :demo/notify} (set @recorded))
          "every planner step dispatched")
      (is (< (pos :demo/scan) (pos :demo/test) (pos :demo/commit))
          "each producer runs before its consumer")
      (is (set/subset? (:goal demo/goal-spec) @world)
          "fake handlers flipped the world FactSet to satisfy the goal")
      (is (seq @events) "events captured through the sink")
      (is (= :workflow/started (first vs)))
      (is (= :workflow/completed (last vs)))
      (is (wev/terminal? (last @events)))
      (is (= (count (filter #{:workflow/step-started} vs))
             (count (filter #{:workflow/step-completed} vs)))
          "balanced step lifecycle")
      (is (well-nested? vs) "step events form a properly-nested bracket sequence")
      (is (not (some #{:workflow/step-failed :workflow/failed} vs))
          "no failures on the happy path")
      (is (every? #(= (:run-id (first @events)) (:run-id %)) @events)
          "all events share the run-id"))))

(deftest injected-step-failure-surfaces-failed-events
  (testing "a failing step bubbles :workflow/step-failed + :workflow/failed and
            fails the run; the downstream commit never dispatches"
    (let [recorded (atom [])
          events   (atom [])
          e        (engine/combinator-engine)
          w        (spi/load-workflow e nil {:goal demo/goal-spec :verb-index demo/verb-index})
          res      (spi/execute-workflow e w {:dispatch-method (failing-dispatch :demo/test recorded)
                                              :sink (fn [ev] (swap! events conj ev))})
          vs       (variants @events)]
      (is (not (:success? res)))
      (is (some #{:workflow/step-failed} vs))
      (is (some #{:workflow/failed} vs))
      (is (not (contains? (set @recorded) :demo/commit))
          "commit is downstream of the failed test and never runs"))))

;;; ===========================================================================
;;; fail-loud + manual replan
;;; ===========================================================================

(deftest unsatisfiable-goal-fails-loud-at-compile
  (testing "a goal needing an unprovidable fact errs :goal/no-plan at compile,
            naming the fact"
    (let [res (goal/compile-goal {:goal #{[:world/peace]} :init #{}}
                                 {:verb-index demo/verb-index})]
      (is (r/err? res))
      (is (= :goal/no-plan (:error res)))
      (is (= [[:world/peace]] (:unsatisfiable res))))))

(deftest manual-replan-drops-satisfied-steps
  (testing "refresh init facts (scan already done) and recompile: the replan
            elides the satisfied step (repair-not-restart)"
    (let [orig       (:ok (goal/goal->plan-edn demo/goal-spec {:verb-index demo/verb-index}))
          replan     (:ok (goal/goal->plan-edn (assoc demo/goal-spec :init #{demo/scanned})
                                               {:verb-index demo/verb-index}))
          orig-ids   (set (map :id (:steps orig)))
          replan-ids (set (map :id (:steps replan)))]
      (is (= #{:demo/scan :demo/test :demo/commit :demo/notify} orig-ids))
      (is (= #{:demo/test :demo/commit :demo/notify} replan-ids))
      (is (= #{:demo/scan} (set/difference orig-ids replan-ids))
          "only scan is dropped once [:carto/scanned] is an init fact"))))
