(ns hive-workflows.engine-test
  "HWF2-M7 CombinatorWorkflowEngine: plan->IR->run through IWorkflowEngine, per-run
   status, node-addressed execute-step, cancel, and port conformance. Isolated
   (no hive-mcp): :method dispatch is injected via opts so no real runner fires."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-spi.workflow.engine :as spi]
            [hive-contracts.workflow.ports :as ports]
            [hive-workflows.engine :as engine]))

(def ^:private sample-plan
  {:id :demo :title "demo" :default-method :dag-wave
   :steps [{:id :a} {:id :b :depends-on [:a]} {:id :c :depends-on [:a]}]})

(defn- fake-method-dispatch [recorded]
  (fn [_verb args _ctx]
    (swap! recorded conj (:step/id args))
    (result/ok {:ran (:step/id args)})))

(def ^:private goal-verb-index
  {:demo/scan   {:provides #{[:carto/scanned]} :cost 1}
   :demo/test   {:requires #{[:carto/scanned]} :provides #{[:tests/green]} :cost 1}
   :demo/commit {:requires #{[:tests/green]} :provides #{[:work/committed]} :cost 1}
   :demo/notify {:provides #{[:human/notified]} :cost 1}})

(def ^:private sample-goal
  {:goal #{[:work/committed] [:human/notified]} :init #{}})

(deftest engine-satisfies-iworkflowengine
  (is (satisfies? spi/IWorkflowEngine (engine/combinator-engine)))
  (is (satisfies? ports/IIntrospectable (engine/combinator-engine))))

(deftest load-compiles-plan-to-ast
  (let [w (spi/load-workflow (engine/combinator-engine) nil {:plan sample-plan})]
    (is (:loaded? w))
    (is (= :wf.op/seq (get-in w [:ast :wf/op])))
    (is (string? (:workflow-id w)))))

(deftest execute-workflow-runs-plan-e2e
  (testing "plan -> IR -> run through the engine; every :method step dispatched"
    (let [recorded (atom [])
          e   (engine/combinator-engine)
          w   (spi/load-workflow e nil {:plan sample-plan})
          res (spi/execute-workflow e w {:dispatch-method (fake-method-dispatch recorded)})]
      (is (:success? res))
      (is (= #{:a :b :c} (set @recorded)) "all three steps ran")
      (testing "get-status reflects per-run state"
        (let [st (spi/get-status e (:workflow-id w))]
          (is (= :completed (:status st)))
          (is (= 3 (:steps-total st))))))))

(deftest execute-step-addresses-a-node-by-wf-id
  (testing ":wf/id [0 0] = wave 0, first call = step :a"
    (let [e (engine/combinator-engine)
          w (spi/load-workflow e nil {:plan sample-plan})
          recorded (atom [])
          res (spi/execute-step e w [0 0] {:dispatch-method (fake-method-dispatch recorded)})]
      (is (:success? res))
      (is (= [:a] @recorded)))))

(deftest execute-step-records-run-state-and-threads-context
  (let [e        (engine/combinator-engine)
        w        (spi/load-workflow e nil {:plan sample-plan})
        wid      (:workflow-id w)
        recorded (atom [])
        opts     {:dispatch-method (fake-method-dispatch recorded)}
        r1       (spi/execute-step e w [0 0] (assoc opts :env {:seed 1}))]
    (testing "a stepped run is recorded in the runs registry"
      (let [st (spi/get-status e wid)]
        (is (= :running (:status st)))
        (is (= 1 (:steps-completed st)))
        (is (= 3 (:steps-total st)))
        (is (= [0 0] (:last-step st)))))
    (testing "the step returns its context, and the next step inherits it"
      (is (= {:seed 1} (get-in r1 [:context :env])))
      (let [r2 (spi/execute-step e w [0 0] opts)]
        (is (:success? r2))
        (is (= {:seed 1} (get-in r2 [:context :env]))
            "prior env survives without the caller re-passing it")
        (is (= 2 (:steps-completed (spi/get-status e wid))))))
    (testing "an unaddressable node marks the run failed, not unknown"
      (let [r3 (spi/execute-step e w [9 9] opts)]
        (is (not (:success? r3)))
        (is (= :failed (:status (spi/get-status e wid))))))))

(deftest execute-step-unknown-node-fails-soft
  (let [e (engine/combinator-engine)
        w (spi/load-workflow e nil {:plan sample-plan})]
    (is (false? (:success? (spi/execute-step e w [9 9] {}))))))

(deftest get-status-unknown-run-is-unknown
  (is (= :unknown (:status (spi/get-status (engine/combinator-engine) "nope")))))

(deftest cancel-flips-a-running-run
  (let [e    (engine/combinator-engine)
        runs (:runs e)]
    (swap! runs assoc "run-x" {:workflow-id "run-x" :status :running})
    (let [r (spi/cancel-workflow e "run-x" {})]
      (is (:success? r))
      (is (= :cancelled (:status r)))
      (is (= :cancelled (:status (spi/get-status e "run-x")))))
    (testing "cancel on a non-running run is a soft no"
      (is (false? (:success? (spi/cancel-workflow e "run-x" {})))))))

(deftest validate-workflow-reports-dependency-order
  (let [e (engine/combinator-engine)
        w (spi/load-workflow e nil {:plan sample-plan})
        v (spi/validate-workflow e w)]
    (is (:valid? v))
    (is (= [[:a] [:b :c]] (:dependency-order v)))))

;;; ===========================================================================
;;; G5 — engine {:goal} branch: load-workflow accepts a GoalSpec, compiles it
;;; through the GoalCompiler front-end, and fails loud at compile time.
;;; ===========================================================================

(deftest load-compiles-goal-to-ast
  (testing "load-workflow accepts {:goal ...} alongside {:plan ...}"
    (let [w (spi/load-workflow (engine/combinator-engine) nil
                               {:goal sample-goal :verb-index goal-verb-index})]
      (is (:loaded? w))
      (is (= :wf.op/seq (get-in w [:ast :wf/op])))
      (is (= :goal-edn (get-in w [:ast :wf/meta :plan/source])))
      (is (= (:goal sample-goal) (get-in w [:ast :wf/meta :goal]))
          ":wf/meta carries the goal facts")
      (is (string? (:workflow-id w))))))

(deftest execute-goal-workflow-runs-waves-in-dep-order
  (testing "goal -> plan -> IR -> run; steps dispatched in dependency order"
    (let [recorded (atom [])
          e   (engine/combinator-engine)
          w   (spi/load-workflow e nil {:goal sample-goal :verb-index goal-verb-index})
          res (spi/execute-workflow e w {:dispatch-method (fake-method-dispatch recorded)})]
      (is (:success? res))
      (is (= #{:demo/scan :demo/test :demo/commit :demo/notify} (set @recorded))
          "every planner step dispatched")
      (let [pos (fn [k] (.indexOf ^java.util.List @recorded k))]
        (is (< (pos :demo/scan) (pos :demo/test) (pos :demo/commit))
            "each producer runs before its consumer")))))

(deftest validate-goal-workflow-reports-dependency-order
  (let [e (engine/combinator-engine)
        w (spi/load-workflow e nil {:goal sample-goal :verb-index goal-verb-index})
        v (spi/validate-workflow e w)]
    (is (:valid? v))
    (is (= [[:demo/notify :demo/scan] [:demo/test] [:demo/commit]]
           (:dependency-order v)))))

(deftest unsatisfiable-goal-errs-at-compile-not-runtime
  (testing ":goal/no-plan surfaces at load (compile) time, never at run time"
    (let [w (spi/load-workflow (engine/combinator-engine) nil
                               {:goal {:goal #{[:nope/x]} :init #{}}
                                :verb-index goal-verb-index})]
      (is (false? (:loaded? w)))
      (is (= :goal/no-plan (:error w)))
      (is (= [[:nope/x]] (:unsatisfiable w))))))
