(ns hive-workflows.progress-bridge-test
  "HWF2-M5: an IR run wired with hive-contracts.workflow.progress/record-workflow-event!
   as its :sink feeds every :workflow/* node event into the progress projector
   SSOT and out through the projector sink as :workflow-transition frames."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as result]
            [hive-contracts.workflow.progress :as p]
            [hive-workflows.ir :as ir]
            [hive-workflows.algebra.eval :as ev]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(use-fixtures :each
  (fn [t]
    (p/clear-models!) (p/set-sink! nil)
    (t)
    (p/clear-models!) (p/set-sink! nil)))

(deftest ir-run-feeds-progress-projector
  (testing "eval WorkflowEvents route through the bridge to the projector sink"
    (let [frames (atom [])]
      (p/set-sink! (fn [ev data] (swap! frames conj [ev data])))
      (let [ast (ir/parse '(seq {} (call {:verb :fx/probe}) (pure {:value 1})))
            r   (ev/run ast {:sink p/record-workflow-event! :run-id "run-42"
                             :dispatch-fx (fn [_ _ _] (result/ok :ok))})]
        (is (result/ok? r))
        (testing "every projected frame is a literal :workflow-transition"
          (is (pos? (count @frames)))
          (is (every? #(= :workflow-transition (first %)) @frames)))
        (testing "boundary + node variants all reached the sink"
          (let [variants (set (map #(:variant (second %)) @frames))]
            (is (contains? variants "workflow/started"))
            (is (contains? variants "workflow/completed"))
            (is (contains? variants "workflow/step-started"))
            (is (contains? variants "workflow/step-completed"))))
        (testing "the run folded into the SSOT under its run-id"
          (is (= "run-42" (get-in (p/snapshot) [:workflows "run-42" :run-id]))))))))

(deftest failed-node-carries-error-frame
  (testing "a failing dispatch emits :workflow/*-failed frames carrying :error"
    (let [frames (atom [])]
      (p/set-sink! (fn [_ev data] (swap! frames conj data)))
      (let [r (ev/run (ir/call* {:verb :fx/boom})
                      {:sink p/record-workflow-event! :run-id "run-e"
                       :dispatch-fx (fn [_ _ _] (result/err :boom {}))})]
        (is (result/err? r))
        (is (some :error @frames) "at least one frame carries the error")))))
