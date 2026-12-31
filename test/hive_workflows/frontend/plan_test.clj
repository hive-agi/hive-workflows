(ns hive-workflows.frontend.plan-test
  "HWF2-M7 IPlanCompiler: Kahn-wave lowering of a Plan-EDN into wf-IR + validation."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-contracts.workflow.ports :as ports]
            [hive-workflows.ir :as ir]
            [hive-workflows.frontend.plan :as plan]))

(def ^:private sample-plan
  {:id :demo :title "demo" :default-method :dag-wave
   :steps [{:id :a}
           {:id :b :depends-on [:a]}
           {:id :c :depends-on [:a]}
           {:id :d :depends-on [:b :c] :method :saa}]})

(deftest kahn-waves-groups-by-deps
  (let [waves (plan/kahn-waves (:steps sample-plan))]
    (is (= [#{:a} #{:b :c} #{:d}] (mapv (fn [w] (set (map :id w))) waves)))))

(deftest kahn-detects-cycle
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"cycle"
        (plan/kahn-waves [{:id :x :depends-on [:y]} {:id :y :depends-on [:x]}]))))

(deftest compile-plan-lowers-to-seq-of-pars
  (let [ast (plan/plan-edn->ir sample-plan)]
    (is (ir/valid? ast))
    (is (= :wf.op/seq (:wf/op ast)))
    (is (= :demo (get-in ast [:wf/meta :plan/id])))
    (testing "each wave is a par; 3 waves in order"
      (is (= 3 (count (:wf/children ast))))
      (is (every? #(= :wf.op/par (:wf/op %)) (:wf/children ast))))
    (testing "leaves are :method/* calls carrying :step/id; default method applied"
      (let [call (get-in ast [:wf/children 0 :wf/children 0])]
        (is (= :wf.op/call (:wf/op call)))
        (is (= :method/dag-wave (get-in call [:wf/args :verb])))
        (is (= :a (get-in call [:wf/args :step/id])))))
    (testing "per-step :method overrides the default"
      (is (= :method/saa (get-in ast [:wf/children 2 :wf/children 0 :wf/args :verb]))))))

(deftest validate-plan-flags-problems
  (testing "valid plan passes"
    (is (:valid? (plan/validate-plan* sample-plan))))
  (testing "dangling dependency"
    (let [v (plan/validate-plan* {:steps [{:id :a :depends-on [:ghost]}]})]
      (is (not (:valid? v)))
      (is (some #(re-find #"unknown dependency" (:message %)) (:errors v)))))
  (testing "duplicate ids"
    (let [v (plan/validate-plan* {:steps [{:id :a} {:id :a}]})]
      (is (not (:valid? v)))
      (is (some #(re-find #"duplicate" (:message %)) (:errors v)))))
  (testing "cycle"
    (is (not (:valid? (plan/validate-plan*
                       {:steps [{:id :x :depends-on [:y]} {:id :y :depends-on [:x]}]}))))))

(deftest plancompiler-satisfies-port
  (let [c (plan/plan-compiler)]
    (is (satisfies? ports/IPlanCompiler c))
    (is (ir/valid? (ports/compile-plan c sample-plan {})))
    (is (:valid? (ports/validate-plan c sample-plan)))))
