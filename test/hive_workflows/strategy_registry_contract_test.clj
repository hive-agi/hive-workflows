(ns hive-workflows.strategy-registry-contract-test
  "The owner-scoped registry contract, run against the test stub and, when the
   host is on the classpath, against the host registry too. The stub stands in
   for the host in hive-workflows' tests, so both must give the same answers."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-spi.workflow.strategy :as strategy]
            [hive-workflows.stub.strategy-registry :as stub]
            [hive-workflows.strategy-registry :as port]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- host-registry
  "The host registry as the same map `stub/make` answers, or nil off-host."
  []
  (let [f (fn [n] (result/rescue nil
                    (requiring-resolve
                     (symbol "hive-mcp.workflows.strategy-registry" n))))]
    (when-let [register! (f "register!")]
      {:register!            register!
       :deregister-by-owner! (f "deregister-by-owner!")
       :lookup               (f "lookup")
       :all-methods          (f "all-methods")})))

(defn- strategy-answering [v]
  (reify strategy/IDispatchStrategy
    (dispatch [_ _ _] (result/ok v))))

(defn- check-contract
  "Assert the registry contract on `r`. Uses keys of its own and removes them,
   so a shared registry is left as it was found."
  [r]
  (let [{:keys [register! deregister-by-owner! lookup all-methods]} r
        a      :hive-workflows.contract/owner-a
        b      :hive-workflows.contract/owner-b
        m1     :hive-workflows-contract-one
        m2     :hive-workflows-contract-two
        s1     (strategy-answering 1)
        s2     (strategy-answering 2)
        others (fn [] (remove #{m1 m2} (all-methods)))
        before (vec (others))]
    (try
      (testing "an unregistered method has no entry"
        (is (nil? (lookup m1))))
      (testing "a first registration is :ok and carries its owner and strategy"
        (is (= :ok (register! a m1 {:strategy s1})))
        (is (= a (:owner (lookup m1))))
        (is (identical? s1 (:strategy (lookup m1))))
        (is (some #{m1} (all-methods))))
      (testing "the same owner replaces its own entry"
        (is (= :replaced (register! a m1 {:strategy s2})))
        (is (identical? s2 (:strategy (lookup m1)))))
      (testing "another owner cannot take a method that is held"
        (is (= :conflict (register! b m1 {:strategy s1})))
        (is (= a (:owner (lookup m1))))
        (is (identical? s2 (:strategy (lookup m1)))))
      (testing "removal is scoped to the owner"
        (is (= :ok (register! b m2 {:strategy s1})))
        (is (= #{m1} (deregister-by-owner! a)))
        (is (nil? (lookup m1)))
        (is (= b (:owner (lookup m2))))
        (is (not-any? #{m1} (all-methods))))
      (testing "removing an owner that holds nothing removes nothing"
        (is (= #{} (deregister-by-owner! a))))
      (testing "entries of other owners are left as they were"
        (is (= before (vec (others)))))
      (finally
        (deregister-by-owner! a)
        (deregister-by-owner! b)))))

(deftest the-stub-keeps-the-registry-contract
  (check-contract (stub/make)))

(deftest the-host-registry-keeps-the-same-contract
  (if-let [host (host-registry)]
    (check-contract host)
    (println "strategy-registry contract: host registry not on the classpath;"
             "only the stub was checked")))

(deftest the-port-reads-a-bound-registry
  (let [r (stub/make)
        s (strategy-answering :x)]
    ((:register! r) :owner :bound-method {:strategy s})
    (binding [port/*registry* r]
      (is (port/present?))
      (is (identical? s (:strategy (port/lookup :bound-method))))
      (is (= #{:bound-method} (port/all-methods)))
      (is (identical? s (port/strategy-or-default :bound-method)))
      (testing "an unregistered method dispatches to :wf/no-strategy, never nil"
        (is (= :wf/no-strategy
               (:error (strategy/dispatch (port/strategy-or-default :absent) {} {})))))
      (testing "a registered default answers for an unregistered method"
        ((:register! r) :owner port/default-method {:strategy s})
        (is (identical? s (port/strategy-or-default :absent)))))))
