(ns hive-workflows.facts-test
  "IFactSource boundary seam: StaticFactSource, FnProbeFactSource (behaviour-as-
   data; a throwing probe degrades to fact-absent and never throws), merge-sources
   union fanout, and compile-goal resolving a {:sources [...]} :init live at
   compile time (static + fn-probe reading opts :ctx)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-contracts.workflow.facts :as facts]
            [hive-workflows.facts :as sut]
            [hive-workflows.frontend.goal :as goal]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private verb-index
  "One verb needing [:wf/start] to provide [:wf/done] — init is the only lever."
  {:mk-done {:requires #{[:wf/start]} :provides #{[:wf/done]} :cost 1}})

(deftest static-source-returns-its-set
  (testing "StaticFactSource: current-facts ok wrapping the canonical FactSet"
    (is (= (r/ok #{[:a/x] [:b/y 1]})
           (facts/current-facts (sut/static-source #{[:a/x] [:b/y 1]}) {})))
    (is (= (r/ok #{})
           (facts/current-facts (sut/static-source #{}) nil))
        "ctx is ignored; empty set round-trips")))

(deftest fn-probe-true-false-and-throwing-degrade-to-absent
  (testing "present iff probe truthy; ctx flows; a throwing probe -> fact-absent"
    (let [src (sut/fn-probe-source
               {[:t/present] (fn [_ctx] true)
                [:t/absent]  (fn [_ctx] false)
                [:t/ctx]     (fn [ctx] (:ready? ctx))
                [:t/boom]    (fn [_ctx] (throw (ex-info "probe blew up" {})))})]
      (is (= (r/ok #{[:t/present] [:t/ctx]})
             (facts/current-facts src {:ready? true}))
          "true + truthy-ctx present; false + throwing absent")
      (is (= (r/ok #{[:t/present]})
             (facts/current-facts src {:ready? false}))
          "ctx probe false now; throwing probe still degrades to absent")
      (is (r/ok? (facts/current-facts src {}))
          "boundary NEVER throws despite a throwing probe"))))

(deftest merge-sources-unions-and-short-circuits
  (testing "union fanout across sources; the first err short-circuits"
    (let [a (sut/static-source #{[:a/one]})
          b (sut/fn-probe-source {[:b/two] (fn [_] true)})]
      (is (= (r/ok #{[:a/one] [:b/two]})
             (facts/current-facts (sut/merge-sources [a b]) {}))
          "two sources -> set-union of their facts")
      (is (= (r/ok #{})
             (facts/current-facts (sut/merge-sources []) {}))
          "no sources -> empty union")
      (let [down (reify facts/IFactSource
                   (current-facts [_ _ctx] (r/err :src/down {:which :b})))]
        (is (= (r/err :src/down {:which :b})
               (facts/current-facts (sut/merge-sources [a down]) {}))
            "an erroring source short-circuits the union, fail-loud")))))

(deftest compile-goal-resolves-static-source-init-at-compile-time
  (testing "compile-goal :init {:sources [static]} resolves before planning"
    (let [reachable (goal/compile-goal
                     {:goal #{[:wf/done]} :init {:sources [(sut/static-source #{[:wf/start]})]}}
                     {:verb-index verb-index})]
      (is (r/ok? reachable) "resolved init #{[:wf/start]} makes [:wf/done] reachable"))
    (let [blocked (goal/compile-goal
                   {:goal #{[:wf/done]} :init {:sources [(sut/static-source #{})]}}
                   {:verb-index verb-index})]
      (is (r/err? blocked))
      (is (= :goal/no-plan (:error blocked)))
      (is (= [[:wf/done] [:wf/start]] (:unsatisfiable blocked))
          "empty source -> [:wf/start] unprovidable -> fail-loud at COMPILE time"))))

(deftest compile-goal-resolves-fn-probe-init-via-ctx
  (testing "an fn-probe init source reads opts :ctx at compile time"
    (let [spec {:goal #{[:wf/done]}
                :init {:sources [(sut/fn-probe-source
                                  {[:wf/start] (fn [ctx] (:ready? ctx))})]}}]
      (is (r/ok? (goal/compile-goal spec {:verb-index verb-index :ctx {:ready? true}}))
          "probe true -> [:wf/start] in resolved init -> plan found")
      (is (r/err? (goal/compile-goal spec {:verb-index verb-index :ctx {:ready? false}}))
          "probe false -> [:wf/start] absent -> :goal/no-plan"))))

(deftest compile-goal-back-compat-plain-factset-init
  (testing "a plain FactSet :init still works unchanged (back-compat)"
    (is (r/ok? (goal/compile-goal {:goal #{[:wf/done]} :init #{[:wf/start]}}
                                  {:verb-index verb-index})))))
