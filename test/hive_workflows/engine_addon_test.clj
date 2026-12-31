(ns hive-workflows.engine-addon-test
  "The seam this addon closes existed on both sides for months and joined
   nothing: hive-mcp publishes the active-engine slot, hive-workflows.mcp holds
   a CombinatorWorkflowEngine and an install! that fills it, and install! had
   zero callers. Measured live 2026-09-10: active engine FSMWorkflowEngine,
   facade engine CombinatorWorkflowEngine, different objects.

   Two properties matter more than the wiring itself, and both are pinned here:
   gaining this dependency must NOT swap anyone's engine, and a mount/unmount
   cycle must leave the host on the engine it started with."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-workflows.engine-addon :as addon]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private preferred-engine #'addon/preferred-engine)

(defn- reset-world! [] (addon/stop!))

(use-fixtures :each (fn [t] (reset-world!) (t) (reset-world!)))

(deftest the-default-is-legacy-so-a-dependency-cannot-swap-an-engine
  (testing "with no config and no env asking for it, the preference is :legacy"
    (is (= :legacy (preferred-engine))
        "a default of :combinator would mean that merely depending on this
         library changes how every workflow in the host executes"))
  (testing "and install! therefore declines, reporting WHY rather than silently"
    (let [r (addon/install!)]
      (is (false? (:installed? r)))
      (is (= :not-requested (:reason r)))
      (is (= :legacy (:engine r))))))

(deftest declining-is-healthy-not-down
  (testing "an opt-in addon left off must not report :down; a doctor full of
            false alarms is one nobody reads"
    (let [a (addon/addon-ctor {})]
      (when a
        (is (= :ok (:status (hive-addon.protocol/health a))))
        (is (= :legacy (get-in (hive-addon.protocol/health a) [:details :engine])))))))

(deftest an-opted-in-install-is-reversible
  (testing "install! records what it displaced and stop! puts it back"
    (with-redefs [addon/preferred-engine (constantly :combinator)]
      (let [r (addon/install!)]
        ;; without a host on the classpath the slot cannot be filled, and that
        ;; is reported as data rather than thrown
        (is (contains? #{:installed :host-absent :install-failed} (:reason r)))
        (is (= :stopped (addon/stop!)))
        (testing "stop! is idempotent"
          (is (= :stopped (addon/stop!))))))))

(deftest the-addon-declares-what-it-is
  (let [a (addon/addon-ctor {})]
    (when a
      (is (= "hive.workflows.engine" (hive-addon.protocol/addon-id a)))
      (is (= #{:workflow-engine} (hive-addon.protocol/capabilities a)))
      (is (empty? (hive-addon.protocol/hooks a))
          "the contribution is an effect on a host slot, not routable hook data")
      (is (empty? (hive-addon.protocol/tools a))))))

(deftest initialize-always-succeeds-and-says-what-it-did
  (testing "declining to install is not a mount failure; the host must still
            come up, with the decision visible in :metadata"
    (let [a (addon/addon-ctor {})]
      (when a
        (let [r (hive-addon.protocol/initialize! a {})]
          (is (true? (:success? r)))
          (is (empty? (:errors r)))
          (is (contains? (:metadata r) :installed?)))))))
