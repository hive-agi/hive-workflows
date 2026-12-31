(ns hive-workflows.saa-run-test
  "The thinker-path caller of :saa/run-workflow, tested against a recording emit
   port (no hive-mcp, no hive.events registry): the effect data it builds, what
   it refuses, what it reports, and that the saa addon contributes the
   `workflow saa run` command."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-addon.protocol :as proto]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-workflows.saa-addon :as saa-addon]
            [hive-workflows.saa-run :as saa-run]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private base {:task "plan it" :agent_id "thinker-1" :directory "/p"})

(defn- scenario-params [scenario]
  (case scenario
    :defaults        base
    :explicit-mode   (assoc base :execution_mode "dag-wave" :store_plan "false" :run_id "r1")
    :blank-task      (assoc base :task "  ")
    :missing-all     {}
    :string-store    (assoc base :store_plan "true")))

(defn exercise-run
  "Run the caller for `scenario` against a recording emit port and report what
   was emitted and what the caller answered."
  [scenario]
  (let [emitted (atom [])
        emit!   (fn [id data] (swap! emitted conj [id data]) (r/ok {:emitted id}))
        res     (saa-run/start! emit! (scenario-params scenario))]
    {:ok?     (r/ok? res)
     :error   (:error res)
     :missing (:missing res)
     :started? (get-in res [:ok :started?])
     :emitted @emitted}))

(def ^:private expected-defaults
  {:ok? true :error nil :missing nil :started? true
   :emitted [[:saa/run-workflow {:task "plan it" :agent-id "thinker-1" :directory "/p"
                                 :store-plan? true :execution-mode :forge}]]})

(deftrifecta saa-run-caller
  hive-workflows.saa-run-test/exercise-run
  {:golden-path "test/hive_workflows/golden/saa_run_caller.edn"
   :cases {:defaults :defaults :explicit-mode :explicit-mode
           :blank-task :blank-task :missing-all :missing-all
           :string-store :string-store}
   :gen (gen/elements [:defaults :explicit-mode :blank-task :missing-all :string-store])
   :pred (fn [{:keys [ok? emitted error missing]}]
           (if ok?
             (and (= 1 (count emitted))
                  (= :saa/run-workflow (ffirst emitted))
                  (keyword? (:execution-mode (second (first emitted))))
                  (boolean? (:store-plan? (second (first emitted)))))
             (and (= :saa.run/missing-params error)
                  (empty? emitted)
                  (seq missing))))
   :num-tests 10
   :mutations [["always-emits-with-defaults" (fn [_] (exercise-run :defaults))]
               ["never-refuses" (fn [scenario]
                                  (exercise-run (if (#{:blank-task :missing-all} scenario)
                                                  :defaults scenario)))]]})

(deftest defaults-name-the-forge-thinker-path
  (is (= expected-defaults (exercise-run :defaults))))

(deftest explicit-params-override-the-defaults
  (let [{:keys [emitted]} (exercise-run :explicit-mode)]
    (is (= {:task "plan it" :agent-id "thinker-1" :directory "/p" :store-plan? false
            :execution-mode :dag-wave :run-id "r1"}
           (second (first emitted))))))

(deftest refusal-names-every-missing-param-and-emits-nothing
  (let [out (exercise-run :missing-all)]
    (is (= :saa.run/missing-params (:error out)))
    (is (= ["task" "agent_id" "directory"] (:missing out)))
    (is (= [] (:emitted out)))))

(deftest an-emit-failure-is-the-answer
  (let [res (saa-run/start! (fn [_ _] (r/err :saa.run/fx-handler-missing {:fx :saa/run-workflow})) base)]
    (is (r/err? res))
    (is (= :saa.run/fx-handler-missing (:error res)))))

(deftest default-emit-port-is-loud-without-a-registered-handler
  (testing "hive.events.fx only logs an unknown effect; the port must not report a start"
    (let [fx-get (requiring-resolve 'hive.events.fx/get-fx)]
      (when-not (fx-get :saa/run-workflow)
        (let [res (saa-run/emit-fx! :saa/run-workflow {:task "t"})]
          (is (r/err? res))
          (is (= :saa.run/fx-handler-missing (:error res))))))))

(deftest default-emit-port-runs-the-registered-effect
  (let [reg!   (requiring-resolve 'hive.events.fx/reg-fx)
        unreg! (requiring-resolve 'hive.events.fx/unreg-fx)
        get-fx (requiring-resolve 'hive.events.fx/get-fx)
        seen   (atom nil)
        prior  (get-fx :saa/run-workflow)]
    (try
      (reg! :saa/run-workflow (fn [data] (reset! seen data)))
      (let [res (saa-run/start! saa-run/emit-fx! base)]
        (is (r/ok? res))
        (is (= "plan it" (:task @seen)))
        (is (= :forge (:execution-mode @seen))))
      (finally
        (if prior (reg! :saa/run-workflow prior) (unreg! :saa/run-workflow))))))

;; =============================================================================
;; The command and its contribution
;; =============================================================================

(deftest run-handler-answers-mcp-text
  (let [h (get-in (saa-run/contribution (fn [id _] (r/ok {:emitted id}))) ["saa" :handler :run])
        ok (h base)
        bad (h {})]
    (is (not (:isError ok)))
    (is (true? (:started? (edn/read-string (:text ok)))))
    (is (true? (:isError bad)))
    (is (= :saa.run/missing-params (:error (edn/read-string (:text bad)))))))

(deftest saa-addon-contributes-and-retracts-the-run-command
  (let [calls (atom [])
        addon (saa-addon/make-addon (constantly saa-addon/act-variants))]
    (try
      (proto/initialize! addon {:runtime/ports {:tools/invoke (fn [_ _] nil)}})
      (doseq [t saa-addon/contribution-targets]
        (is (contains? (addon-cmds/get-commands t) "saa") (str t " carries the saa group")))
      (is (fn? (get-in (addon-cmds/get-commands "workflow") ["saa" :handler :run])))
      (proto/shutdown! addon)
      (doseq [t saa-addon/contribution-targets]
        (is (not (contains? (addon-cmds/get-commands t) "saa")) (str t " retracted")))
      (finally (proto/shutdown! addon) (reset! calls [])))))
