(ns hive-workflows.goal-addon-test
  "Unit coverage for the swarm goal-* IAddon: handlers produce MCP-shaped
   responses, commands carry fn-value handlers (not vars — the CLI resolver
   requires fn?), and install!/stop! degrade to a no-op when the hive-mcp host
   is off the classpath (as it is in this test JVM)."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [hive-workflows.goal-addon :as ga]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def demo-vi
  (str "{:demo/scan {:provides #{[:carto/scanned]} :cost 1} "
       ":demo/test {:requires #{[:carto/scanned]} :provides #{[:tests/green]} :cost 1} "
       ":demo/commit {:requires #{[:tests/green]} :provides #{[:work/committed]} :cost 1} "
       ":demo/notify {:provides #{[:human/notified]} :cost 1}}"))

(defn- resp-text [resp] (str (get-in resp [:content 0 :text])))

(deftest goal-schema-handler-projects-contract
  (let [resp (#'ga/goal-schema-handler {})]
    (is (= "text" (get-in resp [:content 0 :type])))
    (is (str/includes? (resp-text resp) ":json-schema"))
    (is (not (:isError resp)))))

(deftest plan-goal-handler-synthesizes-sound-plan
  (let [resp (#'ga/plan-goal-handler
              {:goal_spec  "{:goal #{[:work/committed] [:human/notified]} :init #{}}"
               :verb_index demo-vi})
        txt  (resp-text resp)]
    (is (not (:isError resp)))
    (is (str/includes? txt ":sound? true"))
    (is (= 4 (count (re-seq #":verb " txt))))))

(deftest plan-goal-handler-rejects-unparseable-spec
  (let [resp (#'ga/plan-goal-handler {:goal_spec nil})]
    (is (:isError resp))
    (is (str/includes? (resp-text resp) ":goal/bad-input"))))

(deftest plan-goal-handler-rejects-non-map-verb-index
  (let [resp (#'ga/plan-goal-handler
              {:goal_spec  "{:goal #{[:a]} :init #{}}"
               :verb_index "[:not :a :map]"})]
    (is (:isError resp))
    (is (str/includes? (resp-text resp) ":goal/bad-input"))))

(deftest goal-run-handler-executes-satisfied-goal
  (testing "satisfied goal => 0-step plan => real in-mem engine execute, no dispatch"
    (let [resp (#'ga/goal-run-handler {:goal_spec  "{:goal #{[:x/done]} :init #{[:x/done]}}"
                                       :verb_index "{}"})
          txt  (resp-text resp)]
      (is (not (:isError resp)))
      (is (str/includes? txt ":run")))))

(deftest commands-carry-fn-value-handlers
  (testing "the CLI merged-handler resolver requires fn? — a Var handler is rejected"
    (let [cmds @#'ga/goal-commands]
      (is (= #{"goal-plan" "goal-run" "goal-schema"} (set (keys cmds))))
      (doseq [[cmd spec] cmds]
        (is (fn? (:handler spec))
            (str cmd " handler must be an fn value, not a var"))))))

(deftest install-and-stop-without-the-host
  (testing "the goal commands are contributed with no hive-mcp on the classpath"
    (ga/stop!)
    (let [{:keys [registered total]} (ga/install!)]
      (is (= #{"goal-plan" "goal-run" "goal-schema"} (set registered)))
      (is (= 3 total)))
    (is (= :stopped (ga/stop!)))))
