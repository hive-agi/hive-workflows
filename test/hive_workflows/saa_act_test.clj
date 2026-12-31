(ns hive-workflows.saa-act-test
  "Contract suite for the SAA Act compositions over a recording host double:
   the plan store (memory add, then plan-to-kanban) and the :forge dispatch mode
   (plan_id-scoped survey, then strike)."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-workflows.saa-act :as act]
            [hive-workflows.saa-host-double :as host]
            [clojure.string :as str]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def plan
  {:id    "plan-saa-1"
   :title "Fix the login flow"
   :steps [{:id "s1" :title "Reproduce" :description "run ```clojure\n(login)\n```"}
           {:id "s2" :title "Patch" :depends-on ["s1"]}]})

(def converted
  {:success true :plan-id "m1" :task-ids ["t1" "t2"] :kg-edges ["e1" "e2" "e3"] :edge-count 3})

;; =============================================================================
;; Host double conformance
;; =============================================================================

(defn- thrown
  "[message ex-data] of the ExceptionInfo (f) throws, or nil when it returns."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e [(ex-message e) (ex-data e)])))

(defn- thrown-data
  [f]
  (second (thrown f)))

(defn- host-fn
  "The host var `sym` resolved, or nil when the host is not on the classpath."
  [sym]
  (try (requiring-resolve sym) (catch Exception _ nil)))

(deftest host-double-conforms-to-host-response-builders
  (let [mcp-json  (try (requiring-resolve 'hive-mcp.tools.core/mcp-json) (catch Exception _ nil))
        mcp-error (try (requiring-resolve 'hive-mcp.tools.core/mcp-error) (catch Exception _ nil))]
    (if (and mcp-json mcp-error)
      (testing "the double builds exactly what the host builds"
        (is (= (mcp-json converted) (host/json-response converted)))
        (is (= (mcp-error "boom") (host/error-response "boom"))))
      (testing "host absent: the double keeps the host's documented shapes"
        (is (= {:type "text" :text "{\"a\":1}"} (host/json-response {:a 1})))
        (is (= {:type "text" :text "boom" :isError true} (host/error-response "boom")))))))

(deftest host-double-carries-only-host-tools
  (let [double-invoke (:invoke (host/recording-host (constantly (host/json-response {}))))]
    (testing "a tool outside the catalog throws the host port's error"
      (is (= ["Host tool unavailable." {:error :addon/tool-unavailable}]
             (thrown #(double-invoke "kanban" {:command "plan-to-kanban"}))
             (thrown #(double-invoke "workflow" {:command "forge strike"}))))
      (when-let [invoke-registered (host-fn 'hive-mcp.addons.runtime-ports/invoke-registered-tool!)]
        (is (= (thrown #(invoke-registered (constantly []) "kanban" {}))
               (thrown #(double-invoke "kanban" {}))))))
    (when-let [advertised (host-fn 'hive-mcp.tools.registry/get-advertised-tools)]
      (testing "every tool the double carries is one the host advertises"
        (let [names (set (map :name (advertised)))]
          (is (every? names host/host-tool-names)
              (str "double carries tools the host lacks: "
                   (remove names host/host-tool-names))))))))

;; =============================================================================
;; Response reading
;; =============================================================================

(deftest read-response-normalizes-host-shapes
  (testing "text, content envelope and bare content vector read the same body"
    (doseq [resp [(host/json-response {:id "m1"})
                  (host/content-response {:id "m1"})
                  (:content (host/content-response {:id "m1"}))]]
      (is (= {:error? false :body {:id "m1"} :text "{\"id\":\"m1\"}"}
             (act/read-response host/read-json resp)))))

  (testing "an isError response is an error and keeps its text"
    (is (= {:error? true :body nil :text "nope"}
           (act/read-response host/read-json (host/error-response "nope")))))

  (testing "no text payload is an error; unparseable text has no body"
    (is (:error? (act/read-response host/read-json nil)))
    (is (:error? (act/read-response host/read-json {:content []})))
    (is (= {:error? false :body nil :text "not json"}
           (act/read-response host/read-json {:type "text" :text "not json"})))
    (is (nil? (:body (act/read-response host/read-json (host/json-response [1 2])))))))

;; =============================================================================
;; Plan store
;; =============================================================================

(deftest plan-memory-content-carries-the-plan
  (let [content (act/plan->memory-content plan)]
    (is (= "# Fix the login flow" (first (str/split-lines content))))
    (is (= plan (host/edn-block content))))
  (testing "a multi-line or absent title stays one header line"
    (is (= "# a b" (first (str/split-lines (act/plan->memory-content {:title "a\n b" :steps []})))))
    (is (= "# SAA plan" (first (str/split-lines (act/plan->memory-content {:steps []})))))))

(deftest store-plan-writes-memory-then-converts
  (doseq [envelope [host/json-response host/content-response]]
    (let [h     (host/recording-host
                 (host/scripted {["memory" "add"]                     (envelope {:id "m1" :type "plan"})
                                 ["project" "kanban plan-to-kanban"] (envelope converted)}))
          store (act/store-plan-fn (host/ports h))]
      (is (= {:memory-id "m1" :kanban-ids ["t1" "t2"] :kg-edges 3}
             (store plan "agent-1" "/p")))
      (is (= [["memory" "add"] ["project" "kanban plan-to-kanban"]] (host/commands h)))
      (let [[[_ add] [_ conv]] @(:calls h)]
        (is (= {:command "add" :type "plan" :tags ["saa-plan"] :directory "/p" :agent_id "agent-1"}
               (dissoc add :content)))
        (is (= plan (host/edn-block (:content add))))
        (is (= {:command "kanban plan-to-kanban" :plan_id "m1" :directory "/p"} conv))))))

(deftest store-plan-counts-edges-without-edge-count
  (let [h (host/recording-host
           (host/scripted {["memory" "add"]                     (host/json-response {:id "m1"})
                           ["project" "kanban plan-to-kanban"] (host/json-response {:success true :task-ids [] :kg-edges ["e1" "e2"]})}))]
    (is (= {:memory-id "m1" :kanban-ids [] :kg-edges 2}
           ((act/store-plan-fn (host/ports h)) plan nil nil)))
    (is (= [nil nil] (map (comp :directory second) @(:calls h))) "no directory is invented")))

(deftest store-plan-refuses-without-memory-id
  (doseq [add-resp [(host/error-response "Plan validation failed (phase: schema)")
                    (host/json-response {:queued true :task-id "x"})
                    (host/json-response {:id ""})
                    {:type "text" :text "garbage"}]]
    (let [h (host/recording-host
             (host/scripted {["memory" "add"]                     add-resp
                             ["project" "kanban plan-to-kanban"] (host/json-response converted)}))]
      (is (= {:error :saa.store/memory-add-failed}
             (thrown-data #((act/store-plan-fn (host/ports h)) plan "a" "/p"))))
      (is (= [["memory" "add"]] (host/commands h)) "no conversion without an entry"))))

(deftest store-plan-refuses-failed-conversion
  (doseq [conv-resp [(host/error-response "Plan conversion failed: cycle")
                     (host/json-response {:success false})
                     {:type "text" :text "garbage"}]]
    (let [h (host/recording-host
             (host/scripted {["memory" "add"]                     (host/json-response {:id "m1"})
                             ["project" "kanban plan-to-kanban"] conv-resp}))]
      (is (= {:error :saa.store/conversion-failed :memory-id "m1"}
             (thrown-data #((act/store-plan-fn (host/ports h)) plan "a" "/p")))))))

(deftest store-plan-maps-a-throwing-host-into-its-errors
  (testing "a throw from memory add is a memory-add failure and nothing converts"
    (let [h          (host/recording-host
                      (host/scripted {["memory" "add"]                     (host/unavailable)
                                      ["project" "kanban plan-to-kanban"] (host/json-response converted)}))
          [msg data] (thrown #((act/store-plan-fn (host/ports h)) plan "a" "/p"))]
      (is (= {:error :saa.store/memory-add-failed} data))
      (is (str/includes? (str msg) "Host tool unavailable."))
      (is (= [["memory" "add"]] (host/commands h)))))

  (testing "a throw from the conversion keeps the stored entry id"
    (doseq [ex [(host/unavailable) (ex-info "conversion handler blew up" {:boom true})]]
      (let [h          (host/recording-host
                        (host/scripted {["memory" "add"]                     (host/json-response {:id "m1"})
                                        ["project" "kanban plan-to-kanban"] ex}))
            [msg data] (thrown #((act/store-plan-fn (host/ports h)) plan "a" "/p"))]
        (is (= {:error :saa.store/conversion-failed :memory-id "m1"} data))
        (is (str/includes? (str msg) (ex-message ex)))))))

;; =============================================================================
;; :forge dispatch mode
;; =============================================================================

(defn- forge-host
  [survey strike]
  (host/recording-host
   (host/scripted {["project" "workflow forge survey"] survey
                   ["project" "workflow forge strike"] strike})))

(def ready  (host/json-response {:selection-status "ready" :count 2 :plan-id "m1"}))
(def queued (host/json-response {:queued true :message "Forge strike started in background."}))

(deftest forge-refuses-without-plan-memory-id
  (doseq [ctx [{} {:plan-memory-id nil :run-id "r1"} {:plan-memory-id ""} {:plan-memory-id "  "}]]
    (let [h (forge-host ready queued)]
      (is (= {:wave-id nil :result {:status :no-plan-memory-id :mode :forge}}
             ((act/forge-dispatch-fn (host/ports h)) plan "a" (assoc ctx :directory "/p"))))
      (is (empty? @(:calls h)) "an unscoped strike is never issued"))))

(deftest forge-survey-refusal-stops-before-strike
  (doseq [survey [(host/error-response "Forge plan survey failed; no tasks selected")
                  {:type "text" :text "garbage"}]]
    (let [h   (forge-host survey queued)
          out ((act/forge-dispatch-fn (host/ports h)) plan "a" {:plan-memory-id "m1" :directory "/p"})]
      (is (nil? (:wave-id out)))
      (is (= :survey-refused (get-in out [:result :status])))
      (is (= {:mode :forge :plan-id "m1"} (select-keys (:result out) [:mode :plan-id])))
      (is (= [["project" "workflow forge survey"]] (host/commands h))))))

(deftest forge-not-ready-stops-before-strike
  (doseq [s ["blocked" "no-ready" "complete"]]
    (let [h (forge-host (host/json-response {:selection-status s}) queued)]
      (is (= {:wave-id nil :result {:status :not-ready :mode :forge :plan-id "m1" :selection-status (keyword s)}}
             ((act/forge-dispatch-fn (host/ports h)) plan "a" {:plan-memory-id "m1" :directory "/p"})))
      (is (= [["project" "workflow forge survey"]] (host/commands h))))))

(deftest forge-ready-strikes-scoped-to-plan
  (testing "survey then strike, both scoped to plan_id and directory"
    (let [h   (forge-host ready queued)
          out ((act/forge-dispatch-fn (host/ports h)) plan "a" {:run-id "run-7" :plan-memory-id "m1" :directory "/p"})]
      (is (= [["project" {:command "workflow forge survey" :plan_id "m1" :directory "/p"}]
              ["project" {:command "workflow forge strike" :plan_id "m1" :directory "/p"}]]
             @(:calls h)))
      (is (= "run-7" (:wave-id out)))
      (is (= {:status :queued :mode :forge :plan-id "m1" :selection-status :ready}
             (dissoc (:result out) :response)))
      (is (true? (get-in out [:result :response :queued])))))

  (testing "without a run id the wave id is the plan memory id"
    (is (= "m1" (:wave-id ((act/forge-dispatch-fn (host/ports (forge-host ready queued)))
                           plan "a" {:plan-memory-id "m1" :directory "/p"}))))))

(deftest forge-unacknowledged-strike-is-not-queued
  (doseq [strike [(host/json-response {:success false :quenched? true :message "Forge is quenched."})
                  (host/error-response "FORGE DENIED: Child lings cannot execute forge strikes.")
                  (host/json-response {:queued "true"})]]
    (let [out ((act/forge-dispatch-fn (host/ports (forge-host ready strike)))
               plan "a" {:run-id "run-7" :plan-memory-id "m1" :directory "/p"})]
      (is (nil? (:wave-id out)))
      (is (= :not-queued (get-in out [:result :status]))))))

(deftest forge-maps-a-throwing-host-into-its-statuses
  (testing "a throw from the survey is a refused survey and no strike is issued"
    (let [h   (forge-host (host/unavailable) queued)
          out ((act/forge-dispatch-fn (host/ports h)) plan "a" {:run-id "r1" :plan-memory-id "m1" :directory "/p"})]
      (is (= {:wave-id nil
              :result  {:status :survey-refused :mode :forge :plan-id "m1" :error "Host tool unavailable."}}
             out))
      (is (= [["project" "workflow forge survey"]] (host/commands h)))))

  (testing "a throw from the strike is an unqueued strike with no wave id"
    (let [out ((act/forge-dispatch-fn (host/ports (forge-host ready (ex-info "strike handler blew up" {}))))
               plan "a" {:run-id "r1" :plan-memory-id "m1" :directory "/p"})]
      (is (nil? (:wave-id out)))
      (is (= {:status :not-queued :mode :forge :plan-id "m1" :selection-status :ready
              :response "strike handler blew up"}
             (:result out))))))

(def gen-plan-id
  (gen/one-of [(gen/return nil) (gen/return "") (gen/return " ") gen/string-alphanumeric
               (gen/fmap #(str "20260913-" %) gen/string-alphanumeric)]))

(def gen-survey
  (gen/one-of [(gen/elements ["ready" "blocked" "no-ready" "complete"])
               (gen/elements [:error :throw])]))

(def gen-strike
  (gen/elements [:queued :quenched :denied :throw]))

(defspec forge-strikes-only-its-own-plan-when-ready 200
  (prop/for-all [pid    gen-plan-id
                 run-id (gen/one-of [(gen/return nil) gen/string-alphanumeric])
                 dir    (gen/one-of [(gen/return nil) (gen/return "/p")])
                 survey gen-survey
                 strike gen-strike]
    (let [h        (forge-host (case survey
                                 :error (host/error-response "survey failed")
                                 :throw (host/unavailable)
                                 (host/json-response {:selection-status survey}))
                               (case strike
                                 :queued   queued
                                 :quenched (host/json-response {:success false :quenched? true})
                                 :denied   (host/error-response "FORGE DENIED")
                                 :throw    (ex-info "strike handler blew up" {})))
          out      ((act/forge-dispatch-fn (host/ports h)) plan "a"
                    {:plan-memory-id pid :run-id run-id :directory dir})
          calls    @(:calls h)
          scoped?  (and (string? pid) (not (str/blank? pid)))
          strikes  (count (filter #(= "workflow forge strike" (:command (second %))) calls))
          queued?  (and scoped? (= "ready" survey) (= :queued strike))]
      (and (every? #(= pid (:plan_id (second %))) calls)
           (every? #(= "project" (first %)) calls)
           (= (if scoped? (if (= "ready" survey) 2 1) 0) (count calls))
           (= (if (and scoped? (= "ready" survey)) 1 0) strikes)
           (= queued? (= :queued (get-in out [:result :status])))
           (= (when queued? (or run-id pid)) (:wave-id out))))))
