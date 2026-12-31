(ns hive-workflows.saa-act
  "SAA Act-phase compositions built over an injected host tool port.

     store-plan-fn     -> the :saa/plan-store fn: the plan becomes a type=plan
                          memory entry, then plan-to-kanban converts it.
     forge-dispatch-fn -> the :forge :saa/dispatch-mode fn: a plan_id-scoped
                          forge survey, then a forge strike when it is ready.

   Both take a ports map:
     {:invoke    (fn [tool-name arguments]) => MCP tool response; may throw
      :read-json (fn [text]) => parsed value with keyword keys; may throw}
   Every host call goes through `call-host`, addressed by `host-routes`."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [ok? rescue try-effect*]]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; =============================================================================
;; Host response reading
;; =============================================================================

(defn response-text
  "The text payload of an MCP tool response shaped {:text _},
   {:content [{:text _} ...]} or [{:text _} ...]. nil when it carries none."
  [resp]
  (cond
    (and (map? resp) (string? (:text resp)))       (:text resp)
    (and (map? resp) (sequential? (:content resp))) (some :text (:content resp))
    (sequential? resp)                              (some :text resp)
    :else                                           nil))

(defn read-response
  "Normalize a host tool response to {:error? bool :body map-or-nil :text string-or-nil}.
   :error? is true for an :isError response and for one with no text payload.
   :body is the text parsed by `read-json` when that yields a map, else nil."
  [read-json resp]
  (let [text (response-text resp)
        body (when text
               (rescue nil
                 (let [v (read-json text)]
                   (when (map? v) v))))]
    {:error? (boolean (or (nil? text) (and (map? resp) (:isError resp))))
     :body   body
     :text   text}))

(def host-routes
  "Host address of each Act step: step -> [tool-name command]."
  {:memory/add            ["memory" "add"]
   :kanban/plan-to-kanban ["project" "kanban plan-to-kanban"]
   :forge/survey          ["project" "workflow forge survey"]
   :forge/strike          ["project" "workflow forge strike"]})

(defn call-host
  "Invoke the host address of `step` (see host-routes) with `args` plus its
   :command, and read the answer as read-response does. A throw from invoke
   reads as {:error? true :body nil :text exception-message}."
  [{:keys [invoke read-json]} step args]
  (let [[tool command] (get host-routes step)
        answer         (try-effect* :saa.host/invoke-threw
                         (invoke tool (assoc args :command command)))]
    (if (ok? answer)
      (read-response read-json (:ok answer))
      {:error? true :body nil :text (:message answer)})))

(defn- clip
  "At most 300 characters of `s`, for error messages."
  [s]
  (let [s (str s)]
    (if (> (count s) 300) (subs s 0 300) s)))

(defn- present-id?
  [x]
  (and (string? x) (not (str/blank? x))))

;; =============================================================================
;; Plan store
;; =============================================================================

(defn plan->memory-content
  "type=plan memory content for `plan`: a markdown title line over one fenced
   EDN block holding the plan map."
  [plan]
  (let [title (or (some-> (:title plan) str (str/replace #"\s+" " ") str/trim not-empty)
                  "SAA plan")
        edn   (binding [*print-length*         nil
                        *print-level*          nil
                        *print-meta*           false
                        *print-namespace-maps* false]
                (pr-str plan))]
    (str "# " title "\n\n```edn\n" edn "\n```\n")))

(defn store-plan-fn
  "The :saa/plan-store fn over `ports`:
   (fn [plan agent-id directory]) => {:memory-id :kanban-ids :kg-edges}.

   Calls the :memory/add route (type plan, tag saa-plan), then the
   :kanban/plan-to-kanban route with the new entry id as plan_id. :kg-edges is
   the created edge count. Throws ex-info with :error
   :saa.store/memory-add-failed when no entry id comes back, including when the
   add call throws (no conversion is attempted), and
   :saa.store/conversion-failed carrying :memory-id when the conversion is
   refused or its call throws."
  [ports]
  (fn [plan agent-id directory]
    (let [added     (call-host ports :memory/add
                               (cond-> {:type    "plan"
                                        :content (plan->memory-content plan)
                                        :tags    ["saa-plan"]}
                                 directory (assoc :directory directory)
                                 agent-id  (assoc :agent_id agent-id)))
          memory-id (get-in added [:body :id])]
      (when (or (:error? added) (not (present-id? memory-id)))
        (throw (ex-info (str "SAA plan memory write failed: " (clip (:text added)))
                        {:error :saa.store/memory-add-failed})))
      (let [converted (call-host ports :kanban/plan-to-kanban
                                 (cond-> {:plan_id memory-id}
                                   directory (assoc :directory directory)))
            body      (:body converted)]
        (when (or (:error? converted) (nil? body) (false? (:success body)))
          (throw (ex-info (str "SAA plan conversion failed: " (clip (:text converted)))
                          {:error :saa.store/conversion-failed :memory-id memory-id})))
        {:memory-id  memory-id
         :kanban-ids (vec (:task-ids body))
         :kg-edges   (or (:edge-count body) (count (:kg-edges body)))}))))

;; =============================================================================
;; :forge dispatch mode
;; =============================================================================

(defn- plan-args
  [plan-id directory]
  (cond-> {:plan_id plan-id}
    directory (assoc :directory directory)))

(defn- label
  "`x` as a string when it is a string or a named value, else nil."
  [x]
  (cond
    (string? x)             x
    (instance? clojure.lang.Named x) (name x)
    :else                   nil))

(defn forge-dispatch-fn
  "The :forge :saa/dispatch-mode fn over `ports`:
   (fn [plan agent-id ctx]) => {:wave-id :result}, ctx {:run-id :plan-memory-id :directory}.

   Without a non-blank (:plan-memory-id ctx) nothing is invoked. Otherwise the
   :forge/survey route runs scoped to that plan_id, and the :forge/strike route
   with the same plan_id and directory runs only when the survey's
   selection-status is \"ready\".

   :result carries :mode :forge and :status
     :no-plan-memory-id  no plan id in ctx
     :survey-refused     survey errored, threw or answered no JSON map (:error text)
     :not-ready          survey status other than ready (:selection-status)
     :queued             strike acknowledged with queued true
     :not-queued         strike errored, threw or did not queue
   :wave-id is (or run-id plan-memory-id) when :queued, else nil."
  [ports]
  (fn [_plan _agent-id {:keys [run-id plan-memory-id directory]}]
    (if-not (present-id? plan-memory-id)
      {:wave-id nil :result {:status :no-plan-memory-id :mode :forge}}
      (let [survey (call-host ports :forge/survey (plan-args plan-memory-id directory))
            status (label (get-in survey [:body :selection-status]))
            base   {:mode :forge :plan-id plan-memory-id}]
        (cond
          (or (:error? survey) (nil? (:body survey)))
          {:wave-id nil
           :result  (assoc base :status :survey-refused :error (clip (:text survey)))}

          (not= "ready" status)
          {:wave-id nil
           :result  (assoc base :status :not-ready :selection-status (some-> status keyword))}

          :else
          (let [strike (call-host ports :forge/strike (plan-args plan-memory-id directory))
                acked? (and (not (:error? strike)) (true? (get-in strike [:body :queued])))]
            {:wave-id (when acked? (or run-id plan-memory-id))
             :result  (assoc base
                             :status (if acked? :queued :not-queued)
                             :selection-status :ready
                             :response (or (:body strike) (clip (:text strike))))}))))))
