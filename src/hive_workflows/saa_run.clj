(ns hive-workflows.saa-run
  "The thinker-path caller of the host's :saa/run-workflow effect: a big model
   plans through SAA, the plan is stored, and the Act phase strikes through the
   :forge dispatch mode with cheap executors.

   Nothing in the kernel emits :saa/run-workflow; this namespace is the
   deliberate, addon-side caller, reachable as `workflow saa`. It builds the
   effect data from request params (`request->fx-data`, pure) and hands it to an
   injected emit port (`emit-fx!` by default: hive.events.fx, the registry the
   host registers :saa/run-workflow into). No hive-mcp namespace is required.

   The effect runs the workflow in a future, so a successful emit means the run
   was STARTED, never that it finished: the outcome arrives later as the host's
   :saa/completed / :saa/failed events, and the forge strike outcome is the
   forge status :last-fsm-result."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive.events.fx :as fx]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def fx-id
  "The host effect this namespace is the caller of."
  :saa/run-workflow)

(def default-execution-mode
  "The :saa/dispatch-mode the Act phase dispatches through when the request names none."
  :forge)

(defn- present
  "`v` as a trimmed string, or nil when it is nil or blank."
  [v]
  (let [s (some-> v str str/trim)]
    (when-not (str/blank? s) s)))

(defn- flag
  "A boolean from `v` (true / \"true\" / false / \"false\"); `default` when absent or unrecognised."
  [v default]
  (cond
    (boolean? v)            v
    (= "true" (present v))  true
    (= "false" (present v)) false
    :else                   default))

(defn request->fx-data
  "Pure: an ok Result of the :saa/run-workflow effect data for request `params`
   (snake_case keys, as the MCP command receives them), or an
   :saa.run/missing-params error Result naming what is absent.

   Required: task, agent_id, directory. Optional: execution_mode (default
   :forge), store_plan (default true: the thinker path exists to persist its
   plan), run_id."
  [params]
  (let [task (present (:task params))
        aid  (present (:agent_id params))
        dir  (present (:directory params))
        missing (cond-> []
                  (nil? task) (conj "task")
                  (nil? aid)  (conj "agent_id")
                  (nil? dir)  (conj "directory"))]
    (if (seq missing)
      (r/err :saa.run/missing-params {:missing missing})
      (r/ok (cond-> {:task           task
                     :agent-id       aid
                     :directory      dir
                     :store-plan?    (flag (:store_plan params) true)
                     :execution-mode (if-let [m (present (:execution_mode params))]
                                       (keyword m)
                                       default-execution-mode)}
              (present (:run_id params)) (assoc :run-id (present (:run_id params))))))))

(defn emit-fx!
  "Default emit port: run effect `id` with `data` through hive.events.fx.
   Answers an ok Result {:emitted id}, or :saa.run/fx-handler-missing when the
   host registered no handler for it. A missing handler must be loud:
   hive.events.fx only logs an unknown effect, so emitting blind would report a
   run that never started."
  [id data]
  (if (fx/get-fx id)
    (do (fx/do-fx {id data})
        (r/ok {:emitted id}))
    (r/err :saa.run/fx-handler-missing {:fx id})))

(defn start!
  "Emit :saa/run-workflow for `params` through `emit!` (fn [fx-id data] => Result).
   Answers an ok Result {:started? true :fx-id _ :request _} once the effect was
   emitted, or the first error Result. :started? means emitted, not finished."
  [emit! params]
  (let [req (request->fx-data params)]
    (if (r/err? req)
      req
      (let [data (:ok req)
            out  (emit! fx-id data)]
        (if (r/err? out)
          out
          (r/ok {:started? true :fx-id fx-id :request data}))))))

(defn- text
  "An MCP text response carrying `v` as EDN; :isError when `error?`."
  [v error?]
  (cond-> {:type "text" :text (binding [*print-length* nil] (pr-str v))}
    error? (assoc :isError true)))

(defn run-handler
  "The `run` handler of the `saa` command group over `emit!`: params in,
   MCP text response out. An error Result answers :isError with the Result."
  [emit!]
  (fn [params]
    (let [res (start! emit! params)]
      (if (r/ok? res)
        (text (assoc (:ok res)
                     :hint "started, not finished: watch :saa/completed / :saa/failed and the forge status :last-fsm-result")
              false)
        (text res true)))))

(def saa-params
  "Request params of `workflow saa run`, in the host extension-registry schema shape."
  {"task"           {:type "string" :description "[saa run] The task the big model plans through SAA."}
   "agent_id"       {:type "string" :description "[saa run] Agent id the run reports under."}
   "directory"      {:type "string" :description "[saa run] Project directory the run is scoped to."}
   "execution_mode" {:type "string" :description "[saa run] The :saa/dispatch-mode the Act phase uses (default forge)."}
   "store_plan"     {:type "boolean" :description "[saa run] Persist the plan through the :saa/plan-store port (default true)."}
   "run_id"         {:type "string" :description "[saa run] Optional workflow run id."}})

(defn contribution
  "The `saa` command group contributed to the workflow tool, emitting through
   `emit!` (default emit-fx!)."
  ([] (contribution emit-fx!))
  ([emit!]
   {"saa"
    {:handler     {:run (run-handler emit!)}
     :params      saa-params
     :description (str "Thinker path: a big model plans through SAA, the plan is stored, and the "
                       "Act phase strikes through the :forge dispatch mode with cheap executors. "
                       "run emits :saa/run-workflow and answers at once; the run finishes later.")}}))
