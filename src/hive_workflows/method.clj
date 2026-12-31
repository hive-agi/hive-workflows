(ns hive-workflows.method
  "Concrete :method dispatch strategies as IDispatchStrategy records (HWF2-M4).
   One record per registered method; each turns a normalized plan into running
   work by reaching a hive-mcp runner through requiring-resolve — so this ns
   carries no hive-mcp compile dependency. Selected by the plan's :method in the
   host strategy-registry. Returns a hive-dsl Result; runner-absent is loud."
  (:require [hive-dsl.result :as result :refer [rescue]]
            [hive-spi.workflow.strategy :as spi]
            [hive-contracts.workflow.ports :as ports]
            [clojure.edn :as edn]
            [hive.events :as ev]
            [clojure.string :as str]
            [hive-workflows.strategy-registry :as registry]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- resolve-fn [sym] (rescue nil (requiring-resolve sym)))

(defrecord SaaStrategy []
  spi/IDispatchStrategy
  (dispatch [_ plan opts]
    (if-let [run! (resolve-fn 'hive-mcp.workflows.saa-workflow/run-full-saa)]
      (let [provider (:saa/default-resources opts)]
        (if-not (ifn? provider)
          (result/err :wf/saa-resources-provider-absent {:method :saa :plan-id (:id plan)})
          (rescue (result/err :wf/dispatch-failed {:method :saa :plan-id (:id plan)})
                  (let [defaults (provider)
                        resources (when (map? defaults)
                                    (merge defaults (:resources opts)))]
                    (if-not (and (map? resources)
                                 (ifn? (:dispatch-fn resources))
                                 (or (not (:store-plan? opts))
                                     (ifn? (:store-plan-fn resources))))
                      (result/err :wf/saa-resources-invalid {:method :saa :plan-id (:id plan)})
                      (result/ok (run! resources
                                       (merge {:task (:title plan) :plan plan}
                                              (dissoc opts :resources :saa/default-resources)))))))))
      (result/err :wf/runner-absent {:method :saa})))

  ports/IIntrospectable
  (describe [_]
    {:id :method/saa :title "SaaStrategy"
     :doc "Sub-agent-army method: runs a full SAA over the plan's resources."
     :tags #{:method :saa :hwf2}}))

(defn dag-scope
  "The kanban scope a :dag-wave dispatch may touch, as data:
     {:task-ids #{..}}  bounded to exactly those cards
     {:board-wide true} every todo on the board, explicitly asked for
     nil              neither — the dispatch must be refused.
   :task-ids come from opts (a run's :dispatch-opts, e.g. goal-run's
   materialized cards) or the step itself; an explicit :board-wide? on either
   is the only way to reach the unbounded mode. An empty :task-ids is NOT a
   bound — it is treated as absent."
  [plan opts]
  (let [ids (or (not-empty (:task-ids opts)) (not-empty (:task-ids plan)))]
    (cond
      ids                                         {:task-ids (set ids)}
      (or (:board-wide? opts) (:board-wide? plan)) {:board-wide true}
      :else                                       nil)))

(defn- scheduler-bounds?
  "True when the host scheduler declares it honours :task-ids. An older
   scheduler ignores the key silently and drains the whole board, so a bounded
   run is refused against it rather than trusted."
  []
  (boolean (some-> (resolve-fn 'hive-mcp.scheduler.dag-waves/capabilities)
                   deref
                   (contains? :task-ids))))

(defrecord DagWaveStrategy []
  spi/IDispatchStrategy
  (dispatch [_ plan opts]
    (if-let [start! (resolve-fn 'hive-mcp.scheduler.dag-waves/start-dag!)]
      (let [state-of #(some-> (resolve-fn 'hive-mcp.scheduler.dag-waves/dag-state)
                              deref deref)
            state    (state-of)
            ;; compiled goal steps carry no :id (it moves to :step/id); every
            ;; step of one run shares the run-id, which is what makes the
            ;; 2nd..Nth step of the same run read as the SAME plan.
            plan-id  (or (:id plan) (:run-id opts))
            scope    (dag-scope plan opts)]
        (cond
          ;; Unbounded by accident: the scheduler would pick up whatever todo
          ;; cards the board holds and spawn lings on them. Refuse before
          ;; anything starts.
          (nil? scope)
          (result/err :wf/dag-unbounded
                      {:method  :dag-wave
                       :plan-id plan-id
                       :hint    (str "Pass :task-ids (the plan's own cards, e.g. goal-run "
                                     ":materialize? true) or :board-wide? true to drain the "
                                     "whole todo board deliberately.")})

          (and (:task-ids scope) (not (scheduler-bounds?)))
          (result/err :wf/scheduler-cannot-bound
                      {:method  :dag-wave
                       :plan-id plan-id
                       :hint    "Host dag-waves scheduler does not honour :task-ids; upgrade hive-mcp."})

          ;; SAME plan already scheduled. A wave with N steps lowers to N
          ;; dag-wave calls; start-dag! throws on the 2nd..Nth. Reporting that
          ;; as a dispatch failure is how an operator ends up walking away from
          ;; a scheduler that is still running — the first call already spawned
          ;; lings and nothing stops them. The 2nd..Nth call is a no-op, and
          ;; saying so truthfully is the whole fix.
          (and (:active state) (= plan-id (:plan-id state)))
          (result/ok {:started        false
                      :already-active true
                      :plan-id        plan-id})

          ;; A DIFFERENT plan owns the scheduler. Refuse loudly and name the
          ;; owner. Deliberately does NOT stop it: stopping would kill a run
          ;; this caller does not own, which is worse than refusing.
          (:active state)
          (result/err :wf/dag-already-active
                      {:method         :dag-wave
                       :requested-plan plan-id
                       :active-plan    (:plan-id state)
                       :hint           "Call stop-dag! on the active plan first."})

          :else
          (let [outcome (rescue ::threw
                          (start! plan-id
                                  (cond-> (dissoc opts :resources :task-ids :board-wide?)
                                    (:task-ids scope) (assoc :task-ids (:task-ids scope)))))]
            (if (= ::threw outcome)
              ;; start-dag! threw. It may have activated the scheduler and
              ;; dispatched lings BEFORE throwing, so a bare error here would
              ;; again report failure over live work. Stop what we started —
              ;; and only what we started, checked by plan-id.
              (let [now (state-of)
                    ours? (and (:active now) (= plan-id (:plan-id now)))
                    stopped? (when ours?
                               (some-> (resolve-fn 'hive-mcp.scheduler.dag-waves/stop-dag!)
                                       (as-> f (rescue nil (do (f) true)))))]
                (result/err :wf/dispatch-failed
                            {:method   :dag-wave
                             :plan-id  plan-id
                             :stopped? (boolean stopped?)}))
              (result/ok outcome)))))
      (result/err :wf/runner-absent {:method :dag-wave})))

  ports/IIntrospectable
  (describe [_]
    {:id :method/dag-wave :title "DagWaveStrategy"
     :doc "DAG-wave method: schedules the plan as dependency-ordered waves."
     :tags #{:method :dag-wave :hwf2}}))

(defrecord ForgeBeltStrategy []
  spi/IDispatchStrategy
  (dispatch [_ plan opts]
    (if-let [run! (resolve-fn 'hive-mcp.workflows.forge-belt/run-single-strike)]
      (rescue (result/err :wf/dispatch-failed {:method :forge-belt :plan-id (:id plan)})
              ;; run-single-strike is arity-1 (resources only); carry :run-id
              ;; inside the resources map (map-safe — untouched when absent/non-map).
              (result/ok (run! (cond-> (:resources opts)
                                 (and (:run-id opts) (map? (:resources opts)))
                                 (assoc :run-id (:run-id opts))))))
      (result/err :wf/runner-absent {:method :forge-belt})))

  ports/IIntrospectable
  (describe [_]
    {:id :method/forge-belt :title "ForgeBeltStrategy"
     :doc "Forge-belt method: runs a single forge strike over the plan resources."
     :tags #{:method :forge-belt :hwf2}}))

;; =============================================================================
;; :ling-wave — the agentic wave (hive-agent.swarm) as a workflow method.
;;
;; The dag-wave/saa/forge-belt methods run hive-mcp's own runners over vterm
;; lings. The swarm unit of work going forward is the agentic ling wave
;; hive-agent contributes; this strategy is how a workflow step reaches
;; it. It rides the addon's MCP handlers (the process-singleton wave holder)
;; through requiring-resolve, so hive-agent is a runtime presence, never a
;; compile dependency, and absence is loud (:wf/runner-absent).
;; =============================================================================

(def ^:private default-wave-timeout-ms
  "How long a step waits for its wave to finish before folding what it has.
   The tool's own default (30 s) suits a REPL probe; a workflow step is
   blocking real lings on real tasks."
  600000)

(defn- mcp-text->edn
  "The ling-wave MCP handlers answer {:type \"text\" :text <pr-str edn>
   [:isError true]}. Read the EDN back into a Result: ok payload, or the
   tool's own error key with its details under :details (plus :method) when
   it refused. Details stay NESTED: hive-dsl's err merges its data flat, and a
   detail map carrying its own :error (the tool's deeper cause) would
   otherwise overwrite the category."
  [resp]
  (let [body (rescue nil (edn/read-string (str (:text resp))))]
    (cond
      (nil? body)     (result/err :wf/dispatch-failed {:method :ling-wave :raw resp})
      (:isError resp) (result/err (or (:error body) :wf/dispatch-failed)
                                  {:method :ling-wave :details (or (:details body) {})})
      :else           (result/ok body))))

(defn- emit-wave-event!
  "Best-effort progress signal: the same :workflow/wave-* variants the progress
   addon taps for dag-wave runs, so a ling wave shows up in the same roster."
  [variant payload]
  (rescue nil (ev/dispatch [variant payload])))

(defn- wave-params
  "Project a plan step onto the ling-wave dispatch params. The step's
   :task/:tasks/:providers/:strategy ARE the wave spec; the workflow run-id
   becomes the wave-id so the NATS latch and the progress roster share it.
   The step's :spawner (the coordinator that launched the workflow) becomes
   the wave's spawner, so its members' shouts route back to that caller."
  [plan run-id]
  (cond-> {:task      (or (:task plan) (:title plan))
           :providers (:providers plan)}
    (:tasks plan)                 (assoc :tasks (:tasks plan))
    (:strategy plan)              (assoc :strategy (:strategy plan))
    (:allow-shared-profile? plan) (assoc :allow_shared_profile true)
    (:timeout-ms plan)            (assoc :member_timeout_ms (:timeout-ms plan))
    (not (str/blank? (:spawner plan))) (assoc :_caller_id (:spawner plan))
    run-id                        (assoc :wave_id run-id)))

(defrecord LingWaveStrategy []
  spi/IDispatchStrategy
  (dispatch [_ plan opts]
    (let [dispatch! (resolve-fn 'hive-agent.swarm.mcp-tool/handle-dispatch)
          collect!  (resolve-fn 'hive-agent.swarm.mcp-tool/handle-collect)]
      (if-not (and dispatch! collect!)
        (result/err :wf/runner-absent {:method :ling-wave})
        (let [run-id (:run-id opts)
              d      (mcp-text->edn
                      (rescue {:isError true :text (pr-str {:error :wf/dispatch-threw})}
                              (dispatch! (wave-params plan run-id))))]
          (if (result/err? d)
            d
            (let [{:keys [wave-id size roster]} (:ok d)
                  timeout (or (:timeout-ms plan) (:wave-timeout-ms opts)
                              default-wave-timeout-ms)
                  ;; A step may ask for a sliding collect deadline: it re-arms
                  ;; while members still make progress, so a member granted
                  ;; more turns is not folded as :pending by a fixed clock.
                  collect-params (cond-> {:wave_id wave-id :timeout_ms timeout}
                                   (:deadline-policy plan)
                                   (assoc :deadline_policy (name (:deadline-policy plan)))
                                   (:max-wall-ms plan)
                                   (assoc :max_wall_ms (:max-wall-ms plan)))]
              (emit-wave-event! :workflow/wave-dispatched
                                {:run-id run-id :wave-id wave-id
                                 :dispatched size :roster roster})
              (let [c (mcp-text->edn
                       (rescue {:isError true :text (pr-str {:error :wf/collect-threw})}
                               (collect! collect-params)))]
                (if (result/err? c)
                  c
                  (let [outcomes  (vec (:outcomes (:ok c)))
                        by-status (frequencies (map :status outcomes))
                        completed (get by-status :completed 0)
                        failed    (get by-status :failed 0)
                        pending   (get by-status :pending 0)
                        counts    {:dispatched size :completed completed
                                   :failed failed :pending pending}]
                    (emit-wave-event! :workflow/wave-completed
                                      (merge {:run-id run-id :wave-id wave-id :roster roster}
                                             counts))
                    ;; A step reports ok only when EVERY member completed. A
                    ;; failed or still-pending member is the step's failure,
                    ;; carried with the per-member outcomes so the caller can
                    ;; see which, never an ok that happens to contain errors.
                    (if (= completed size)
                      (result/ok (merge {:wave-id wave-id :outcomes outcomes} counts))
                      (result/err :wf/wave-incomplete
                                  (merge {:method :ling-wave :wave-id wave-id
                                          :outcomes outcomes}
                                         counts))))))))))))

  ports/IIntrospectable
  (describe [_]
    {:id :method/ling-wave :title "LingWaveStrategy"
     :doc (str "Ling-wave method: fans the step's :task across its :providers as "
               "one agentic wave (hive-agent.swarm), collects every member, and "
               "reports ok only when all completed.")
     :tags #{:method :ling-wave :agentic :hwf2}}))

(def strategies
  "method-key -> IDispatchStrategy record. The closed set core ships. Keys equal
   (keyword (name verb)) of the :method/* call verbs the IR emits."
  {:saa        (->SaaStrategy)
   :dag-wave   (->DagWaveStrategy)
   :forge-belt (->ForgeBeltStrategy)
   :ling-wave  (->LingWaveStrategy)})

(defn live-entry
  "The strategy registry's entry for method `k` — {:strategy :owner
   :registered-at} — or nil when unregistered or off-host.

   Deliberately the non-defaulting `lookup`: a defaulting resolver would
   answer the Noop for an unknown method, which turns \"nobody registered this\"
   into \"here is a strategy\"."
  [k]
  (registry/lookup k))

(defn live-methods
  "Method keys the strategy registry can dispatch right now, or #{} off-host.

   `strategies` is the CLOSED set core ships; this is the OPEN one an addon adds
   to at run time. Anything deciding what is authorable, describable or
   dispatchable reads BOTH, through the one port in
   hive-workflows.strategy-registry."
  []
  (registry/all-methods))

(defn strategy-for
  "The IDispatchStrategy for `k`: the live registry's if it has one, else core's,
   else nil. Registry wins so a hot-registered strategy shadows a core key."
  [k]
  (or (:strategy (live-entry k)) (get strategies k)))
