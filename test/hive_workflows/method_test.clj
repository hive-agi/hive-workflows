(ns hive-workflows.method-test
  "HWF2-M4 isolated contract tests for the :method seam. Runs with no hive-mcp on
   the classpath (deps = hive-spi + hive-events + hive-dsl), so it proves two
   things at once: the strategy records + addon hooks compile without a hive-mcp
   dependency (M9), and dispatch fails loud when the concrete runner is absent."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-dsl.result :as result]
            [hive-spi.workflow.strategy :as spi]
            [hive-workflows.method :as method]
            [hive-workflows.strategy-addon :as addon]
            [hive-contracts.workflow.ports :as ports]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(deftest strategies-are-idispatch-records
  (testing "every shipped strategy is an IDispatchStrategy record"
    (is (= #{:saa :dag-wave :forge-belt :ling-wave} (set (keys method/strategies))))
    (is (every? #(satisfies? spi/IDispatchStrategy %) (vals method/strategies)))))

(deftest dispatch-is-loud-when-runner-absent
  (testing "with no hive-mcp runner resolvable, dispatch returns :wf/runner-absent"
    (doseq [[m s] method/strategies]
      (let [r (spi/dispatch s {:id "p" :title "t"} {:resources {}})]
        (is (result/err? r) (str m " should err without a runner"))
        (is (= :wf/runner-absent (:error r)) (str m " error key"))
        (is (= m (:method r)) (str m " error carries its method"))))))

(defn exercise-saa-resources
  "Exercise SaaStrategy against a stub host runner and an injected resources port."
  [scenario]
  (let [ns-sym 'hive-mcp.workflows.saa-workflow
        n (create-ns ns-sym)
        calls (atom [])
        host-dispatch (fn [& _] :host-dispatch)
        host-store (fn [& _] :host-store)
        override-dispatch (fn [& _] :override-dispatch)
        opts (cond-> {:saa/default-resources
                      (fn [] (cond-> {:dispatch-fn host-dispatch :host-marker :present}
                               (not (#{:optional-store :required-store-missing} scenario))
                               (assoc :store-plan-fn host-store)))}
               (= scenario :override) (assoc :resources {:dispatch-fn override-dispatch})
               (= scenario :nil-dispatch) (assoc :resources {:dispatch-fn nil})
               (= scenario :invalid-dispatch) (assoc :resources {:dispatch-fn 42})
               (= scenario :required-store-missing) (assoc :store-plan? true)
               (= scenario :missing) (dissoc :saa/default-resources))]
    (intern n 'run-full-saa (fn [resources args]
                              (swap! calls conj [resources args])
                              :ran))
    (try
      (let [answer (spi/dispatch (method/->SaaStrategy)
                                 {:id "saa-plan" :title "SAA task"} opts)
            [resources args] (first @calls)]
        {:error (:error answer)
         :run-count (count @calls)
         :dispatch (when (ifn? (:dispatch-fn resources))
                     ((:dispatch-fn resources)))
         :store (when (ifn? (:store-plan-fn resources))
                  ((:store-plan-fn resources)))
         :host-marker (:host-marker resources)
         :task (:task args)
         :port-leaked? (contains? args :saa/default-resources)})
      (finally (remove-ns ns-sym)))))

(deftrifecta saa-strategy-host-resources
  hive-workflows.method-test/exercise-saa-resources
  {:golden-path "test/hive_workflows/golden/saa_strategy_resources.edn"
   :cases {:default :default :override :override :missing :missing
           :optional-store :optional-store
           :required-store-missing :required-store-missing
           :nil-dispatch :nil-dispatch
           :invalid-dispatch :invalid-dispatch}
   :gen (gen/elements [:default :override :missing :optional-store
                       :required-store-missing :nil-dispatch :invalid-dispatch])
   :pred (fn [answer]
           (contains? #{{:error nil :run-count 1 :dispatch :host-dispatch
                         :store :host-store :host-marker :present
                         :task "SAA task" :port-leaked? false}
                        {:error nil :run-count 1 :dispatch :override-dispatch
                         :store :host-store :host-marker :present
                         :task "SAA task" :port-leaked? false}
                        {:error nil :run-count 1 :dispatch :host-dispatch
                         :store nil :host-marker :present
                         :task "SAA task" :port-leaked? false}
                        {:error :wf/saa-resources-invalid :run-count 0
                         :dispatch nil :store nil :host-marker nil
                         :task nil :port-leaked? false}
                        {:error :wf/saa-resources-provider-absent :run-count 0
                         :dispatch nil :store nil :host-marker nil
                         :task nil :port-leaked? false}}
                      answer))
   :num-tests 12
   :mutations [["ignores-host-resources" (fn [scenario]
                                           (exercise-saa-resources
                                             (if (= scenario :default) :missing scenario)))]
               ["ignores-override" (fn [scenario]
                                     (exercise-saa-resources
                                       (if (= scenario :override) :default scenario)))]]})

(deftest hooks-carry-valid-contribution-data
  (testing "addon hooks expose WorkflowStrategyEntry values + plan field specs"
    (let [h (addon/hooks)]
      (is (= 4 (count (:wf/strategy h))))
      (is (every? spi/workflow-strategy-entry? (:wf/strategy h)))
      (is (= #{:saa :dag-wave :forge-belt :ling-wave} (set (mapv :method (:wf/strategy h)))))
      (is (every? #(= :hive.workflows.strategy (:owner %)) (:wf/strategy h)))
      (is (= #{:method :default-method}
             (into #{} (comp (filter (fn [[k _]] (= "plan" (namespace k))))
                             (map (fn [[_ spec]] (:key spec))))
                   h))))))

(deftest hook-keys-route-through-namespace
  (testing "every hook key is a namespaced keyword — (namespace k) on a String
            throws ClassCastException inside the host's init-addon! router"
    (let [h (addon/hooks)]
      (is (seq h))
      (is (every? keyword? (keys h)))
      (is (every? #(contains? #{"wf" "plan"} (namespace %)) (keys h)))))
  (testing "each :plan/* value is ONE field-spec map — register-by-key! takes a
            single spec, never a vector"
    (doseq [[k v] (addon/hooks) :when (= "plan" (namespace k))]
      (is (map? v) (str k " must carry a single field-spec"))
      (is (keyword? (:key v)))
      (is (contains? #{:step :plan} (:scope v))))))

;; =============================================================================
;; Re-entry safety
;;
;; A goal plan with N steps in one wave lowers to N :method/dag-wave calls.
;; start-dag! throws on the 2nd..Nth ("DAG already active"), which used to be
;; rescued into :wf/dispatch-failed — so goal-run reported failure while the
;; scheduler started by the FIRST call was still live, auto-advancing waves,
;; with nothing calling stop-dag!. A reported failure that leaves work running
;; is the worst possible answer, so the 2nd..Nth call now reports the truth.
;;
;; The runner is a stub interned into the namespace the strategy resolves
;; through — the seam, not the concretion.
;; =============================================================================

(def ^:private bounded
  "Dispatch opts naming the plan's own cards — the bound every dag-wave run
   must carry."
  {:task-ids #{"card-1" "card-2"}})

(defn- with-stub-runner
  "Intern a fake hive-mcp dag-waves runner, run f with it, then remove it.
   `state` is the scheduler state the strategy will observe; returns
   {:result <dispatch result> :starts <count of start-dag! calls>}."
  [state f]
  (let [ns-sym 'hive-mcp.scheduler.dag-waves
        n      (create-ns ns-sym)
        starts (atom 0)]
    (intern n 'dag-state (atom state))
    (intern n 'capabilities #{:task-ids})
    (intern n 'start-dag! (fn [plan-id opts]
                            (swap! starts inc)
                            {:started true :plan-id plan-id :opts opts}))
    (try
      {:result (f) :starts @starts}
      (finally (remove-ns ns-sym)))))

(deftest dag-wave-second-call-for-same-plan-is-a-truthful-noop
  (testing "re-dispatching the SAME plan reports already-active, does not re-start"
    (let [{:keys [result starts]}
          (with-stub-runner
            {:active true :plan-id "plan-1"}
            #(spi/dispatch (method/->DagWaveStrategy) {:id "plan-1"} bounded))]
      (is (result/ok? result) "must NOT be an error — the scheduler is running fine")
      (is (true? (:already-active (:ok result))))
      (is (false? (:started (:ok result))))
      (is (= "plan-1" (:plan-id (:ok result))))
      (is (zero? starts) "start-dag! must not be called a second time"))))

(deftest dag-wave-refuses-a-different-plan-without-killing-the-active-one
  (testing "a DIFFERENT plan is refused loudly, naming the owner"
    (let [{:keys [result starts]}
          (with-stub-runner
            {:active true :plan-id "plan-1"}
            #(spi/dispatch (method/->DagWaveStrategy) {:id "plan-2"} bounded))]
      (is (result/err? result))
      (is (= :wf/dag-already-active (:error result)))
      (is (= "plan-2" (:requested-plan result)))
      (is (= "plan-1" (:active-plan result))
          "the error must name the plan that actually owns the scheduler")
      (is (zero? starts) "must not start a second scheduler"))))

(deftest dag-wave-starts-when-idle
  (testing "with no active DAG, dispatch starts the scheduler exactly once"
    (let [{:keys [result starts]}
          (with-stub-runner
            {:active false :plan-id nil}
            #(spi/dispatch (method/->DagWaveStrategy) {:id "plan-3"} (assoc bounded :resources {:x 1})))]
      (is (result/ok? result))
      (is (true? (:started (:ok result))))
      (is (= 1 starts))
      (is (nil? (:resources (:opts (:ok result))))
          ":resources is the strategy's own key and must not reach the runner"))))

(deftest dag-wave-stops-the-scheduler-it-started-when-start-throws
  (testing "a throw AFTER activation must not leave lings running behind an error"
    ;; start-dag! activates the scheduler and dispatches, then throws. Without
    ;; cleanup the caller sees :wf/dispatch-failed while the wave it started
    ;; keeps auto-advancing — the exact shape of the original hazard.
    (let [ns-sym 'hive-mcp.scheduler.dag-waves
          n      (create-ns ns-sym)
          state  (atom {:active false :plan-id nil})
          stops  (atom 0)]
      (intern n 'dag-state state)
      (intern n 'capabilities #{:task-ids})
      (intern n 'start-dag! (fn [plan-id _opts]
                              (reset! state {:active true :plan-id plan-id})
                              (throw (ex-info "boom after activation" {}))))
      (intern n 'stop-dag! (fn [] (swap! stops inc) (swap! state assoc :active false)))
      (try
        (let [r (spi/dispatch (method/->DagWaveStrategy) {:id "plan-4"} bounded)]
          (is (result/err? r))
          (is (= :wf/dispatch-failed (:error r)))
          (is (true? (:stopped? r)) "must report that it stopped what it started")
          (is (= 1 @stops) "stop-dag! must be called exactly once")
          (is (false? (:active @state)) "scheduler must not be left active"))
        (finally (remove-ns ns-sym))))))

(deftest dag-wave-does-not-stop-a-scheduler-owned-by-another-plan
  (testing "a throw must never stop a run this call does not own"
    (let [ns-sym 'hive-mcp.scheduler.dag-waves
          n      (create-ns ns-sym)
          state  (atom {:active false :plan-id nil})
          stops  (atom 0)]
      (intern n 'dag-state state)
      (intern n 'capabilities #{:task-ids})
      ;; throws, and leaves a DIFFERENT plan owning the scheduler
      (intern n 'start-dag! (fn [_plan-id _opts]
                              (reset! state {:active true :plan-id "someone-elses-plan"})
                              (throw (ex-info "boom" {}))))
      (intern n 'stop-dag! (fn [] (swap! stops inc)))
      (try
        (let [r (spi/dispatch (method/->DagWaveStrategy) {:id "plan-5"} bounded)]
          (is (result/err? r))
          (is (false? (:stopped? r)))
          (is (zero? @stops) "must not stop another plan's scheduler")
          (is (true? (:active @state)) "the other plan keeps running"))
        (finally (remove-ns ns-sym))))))

;; =============================================================================
;; Scope bound — a dag-wave run may only touch the plan's own cards.
;;
;; The scheduler sources work from the kanban todo list. Unbounded, a goal-run
;; would spawn lings on whatever the board holds. The strategy therefore
;; refuses a dispatch that names neither :task-ids nor an explicit
;; :board-wide?, and forwards the bound to start-dag! — but only to a
;; scheduler that declares it honours it.
;; =============================================================================

(defn- recording-runner
  "Intern a fake dag-waves ns whose start-dag! RECORDS every [plan-id opts] it
   is handed; `caps` is the capability set it advertises (nil = an older
   scheduler with no capabilities var). Runs f, removes the ns, returns
   {:result .. :calls [[plan-id opts] ..]}."
  [caps f]
  (let [ns-sym 'hive-mcp.scheduler.dag-waves
        n      (create-ns ns-sym)
        calls  (atom [])]
    (intern n 'dag-state (atom {:active false :plan-id nil}))
    (when caps (intern n 'capabilities caps))
    (intern n 'start-dag! (fn [plan-id opts]
                            (swap! calls conj [plan-id opts])
                            {:started true :plan-id plan-id}))
    (try {:result (f) :calls @calls}
         (finally (remove-ns ns-sym)))))

(deftest dag-wave-refuses-an-unbounded-dispatch
  (testing "no :task-ids and no :board-wide? -> refused, scheduler never started"
    (let [{:keys [result calls]}
          (recording-runner #{:task-ids}
            #(spi/dispatch (method/->DagWaveStrategy) {:id "p"} {:resources {}}))]
      (is (result/err? result))
      (is (= :wf/dag-unbounded (:error result)))
      (is (empty? calls) "start-dag! must not be reached")))
  (testing "an EMPTY :task-ids is not a bound"
    (let [{:keys [result calls]}
          (recording-runner #{:task-ids}
            #(spi/dispatch (method/->DagWaveStrategy) {:id "p"} {:task-ids #{}}))]
      (is (= :wf/dag-unbounded (:error result)))
      (is (empty? calls)))))

(deftest dag-wave-forwards-the-bound-to-the-scheduler
  (testing ":task-ids reach start-dag! as a set; strategy-only keys do not"
    (let [{:keys [result calls]}
          (recording-runner #{:task-ids}
            #(spi/dispatch (method/->DagWaveStrategy) {:id "p"}
                           {:task-ids ["c1" "c2"] :resources {:r 1} :run-id "run-1"}))]
      (is (result/ok? result))
      (is (= 1 (count calls)))
      (let [[pid opts] (first calls)]
        (is (= "p" pid))
        (is (= #{"c1" "c2"} (:task-ids opts)))
        (is (= "run-1" (:run-id opts)))
        (is (not (contains? opts :resources)))
        (is (not (contains? opts :board-wide?))))))
  (testing "a compiled goal step (no :id) is keyed by the run-id"
    (let [{:keys [calls]}
          (recording-runner #{:task-ids}
            #(spi/dispatch (method/->DagWaveStrategy) {:step/id :demo/scan}
                           {:task-ids #{"c1"} :run-id "wf-9"}))]
      (is (= "wf-9" (ffirst calls))))))

(deftest dag-wave-board-wide-must-be-explicit
  (testing ":board-wide? true is the only way to the unbounded mode"
    (let [{:keys [result calls]}
          (recording-runner #{:task-ids}
            #(spi/dispatch (method/->DagWaveStrategy) {:id "p"} {:board-wide? true}))]
      (is (result/ok? result))
      (is (= 1 (count calls)))
      (is (not (contains? (second (first calls)) :task-ids))))))

(deftest dag-wave-refuses-a-bound-an-old-scheduler-would-ignore
  (testing "a scheduler that does not declare :task-ids would drain the board -> refused"
    (let [{:keys [result calls]}
          (recording-runner nil
            #(spi/dispatch (method/->DagWaveStrategy) {:id "p"} {:task-ids #{"c1"}}))]
      (is (= :wf/scheduler-cannot-bound (:error result)))
      (is (empty? calls)))))

;; =============================================================================
;; :ling-wave — the agentic wave through hive-agent's own tool handlers.
;;
;; The runner is a stub interned into the namespace the strategy resolves
;; through (the seam, not the concretion), answering in the MCP text shape the
;; real handlers use, so the EDN round-trip is exercised too.
;; =============================================================================

(defn- mcp-text [body error?]
  (cond-> {:type "text" :text (pr-str body)} error? (assoc :isError true)))

(defn- with-stub-wave
  "Intern fake ling-wave MCP handlers answering `dispatch-resp` / `collect-resp`,
   run f, remove them. Returns {:result <dispatch result> :calls [[verb params]]}."
  [dispatch-resp collect-resp f]
  (let [ns-sym 'hive-agent.swarm.mcp-tool
        n      (create-ns ns-sym)
        calls  (atom [])]
    (intern n 'handle-dispatch (fn [p] (swap! calls conj [:dispatch p]) dispatch-resp))
    (intern n 'handle-collect  (fn [p] (swap! calls conj [:collect p])  collect-resp))
    (try {:result (f) :calls @calls}
         (finally (remove-ns ns-sym)))))

(def ^:private wave-step
  {:id :probe :title "probe" :task "say PONG"
   :providers [{:provider :openrouter :count 2}] :timeout-ms 1234})

(defn- run-wave [dispatch-resp collect-resp]
  (with-stub-wave dispatch-resp collect-resp
    #(spi/dispatch (method/->LingWaveStrategy) wave-step {:run-id "run-9"})))

(deftest ling-wave-describes-itself
  (is (= :method/ling-wave (:id (ports/describe (method/->LingWaveStrategy))))))

(deftest ling-wave-folds-a-fully-completed-wave-as-ok
  (let [{:keys [result calls]}
        (run-wave (mcp-text {:wave-id "w1" :size 2 :roster [{:ling-id "a"} {:ling-id "b"}]} false)
                  (mcp-text {:wave-id "w1" :outcomes [{:ling-id "a" :status :completed}
                                                       {:ling-id "b" :status :completed}]} false))]
    (is (result/ok? result))
    (is (= 2 (count (get-in result [:ok :outcomes]))))
    (is (= 2 (get-in result [:ok :completed])))
    (testing "the step's spec reaches dispatch, keyed by the workflow run-id"
      (let [[_ p] (first calls)]
        (is (= "say PONG" (:task p)))
        (is (= [{:provider :openrouter :count 2}] (:providers p)))
        (is (= "run-9" (:wave_id p)))
        (is (= 1234 (:member_timeout_ms p)) "each member may run as long as the step waits")))
    (testing "collect addresses the wave the dispatch answered, for the step's timeout"
      (let [[_ p] (second calls)]
        (is (= "w1" (:wave_id p)))
        (is (= 1234 (:timeout_ms p)))))))

(deftest ling-wave-reports-a-partial-wave-as-the-steps-failure
  (testing "one failed member is NOT an ok that happens to contain an error"
    (let [{:keys [result]}
          (run-wave (mcp-text {:wave-id "w1" :size 2 :roster []} false)
                    (mcp-text {:wave-id "w1" :outcomes [{:ling-id "a" :status :completed}
                                                         {:ling-id "b" :status :failed
                                                          :error-message "boom"}]} false))]
      (is (result/err? result))
      (is (= :wf/wave-incomplete (:error result)))
      (is (= 1 (:failed result)))
      (is (= 1 (:completed result)))
      (is (= "boom" (:error-message (second (:outcomes result)))) "says which, and why"))))

(deftest ling-wave-passes-a-dispatch-refusal-through-verbatim
  (testing "the tool's own refusal is the step's error, not a generic wrapper"
    (let [{:keys [result calls]}
          (run-wave (mcp-text {:error :wave/invalid-spec
                               :details {:error :wave/unknown-provider
                                         :available [:anthropic :openrouter]}} true)
                    (mcp-text {} false))]
      (is (result/err? result))
      (is (= :wave/invalid-spec (:error result)))
      (is (= :wave/unknown-provider (get-in result [:details :error]))
          "the deeper cause survives, nested, not clobbering the category")
      (is (= :ling-wave (:method result)))
      (is (= 1 (count calls)) "nothing to collect after a refused dispatch"))))
