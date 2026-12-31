(ns hive-workflows.mcp
  "Host-facing introspection + lifecycle facade for the wf-IR combinator engine.
   The hive-mcp workflow tool reaches these fns by requiring-resolve — no
   hive-mcp compile dependency. Every fn returns plain data or a hive-dsl Result.
   Holds the process-wide store + engine singletons."
  (:require [hive-dsl.result :as result :refer [rescue]]
            [hive-spi.workflow.engine :as eng]
            [hive-contracts.workflow.ports :as ports]
            [hive-workflows.author :as author]
            [hive-workflows.engine :as engine]
            [hive-workflows.ir :as ir]
            [hive-workflows.method :as method]
            [hive-workflows.store :as store]
            [hive-workflows.vocab.federation :as federation]
            [hive-contracts.workflow.planner :as planner]
            [hive-workflows.frontend.goal :as goal]
            [hive-workflows.frontend.materialize :as materialize]
            [hive-workflows.verify.soundness :as soundness]
            [hive-workflows.algebra.describe :as describe]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; Singletons — the stateful boundary
;;; ===========================================================================

(defonce ^:private store* (store/in-memory-store))
(defonce ^:private engine* (engine/combinator-engine))

(defn- store "The process-wide IWorkflowStore." [] store*)
(defn engine "In-process engine port resolved by hive-mcp addons runtime ports.
  Must never be returned as a tool result; wire callers use the projections
  (list-workflows, describe-workflow, status)." [] engine*)

(defn- host-capabilities []
  (or (rescue nil ((requiring-resolve 'hive-mcp.protocols.workflow/capabilities)))
      {:enhanced? false :engine-type :noop}))

(defn install!
  "Install the facade engine as the host active workflow engine (DIP seam).
   Returns :installed | :host-absent."
  []
  (if-let [install-fn (rescue nil (requiring-resolve 'hive-mcp.protocols.workflow/set-workflow-engine!))]
    (do (install-fn engine*) :installed)
    :host-absent))

;;; ===========================================================================
;;; Authoring — fail-loud
;;; ===========================================================================

(defn- known [opts] (author/live-known (set (:predicates opts))))

(defn- verb-tag
  "Slash-free tag for a verb keyword (tag matching splits on '/'): namespaced
   verbs become verb:<ns>.<name>, bare verbs verb:<name>."
  [v]
  (str "verb:" (if-let [ns (namespace v)] (str ns "." (name v)) (name v))))

(defn- persist-memory!
  "Best-effort: persist an authored workflow as a KG-memory entry tagged
   `workflow:<id>` + one `verb:<v>` per referenced verb, so the graph answers
   which-workflows-use-<verb>. Returns the memory entry id read from the host's
   JSON answer, or nil. Never throws."
  [wid ast refs opts]
  (when-let [add (rescue nil (requiring-resolve 'hive-mcp.tools.memory.crud/handle-add))]
    (rescue nil
      (let [verbs    (:verbs refs)
            read-str (requiring-resolve 'clojure.data.json/read-str)
            resp     (add (cond-> {:type    "note"
                                   :async   false
                                   :content (str "# HWF2 workflow " wid "\n\n"
                                                 (or (get-in ast [:wf/meta :title]) "") "\n\n"
                                                 "Verbs: " (pr-str verbs) "\n\n"
                                                 "```edn\n" (pr-str ast) "\n```")
                                   :tags    (into ["hwf2" "workflow-ast" (str "workflow:" wid)]
                                                  (map verb-tag) verbs)}
                            (:directory opts) (assoc :directory (:directory opts))))
            txt      (or (:text resp) (some-> resp :content first :text))
            parsed   (rescue nil (read-str (str txt) :key-fn keyword))]
        (when (map? parsed)
          (let [id (:id parsed)]
            (when (string? id) id)))))))

(defn- workflow-id-of [ast opts]
  (or (:workflow-id opts)
      (some-> (get-in ast [:wf/meta :id]) name)
      (get-in ast [:wf/meta :plan/id])
      (str "wf-" (Integer/toHexString (hash ast)))))

(defn author
  "Validate `ast-edn` against the live vocab (fail-loud, dry-run — no persist).
   Result ok {:ast :refs} | err :author/invalid-ast | :author/unknown-refs."
  [ast-edn opts]
  (author/author-workflow ast-edn (known opts)))

(defn register
  "Author `ast-edn` then persist the validated AST in the store AND as a
   KG-memory entry (tagged for which-workflows-use-<verb> queries). Result ok
   {:workflow-id :revision :refs :memory-id} | err (author failures pass loud)."
  [ast-edn opts]
  (let [r (author ast-edn opts)]
    (if (result/ok? r)
      (let [ast (get-in r [:ok :ast])
            wid (workflow-id-of ast opts)
            put (ports/put-workflow! store* wid ast)
            mid (persist-memory! wid ast (get-in r [:ok :refs]) opts)]
        (result/ok (merge put {:refs (get-in r [:ok :refs]) :memory-id mid})))
      r)))

;;; ===========================================================================
;;; Reads
;;; ===========================================================================

(defn list-workflows
  "Stored workflow summaries + host engine backing (flags a Noop-only host)."
  [opts]
  {:workflows (ports/list-workflows store* (select-keys opts [:tags :limit]))
   :engine    (host-capabilities)})

(defn get-workflow
  "Result ok {:workflow-id :ast} | err :workflow/not-found."
  [workflow-id]
  (if-let [ast (ports/get-workflow store* workflow-id)]
    (result/ok {:workflow-id workflow-id :ast ast})
    (result/err :workflow/not-found {:workflow-id workflow-id})))

(defn describe-workflow
  "Introspection map: referenced verbs/predicates, the description :tree, meta +
   root op. Result ok | err :workflow/not-found.

   Both projections are folds of the same wf-IR through ir/fold — RefsAlgebra
   (via author/ast-refs) and DescribeAlgebra — so the shipped description cannot
   drift from the evaluated structure."
  [workflow-id]
  (if-let [ast (ports/get-workflow store* workflow-id)]
    (result/ok (merge {:workflow-id workflow-id
                       :meta (:wf/meta ast)
                       :op   (:wf/op ast)
                       :tree (describe/describe ast)}
                      (author/ast-refs ast)))
    (result/err :workflow/not-found {:workflow-id workflow-id})))

;;; ===========================================================================
;;; Execution
;;; ===========================================================================

(defn- ->workflow [workflow-id ast]
  {:workflow-id workflow-id :ast ast :steps (:wf/children ast [])})

(defn run
  "Execute a stored workflow through the engine. Returns a wire-safe summary
   (no eval-context fns). Result ok <summary> | err :workflow/not-found."
  [workflow-id opts]
  (if-let [ast (ports/get-workflow store* workflow-id)]
    (let [s (eng/execute-workflow engine* (->workflow workflow-id ast) opts)]
      (result/ok (dissoc s :final-context)))
    (result/err :workflow/not-found {:workflow-id workflow-id})))

(defn status
  "Wire-safe run status for `workflow-id` (drops the raw eval-context result).
   A run read back from the run store already carries :ok? in place of :result."
  [workflow-id]
  (let [s (eng/get-status engine* workflow-id)]
    (-> s
        (dissoc :result)
        (assoc :ok? (if (contains? s :result)
                      (boolean (result/ok? (:result s)))
                      (boolean (:ok? s)))))))

(defn attach-run-store!
  "Back the facade engine with `run-store` (an IWorkflowPersistence), recovering
   the runs it already holds. See engine/attach-run-store!."
  [run-store]
  (engine/attach-run-store! engine* run-store))

(defn cancel "Cancel a running workflow." [workflow-id opts]
  (eng/cancel-workflow engine* workflow-id opts))

;;; ===========================================================================
;;; Vocabulary + method introspection
;;; ===========================================================================

(defn- describe-strategy
  "Describe one method strategy, or nil when neither the live registry nor the
   core map knows `k`. The registry wins, so a hot-registered strategy describes
   ITSELF rather than the core key it may shadow, and carries the owner that
   registered it. :source says which answered."
  [k]
  (let [entry (method/live-entry k)]
    (when-let [s (method/strategy-for k)]
      (merge {:method k :source (if entry :registry :core)}
             (when entry {:owner (:owner entry)})
             (rescue {} (ports/describe s))))))

(defn- known-methods
  "Every method key that can be described or dispatched right now: the live
   registry's plus core's, sorted so the wire order is stable."
  []
  (sort (into (set (keys method/strategies)) (method/live-methods))))

(defn describe-method
  "Describe one method strategy, or all when `m` is nil.

   \"All\" is the UNION of the live host registry and the closed core map, so a
   strategy an addon hot-registered is discoverable by the same call that lists
   the built-ins — and an unknown method reports that union as :known."
  ([] {:methods (into [] (keep describe-strategy) (known-methods))})
  ([m] (or (describe-strategy (keyword m))
           (result/err :method/unknown {:method m :known (vec (known-methods))}))))

(defn describe-vocabulary
  "Describe one verb, or list every verb when `verb` is nil."
  ([] {:verbs (federation/list-verbs)})
  ([verb] (or (federation/describe-verb (keyword verb))
              (result/err :vocab/unknown {:verb verb}))))

(defn- federation-verb-index
  "Project the live verb federation to a planner verb-index: {verb-id ->
   effect-ontology} over every vocab-authored verb that declares one."
  []
  (into {}
        (keep (fn [{:keys [id ontology]}] (when ontology [id ontology])))
        (federation/list-verbs)))

(defn plan-goal
  "Synthesize + soundness-check a plan for `goal-spec` (a GoalSpec) over a verb
   effect-ontology index. `opts`: :verb-index (explicit {verb-id -> ontology};
   defaults to the live federation), :author? (persist the compiled wf-IR through
   the author path when true), :default-method, :predicates, :directory.

   Result ok — dry-run (default): {:plan Plan-EDN :sound? true :soundness cert
   :proof {step-id -> Fact}}; :author? true: the register result (stored wf-IR +
   :memory-id) merged with {:plan :proof :sound?}. Fail-loud err:
   :goal/invalid-spec, :goal/no-plan {:unsatisfiable [Fact ...]}, :plan/unsound,
   or an :author/* failure. Total — never throws.

   A :goal/no-plan over the DEFAULTED index also carries :cause. Two very
   different situations produce the same failure — a goal that is genuinely
   unreachable through a rich vocabulary, and a vocabulary that declares no
   effect ontology at all, in which case NOTHING is plannable and the goal was
   never the problem. The live federation is currently the second case, so the
   error says which one it is instead of leaving the caller to guess."
  [goal-spec {:keys [author? verb-index default-method] :as opts}]
  (if-not (planner/goal-spec? goal-spec)
    (result/err :goal/invalid-spec {:explanation (planner/explain-goal-spec goal-spec)})
    (let [explicit? (some? verb-index)
          vi        (or verb-index (federation-verb-index))
          diagnose  (fn [r]
                      (if (and (result/err? r)
                               (= :goal/no-plan (:error r))
                               (not explicit?)
                               (empty? vi))
                        (merge r
                               {:cause               :goal/no-ontology
                                :federation-verbs    (count (federation/list-verbs))
                                :verbs-with-ontology 0
                                :hint                (str "The live federation declares no effect ontology, "
                                                          "so no goal is plannable over it. Pass an explicit "
                                                          ":verb-index, or register verbs carrying "
                                                          ":requires/:provides via hive-workflows.vocab/register-verb!.")})
                        r))]
      (result/bind
       (diagnose (goal/goal->plan-edn goal-spec {:verb-index vi :default-method default-method}))
       (fn [plan-edn]
         (let [sound (soundness/check-soundness (:steps plan-edn) (:init goal-spec) vi)]
           (cond
             (result/err? sound) sound
             author?
             (result/map-ok
              (register (goal/plan-edn->goal-ir goal-spec plan-edn
                                                {:verb-index vi :default-method default-method})
                        opts)
              (fn [reg] (assoc reg :plan plan-edn :proof (:proof plan-edn) :sound? true)))
             :else
             (result/ok {:plan      plan-edn
                         :sound?    true
                         :soundness (:ok sound)
                         :proof     (:proof plan-edn)}))))))))

(defn goal-run
  "Goal-directed EXECUTION: compile + author `goal-spec` to a stored wf-IR
   (fail-loud on unsound / unknown refs), then execute it through the engine —
   real `:method` dispatch (dag-wave default) against live agents. `opts` mirrors
   `plan-goal` (:verb-index :default-method :predicates :directory) plus :run-opts
   forwarded to the engine.

   :materialize? true (default false) FIRST lowers the plan onto mem-kanban —
   one `todo` card per step with the step DAG as :depends-on KG edges
   (frontend.materialize) — so the dag-wave the engine then triggers finds those
   cards and runs them in dependency order rather than ambient todos. This
   creates cards and, once the scheduler advances, dispatches lings (spend), so
   it is opt-in. :plan-sink injects the materialize sink (defaults to the live
   host); the materialize result rides back under :materialized.

   Result ok {:workflow-id :revision :refs :memory-id :plan :proof :sound? true
   :run <summary> [:materialized ...]} | err (goal / soundness / author failures
   pass loud). Total — never throws beyond the Result contract.

   Scope guard: the run's :method dispatch is BOUNDED to the plan's own cards.
   With :materialize? the created task ids ride into every step's dispatch opts
   as :task-ids, so the dag-wave scheduler can never pick up an unrelated todo.
   A partial materialization (:complete? false) is refused before the engine
   runs — executing half a plan is not the plan. Without :materialize? no
   bound exists, so :method/dag-wave refuses (:wf/dag-unbounded) unless the
   caller passes :board-wide? true in run-opts' :dispatch-opts deliberately."
  [goal-spec {:keys [run-opts materialize? plan-sink directory] :as opts}]
  (result/bind
   (plan-goal goal-spec (assoc opts :author? true))
   (fn [authored]
     (let [mat (when materialize?
                 (materialize/materialize! (or plan-sink (materialize/host-sink))
                                           (:plan authored)
                                           {:directory directory :scope directory}))]
       (if (and materialize? (not (:complete? mat)))
         (result/err :goal/materialize-incomplete
                     {:workflow-id  (:workflow-id authored)
                      :materialized mat
                      :hint         "No step was dispatched; fix the failed cards and retry."})
         (let [run-opts* (cond-> (or run-opts {})
                           materialize?
                           (update :dispatch-opts merge
                                   {:task-ids (set (:task-ids mat))}
                                   (when directory {:cwd directory})))]
           (result/map-ok
            (run (:workflow-id authored) run-opts*)
            (fn [summary] (cond-> (assoc authored :run summary)
                            materialize? (assoc :materialized mat))))))))))

(defn goal-schema
  "Project the GoalSpec contract (JSON-Schema + valid example + verb-index example
   + how-to) for zero-source-read goal authoring — the single-source projection of
   the hive-spi GoalSpec value-object through compile-op. Result ok <contract> |
   err :goal/schema-unavailable when the hive-spi schema deriver is off classpath."
  []
  (if-let [compile-op (rescue nil (requiring-resolve 'hive-spi.schema.derive/compile-op))]
    (result/ok
     {:for                "swarm goal-plan / goal-run :goal_spec — a propositional GoalSpec: reach :goal facts from :init facts"
      :json-schema        (:input-schema (compile-op planner/GoalSpec))
      :required           ["goal" "init"]
      :fact-shape         "[:namespaced/kw & ground-literals] — a ground EDN tuple; head is a qualified keyword"
      :enums              {:opaque ["skip" "reject"]}
      :example            {:goal #{[:work/committed] [:human/notified]} :init #{}}
      :example-verb-index {:demo/scan   {:provides #{[:carto/scanned]} :cost 1}
                           :demo/test   {:requires #{[:carto/scanned]} :provides #{[:tests/green]} :cost 1}
                           :demo/commit {:requires #{[:tests/green]} :provides #{[:work/committed]} :cost 1}
                           :demo/notify {:provides #{[:human/notified]} :cost 1}}
      :how-to             (str "1) Compose a GoalSpec {:goal #{facts} :init #{facts}}. "
                               "2) `swarm goal-plan` with goal_spec=<edn> (+ optional verb_index) for a "
                               "dry-run sound Plan-EDN. 3) `swarm goal-run` to author + execute it against "
                               "live agents (real :method dispatch). Omit verb_index to plan over the live "
                               "verb federation.")})
    (result/err :goal/schema-unavailable
                {:message "hive-spi.schema.derive/compile-op not on the runtime classpath"})))