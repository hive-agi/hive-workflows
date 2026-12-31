(ns hive-workflows.frontend.materialize
  "Materialize a compiled goal-plan into mem-kanban `todo` cards plus
   task->task :depends-on KG edges, so the EXISTING dag-wave scheduler executes
   it.

   dag-wave (hive-mcp.scheduler.dag-waves) sources ready work from mem-kanban
   `todo` cards and orders it by :depends-on KG edges BETWEEN task ids:
   get-task-dependencies reads the edges FROM a task, keeps :depends-on, and
   returns their :to. So a plan's step DAG lowers to exactly that shape — one
   `todo` card per step, and, for every step B whose :depends-on names producer
   A, one B --:depends-on--> A edge.

   The card store and the KG are a PORT (IPlanSink). The default host adapter
   resolves hive-mcp at CALL time, so this namespace carries no hive-mcp compile
   dependency and its pure part runs with no host on the classpath; a stub sink
   drives the whole boundary in tests.

   Usage: (materialize! (host-sink) plan {:directory dir :scope scope}) creates
   the cards and links; the plan then runs through the ordinary :method/dag-wave
   dispatch, whose start-dag! now finds those cards. Materializing does NOT start
   the scheduler — dispatching lings is a spend the caller opts into separately."
  (:require [hive-dsl.result :as result :refer [rescue]]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; ── plan -> task specs (pure) ────────────────────────────────────────────────

(defn- label [x] (if (or (keyword? x) (symbol? x)) (name x) (str x)))

(defn step->task-spec
  "The kanban task spec for one plan STEP. The step's own id rides as
   :plan-step-id and its producers ride as :depends-on (both plan-step-ids), so
   the boundary can remap them to task ids once the cards exist. A step may carry
   its own :title/:description/:priority/:tags; otherwise they are derived from
   the verb and the default method."
  [default-method step]
  {:title        (or (:title step)
                     (str "Execute " (label (or (:verb step) (:id step)))))
   :description  (or (:description step)
                     (str "Goal-plan step " (pr-str (:id step))
                          " (verb " (pr-str (:verb step))
                          ", method " (pr-str (or (:method step) default-method)) ")"))
   :priority     (or (:priority step) :medium)
   :tags         (vec (:tags step))
   :plan-step-id (:id step)
   :depends-on   (vec (:depends-on step))})

(defn plan->task-specs
  "Every step of PLAN as a kanban task spec, in step order."
  [{:keys [steps default-method]}]
  (mapv #(step->task-spec (or default-method :dag-wave) %) steps))

;; ── the sink port ────────────────────────────────────────────────────────────

(defprotocol IPlanSink
  "Where a materialized plan lands: a card store and a dependency graph."
  (-create-task! [sink spec directory]
    "Create a `todo` card from task-spec SPEC in DIRECTORY.
     -> {:ok task-id} or {:error detail}.")
  (-link-dep! [sink from-task to-task scope]
    "Record FROM-TASK depends-on TO-TASK. -> edge id, or nil on failure."))

;; ── materialize (boundary) ───────────────────────────────────────────────────

(defn materialize!
  "Create one `todo` card per step of PLAN through SINK, then one
   from->to :depends-on link for every dependency, remapped to the new task ids.

   Opts: :directory (card scope) :scope (edge scope).

   -> {:step->task {step-id task-id} :task-ids [..] :edges [..]
       :failures [{:step-id .. :error ..}] :complete? bool}

   Never throws. A step whose card fails is recorded in :failures and its links
   are skipped; :complete? is true only when every step became a card, so a
   partial materialization can never masquerade as a whole plan. A dependency
   edge is emitted only when BOTH endpoints have cards, so a dropped step cannot
   leave a dangling edge."
  [sink plan {:keys [directory scope]}]
  (let [specs (plan->task-specs plan)
        {:keys [step->task task-ids failures]}
        (reduce (fn [acc spec]
                  (let [r (-create-task! sink spec directory)]
                    (if-let [tid (:ok r)]
                      (-> acc
                          (assoc-in [:step->task (:plan-step-id spec)] tid)
                          (update :task-ids conj tid))
                      (update acc :failures conj {:step-id (:plan-step-id spec)
                                                  :error   (:error r)}))))
                {:step->task {} :task-ids [] :failures []}
                specs)
        edges (into []
                    (for [spec specs
                          :let  [from (step->task (:plan-step-id spec))]
                          :when from
                          dep   (:depends-on spec)
                          :let  [to (step->task dep)]
                          :when to
                          :let  [e (-link-dep! sink from to scope)]
                          :when e]
                      e))]
    {:step->task step->task
     :task-ids   task-ids
     :edges      edges
     :failures   failures
     :complete?  (= (count task-ids) (count specs))}))

;; ── the live host adapter (resolved at call time) ────────────────────────────

(defn- resolve-fn [sym] (rescue nil (requiring-resolve sym)))

(defn host-sink
  "An IPlanSink over the live mem-kanban store and KG, resolved at call time so
   this ns carries no hive-mcp compile dependency. Both operations DEGRADE
   rather than throw when the host is absent: -create-task! yields
   {:error :materialize/host-absent}, -link-dep! yields nil — so a materialize!
   with no host on the classpath reports every step in :failures instead of
   crashing."
  []
  (reify IPlanSink
    (-create-task! [_ {:keys [title description priority tags]} directory]
      (if-let [create (resolve-fn 'hive-mcp.tools.memory-kanban/handle-mem-kanban-create)]
        (rescue {:error :materialize/create-threw}
          (let [read-str (resolve-fn 'clojure.data.json/read-str)
                params   (cond-> {:title     title
                                  :priority  (label (or priority :medium))
                                  :directory directory}
                           description (assoc :description description)
                           (seq tags)  (assoc :tags (mapv label tags)))
                res      (create params)]
            (if (:isError res)
              {:error (:text res)}
              (let [parsed (when read-str
                             (rescue nil (read-str (:text res) :key-fn keyword)))
                    id     (or (:id parsed) (get parsed "id"))]
                (if id {:ok id} {:error :materialize/no-task-id})))))
        {:error :materialize/host-absent}))
    (-link-dep! [_ from-task to-task scope]
      (when-let [add (resolve-fn 'hive-mcp.knowledge-graph.edges/add-edge!)]
        (rescue nil
          (add {:from        from-task
                :to          to-task
                :relation    :depends-on
                :scope       scope
                :confidence  1.0
                :source-type :automated
                :created-by  "hive-workflows/materialize"}))))))

(defn materialize-goal!
  "Materialize PLAN onto the live host. Convenience over (materialize! (host-sink)
   plan opts). Opts: :directory :scope. Returns the materialize! result; with no
   host present every step lands in :failures and :complete? is false."
  ([plan] (materialize-goal! plan {}))
  ([plan opts] (materialize! (host-sink) plan opts)))
