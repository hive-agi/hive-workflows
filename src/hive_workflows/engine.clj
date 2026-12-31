(ns hive-workflows.engine
  "CombinatorWorkflowEngine — an IWorkflowEngine backed by the wf-IR + EvalAlgebra.
   Compiles a Plan-EDN (IPlanCompiler) to wf-IR, runs it through EvalAlgebra, and
   tracks per-run status in a runs registry addressed by workflow-id. execute-step
   addresses a sub-node by its structural :wf/id path. Installs into the host
   active-engine slot via requiring-resolve (no hive-mcp compile dependency)."
  (:require [hive-dsl.result :as result :refer [rescue]]
            [hive-spi.workflow.engine :as engine]
            [hive-contracts.workflow.ports :as ports]
            [hive-workflows.algebra.eval :as ev]
            [hive-workflows.frontend.plan :as plan]
            [hive-workflows.frontend.goal :as goal]
            [hive-workflows.run-store :as run-store]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- now [] (System/currentTimeMillis))

(defn- find-node
  "Resolve the sub-node addressed by the structural :wf/id path, or nil."
  [ast wf-id]
  (reduce (fn [node idx] (get-in node [:wf/children idx])) ast wf-id))

(def ^:private cancel-token-key
  "Where a run's cancel token is parked in the runs registry.

   Namespaced and stripped from every reported status: the token is a live atom,
   and a status report crosses a serializer. Cancellation only reaches a running
   fold through this atom, because ev/run is synchronous and the cancel arrives
   on a different thread than the one folding."
  ::cancel-token)

(defn- report-of
  "A run's registry entry projected for reporting: the live token never leaves."
  [run]
  (dissoc run cancel-token-key))

(defn- durable-of
  "The part of a run written to the run store: wire-safe EDN. The raw eval
   Result carries the fold context (dispatch fns, sinks) and is reduced to its
   outcome; the live token is dropped."
  [run]
  (let [r (:result run)]
    (cond-> (dissoc run cancel-token-key :result)
      (some? r) (assoc :ok? (boolean (result/ok? r))
                       :errors (if (result/ok? r) [] [(:error r)])))))

(defn- store-of [engine] (some-> (:store engine) deref))

(defn- persist!
  "Write run `wid` from the in-process registry through the run store. A store
   failure never fails the run; the store's answer is returned."
  [engine wid]
  (when-let [s (store-of engine)]
    (when-let [run (get @(:runs engine) wid)]
      (rescue {:saved? false :workflow-id wid :error :run-store/threw}
              (engine/save-state s wid (durable-of run))))))

(defn- entry-of
  "Run `wid` as this engine knows it: the in-process registry first, then the
   run store, which is how a run started before a restart is found."
  [engine wid]
  (or (get @(:runs engine) wid)
      (when-let [s (store-of engine)]
        (rescue nil (engine/load-state s wid)))))

(defn- update-run!
  "Apply `f` to run `wid` (seeded from the run store when this process has not
   seen it), then write the result through."
  [engine wid f]
  (let [seed (when-not (contains? @(:runs engine) wid) (entry-of engine wid))]
    (swap! (:runs engine) update wid (fn [st] (f (or st seed))))
    (persist! engine wid)))

(defrecord CombinatorWorkflowEngine [compiler runs store]
  engine/IWorkflowEngine

  (load-workflow [_ workflow-name opts]
    (if-let [goal-spec (:goal opts)]
      (let [ped-r (goal/goal->plan-edn goal-spec opts)]
        (if (result/err? ped-r)
          {:workflow-id   (str "wf-goal-" (now)) :loaded? false
           :error         (:error ped-r)
           :unsatisfiable (:unsatisfiable ped-r)
           :errors        [(str "no-plan: unsatisfiable " (:unsatisfiable ped-r))]}
          (let [ped (:ok ped-r)
                ast (goal/plan-edn->goal-ir goal-spec ped opts)]
            {:workflow-id (str "wf-" (:id ped) "-" (now)) :name (:id ped)
             :plan ped :ast ast :steps (:steps ped) :loaded? true :errors []})))
      (let [plan (or (:plan opts) workflow-name)
            wid  (str "wf-" (name (or (:id plan) :anon)) "-" (now))
            ast  (rescue nil (ports/compile-plan compiler plan opts))]
        (if ast
          {:workflow-id wid :name (:title plan) :plan plan :ast ast
           :steps (:steps plan) :loaded? true :errors []}
          {:workflow-id wid :name (:title plan) :loaded? false
           :errors ["compile-plan failed"]}))))

  (validate-workflow [_ workflow]
    (let [v (ports/validate-plan compiler (:plan workflow))]
      (assoc v :dependency-order
             (mapv (fn [w] (mapv :id w))
                   (rescue [] (plan/kahn-waves (get-in workflow [:plan :steps])))))))

  (execute-workflow [this workflow opts]
    (let [wid      (:workflow-id workflow)
          ast      (:ast workflow)
          ;; a caller may bring its own token (it may be cancelling several runs
          ;; at once); whichever token the run actually folds under is the one
          ;; registered, or cancel-workflow would trip an atom nobody reads
          run-opts (merge {:run-id wid :cancel-token (atom false)} opts)
          token    (:cancel-token run-opts)]
      ;; registered BEFORE dispatch: a cancel landing in that window must still
      ;; find the token, and it will be seen at the run's very first node
      (swap! runs assoc wid {:workflow-id wid :status :running
                             :started-at (now) :steps-total (count (:steps workflow))
                             cancel-token-key token})
      (persist! this wid)
      (let [r         (rescue (result/err :wf/engine-threw {:workflow-id wid})
                              (ev/run ast run-opts))
            ok?       (result/ok? r)
            cancelled? (= :wf/cancelled (:error r))]
        (update-run! this wid
                     #(merge % {:status (cond ok? :completed cancelled? :cancelled :else :failed)
                                :completed-at (now) :result r}))
        {:success?      ok?
         :workflow-id   wid
         :steps-total   (count (:steps workflow))
         :results       (when ok? (get-in r [:ok :value]))
         :errors        (if ok? [] [(:error r)])
         :final-context (when ok? (get-in r [:ok :ctx]))})))

  (execute-step [this workflow step-id opts]
    (let [wid    (:workflow-id workflow)
          run-id (str wid "/" step-id)
          fresh  {:workflow-id wid :started-at (now)
                  :steps-total (count (:steps workflow)) :steps-completed 0}]
      (if-let [node (find-node (:ast workflow) step-id)]
        ;; the prior env is read through the run store, so a stepped run begun
        ;; before a restart continues from the context it had reached
        (let [prior (get-in (entry-of this wid) [:context :env] {})
              r     (rescue (result/err :wf/step-threw {:step-id step-id})
                            (ev/run node (merge {:run-id run-id} opts
                                                {:env (merge prior (:env opts))})))
              ok?   (result/ok? r)
              env'  (if ok? (get-in r [:ok :ctx :env] prior) prior)]
          (update-run! this wid
                       (fn [st]
                         (-> (or st fresh)
                             (assoc :status (if ok? :running :failed)
                                    :context {:env env'}
                                    :last-step step-id
                                    :updated-at (now))
                             (update :steps-completed (fnil (if ok? inc identity) 0)))))
          {:success? ok? :step-id step-id
           :result   (when ok? (get-in r [:ok :value]))
           :errors   (if ok? [] [(:error r)])
           :context  {:env env'}})
        (do (update-run! this wid
                         (fn [st] (assoc (or st fresh) :status :failed :updated-at (now))))
            {:success? false :step-id step-id :result nil
             :errors [(str "no node at :wf/id " step-id)]
             :context (get (entry-of this wid) :context {})}))))

  (get-status [this workflow-id]
    (merge {:workflow-id workflow-id :status :unknown
            :steps-completed 0 :steps-total 0 :errors [] :progress 0.0}
           (report-of (entry-of this workflow-id))))

  (cancel-workflow [this workflow-id _opts]
    (let [existing (entry-of this workflow-id)]
      (if (= :running (:status existing))
        ;; trip the token FIRST: flipping the status alone let the fold run to
        ;; completion and then overwrite :cancelled with its own outcome, so a
        ;; cancel was only ever a label on a run that never stopped
        (do (some-> (get existing cancel-token-key) (reset! true))
            (update-run! this workflow-id #(merge % {:status :cancelled :completed-at (now)}))
            {:success? true :workflow-id workflow-id :status :cancelled})
        {:success? false :workflow-id workflow-id
         :status (:status existing :unknown) :errors ["not running / unknown"]})))

  engine/IWorkflowPersistence
  (save-state [_ workflow-id state]
    (if-let [s @store]
      (engine/save-state s workflow-id state)
      {:saved? false :workflow-id workflow-id :error :run-store/absent}))
  (load-state [_ workflow-id]
    (some-> @store (engine/load-state workflow-id)))
  (list-workflows [_ opts]
    (if-let [s @store] (engine/list-workflows s opts) []))

  ports/IIntrospectable
  (describe [_]
    {:id :hive-workflows/combinator-engine
     :title "CombinatorWorkflowEngine"
     :doc "IWorkflowEngine backed by wf-IR + EvalAlgebra; plan->IR->run. Run state is written through an IWorkflowPersistence run store."
     :tags #{:workflow :engine :hwf2}}))

(defn combinator-engine
  "Build a CombinatorWorkflowEngine over `compiler` (default: a fresh
   PlanCompiler) and `run-store`, an IWorkflowPersistence (default: a fresh
   in-memory store). A durable run store is what lets a run outlive the process."
  ([] (combinator-engine (plan/plan-compiler)))
  ([compiler] (combinator-engine compiler (run-store/in-memory-run-store)))
  ([compiler store]
   (->CombinatorWorkflowEngine compiler (atom {}) (atom store))))

(defn attach-run-store!
  "Point `engine` at `store` (an IWorkflowPersistence) and recover the runs it
   holds. Returns {:attached? true :interrupted [workflow-id ...]}.

   A whole-run fold persisted as :running and not in this process cannot still
   be running: the fold is synchronous and in-process, so the process that ran
   it is gone. Such runs are marked :interrupted, not left reporting a run that
   will never finish. A stepped run (it carries :last-step) is driven step by
   step by its caller, so it stays :running and resumable."
  [engine store]
  (reset! (:store engine) store)
  (let [live    (set (keys @(:runs engine)))
        orphans (->> (rescue [] (engine/list-workflows store {:status :running}))
                     (remove :last-step)
                     (map :workflow-id)
                     (remove live)
                     vec)]
    (doseq [wid orphans]
      (rescue nil
        (engine/save-state store wid
                           (assoc (engine/load-state store wid)
                                  :status :interrupted :interrupted-at (now)))))
    {:attached? true :interrupted orphans}))

(defn install!
  "Set a fresh CombinatorWorkflowEngine as the host active workflow engine (DIP).
   Returns :installed | :host-absent."
  []
  (if-let [set-engine! (rescue nil (requiring-resolve 'hive-mcp.protocols.workflow/set-workflow-engine!))]
    (do (set-engine! (combinator-engine)) :installed)
    :host-absent))
