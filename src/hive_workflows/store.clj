(ns hive-workflows.store
  "InMemoryWorkflowStore — an IWorkflowStore over an atom, holding authored wf-IR
   ASTs by id with revision + summary metadata. KG-memory backing (durable,
   queryable authored ASTs) is M8b; this is the M2/M8 in-memory seat."
  (:require [hive-contracts.workflow.ports :as ports]
            [hive-workflows.ir :as ir]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- summary
  "Wire-safe row projection. :updated is rendered as an ISO-8601 string: a raw
   java.time.Instant prints as #object[...] and is neither EDN-readable nor
   JSON-safe, and these rows go out verbatim through mcp/list-workflows."
  [{:keys [workflow-id title tags revision updated]}]
  {:workflow-id workflow-id :title title :tags tags :revision revision
   :updated (some-> updated str)})

(defrecord InMemoryWorkflowStore [state]
  ports/IWorkflowStore

  (put-workflow! [_ workflow-id ast]
    (when-not (ir/valid? ast)
      (throw (ex-info "not a valid WorkflowAST"
                      {:error :store/invalid-ast :explanation (ir/explain ast)})))
    (let [rev (inc (get-in @state [workflow-id :revision] 0))]
      (swap! state assoc workflow-id
             {:workflow-id workflow-id
              :ast         ast
              :revision    rev
              :title       (or (get-in ast [:wf/meta :title]) (str workflow-id))
              :tags        (vec (get-in ast [:wf/meta :tags] []))
              :updated     (java.time.Instant/now)})
      {:stored? true :workflow-id workflow-id :revision rev}))

  (get-workflow [_ workflow-id]
    (get-in @state [workflow-id :ast]))

  (list-workflows [_ {:keys [tags limit]}]
    (let [tagset (set tags)
          rows   (->> (vals @state)
                      (filter (fn [w] (or (empty? tagset) (every? (set (:tags w)) tagset))))
                      (map summary)
                      (sort-by (comp str :workflow-id)))]
      (vec (if limit (take limit rows) rows))))

  (delete-workflow! [_ workflow-id]
    (let [existed? (contains? @state workflow-id)]
      (swap! state dissoc workflow-id)
      {:deleted? existed? :workflow-id workflow-id})))

(defn in-memory-store
  "Build an empty InMemoryWorkflowStore."
  []
  (->InMemoryWorkflowStore (atom {})))
