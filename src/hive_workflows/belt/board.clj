(ns hive-workflows.belt.board
  "Belt kanban boundary. IBoard: read a card, move it, attach a report note.
   HostBoard over the host :tools/invoke port (addressed by host-routes);
   MemoryBoard is the in-process double."
  (:require [clojure.string :as str]
            [hive-dsl.result :as result :refer [ok? try-effect*]]
            [hive-workflows.saa-act :as act]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defprotocol IBoard
  (card [this card-id]
    "{:id :title :description :status :project-id} or nil when absent.")
  (move! [this card-id status]
    "Move the card to status (todo|inprogress|inreview|done). ok {:id :status} or err.")
  (attach-report! [this card-id report]
    "Store report {:content :tags} as a note linked to the card.
     ok {:memory-id} or err."))

;; =============================================================================
;; Host board
;; =============================================================================

(def host-routes
  "Board operation -> [tool-name command] on the host MCP surface."
  {:kanban/get    ["project" "kanban get"]
   :kanban/update ["project" "kanban update"]
   :memory/add    ["memory" "add"]})

(defn- call-host [{:keys [invoke read-json]} op args]
  (let [[tool command] (get host-routes op)
        answer (try-effect* :belt.host/invoke-threw
                 (invoke tool (assoc args :command command)))]
    (if (ok? answer)
      (act/read-response read-json (:ok answer))
      {:error? true :body nil :text (:message answer)})))

(defn- content-field [body k]
  (let [c (:content body)]
    (or (when (map? c) (get c k)) (get body k))))

(defrecord HostBoard [ports]
  IBoard
  (card [_ card-id]
    (let [{:keys [error? body]} (call-host ports :kanban/get {:id card-id})]
      ;; A miss is a non-error body carrying :error and the asked :id.
      (when (and (not error?) body (:id body) (not (:error body)) (:is_kanban body))
        {:id          (:id body)
         :title       (or (:title body) (content-field body :title))
         :description (or (:description body) (content-field body :description))
         :status      (or (:status body) (content-field body :status))
         :project-id  (:project-id body)})))

  (move! [_ card-id status]
    (let [{:keys [error? body text]} (call-host ports :kanban/update
                                                {:task_id card-id :new_status status})]
      (if (or error? (and body (false? (:success body))))
        (result/err :belt/move-failed {:card-id card-id :status status :text text})
        (result/ok {:id card-id :status status}))))

  (attach-report! [_ card-id {:keys [content tags]}]
    (let [{:keys [error? body text]} (call-host ports :memory/add
                                                {:type          "note"
                                                 :content       content
                                                 :tags          (vec (distinct (concat ["belt-report"] tags)))
                                                 :kg_implements [card-id]
                                                 :duration      "long"
                                                 :async         false})
          id (or (:id body) (get-in body [:result :id]))]
      (cond
        error?                         (result/err :belt/report-failed {:card-id card-id :text text})
        (and (string? id) (not (str/blank? id))) (result/ok {:memory-id id})
        (:queued body)                 (result/ok {:memory-id nil :queued-task (:task-id body)})
        :else                          (result/err :belt/report-failed {:card-id card-id :text text})))))

(defn host-board
  "A HostBoard over the host :tools/invoke fn (fn [tool-name args]) and a JSON reader."
  [invoke read-json]
  (->HostBoard {:invoke invoke :read-json read-json}))

;; =============================================================================
;; In-memory board (test double)
;; =============================================================================

(defrecord MemoryBoard [state]
  IBoard
  (card [_ card-id] (get-in @state [:cards card-id]))
  (move! [_ card-id status]
    (if (get-in @state [:cards card-id])
      (do (swap! state assoc-in [:cards card-id :status] status)
          (swap! state update :moves (fnil conj []) [card-id status])
          (result/ok {:id card-id :status status}))
      (result/err :belt/move-failed {:card-id card-id :status status :text "no such card"})))
  (attach-report! [_ card-id report]
    (let [id (str "mem-" (count (:reports @state)))]
      (swap! state update :reports (fnil conj []) (assoc report :card-id card-id :memory-id id))
      (result/ok {:memory-id id}))))

(defn memory-board
  "A MemoryBoard seeded with `cards` {id card-map}."
  [cards]
  (->MemoryBoard (atom {:cards cards :moves [] :reports []})))
