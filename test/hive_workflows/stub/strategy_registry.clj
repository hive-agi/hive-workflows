(ns hive-workflows.stub.strategy-registry
  "An in-memory, owner-scoped method strategy registry for tests. `make`
   answers the port map hive-workflows.strategy-registry/*registry* takes, plus
   the two writes the host registry offers. Held to the host's contract by
   hive-workflows.strategy-registry-contract-test.")

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- register [state owner method entry]
  (let [existing (get-in state [:by-id method])]
    (cond
      (nil? existing)
      [:ok (-> state
               (assoc-in [:by-id method] (assoc entry :owner owner))
               (update-in [:by-owner owner] (fnil conj #{}) method))]

      (= owner (:owner existing))
      [:replaced (assoc-in state [:by-id method] (assoc entry :owner owner))]

      :else
      [:conflict state])))

(defn- deregister [state owner]
  (let [ids (get-in state [:by-owner owner] #{})]
    [ids (-> state
             (update :by-id #(apply dissoc % ids))
             (update :by-owner dissoc owner))]))

(defn- transact!
  "Apply `f` (state -> [answer state']) to `state` and return the answer."
  [state f]
  (let [answer (volatile! nil)]
    (swap! state (fn [s] (let [[a s'] (f s)] (vreset! answer a) s')))
    @answer))

(defn make
  "A fresh, empty registry:
     :register!            (fn [owner method entry]) -> :ok | :replaced | :conflict
     :deregister-by-owner! (fn [owner]) -> the set of methods removed
     :lookup               (fn [method]) -> entry with :owner, or nil
     :all-methods          (fn []) -> sorted vector of method keys"
  []
  (let [state (atom {:by-id {} :by-owner {}})]
    {:register!            (fn [owner method entry]
                             (transact! state #(register % owner method entry)))
     :deregister-by-owner! (fn [owner] (transact! state #(deregister % owner)))
     :lookup               (fn [method] (get-in @state [:by-id method]))
     :all-methods          (fn [] (vec (sort (keys (:by-id @state)))))}))
