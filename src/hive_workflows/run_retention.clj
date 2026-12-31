(ns hive-workflows.run-retention
  "Retention for persisted workflow runs: which finished runs to drop, by age
   and by count. Only a finished run is ever a candidate; a :running run (or any
   run the caller names as live) is never deleted. The clock is a parameter, so
   the policy is a pure function of the listed runs and `now-ms`."
  (:require [hive-di.core :refer [defconfig env]]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-spi.workflow.engine :as eng]
            [hive-workflows.run-store :as run-store]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defconfig RunRetentionConfig
  :max-age-days (env "HIVE_WORKFLOW_RUN_MAX_AGE_DAYS"
                     :default 30
                     :type :int
                     :doc "Finished runs older than this many days are pruned. 0 disables the age rule. config.edn [:workflows :run-retention :max-age-days] wins.")
  :max-count (env "HIVE_WORKFLOW_RUN_MAX_COUNT"
                  :default 1000
                  :type :int
                  :doc "At most this many finished runs are kept, newest first. 0 disables the count rule. config.edn [:workflows :run-retention :max-count] wins."))

(def finished-statuses
  "Run statuses that are terminal. Anything else is treated as active."
  #{:completed :failed :cancelled :interrupted})

(def ^:private day-ms (* 24 60 60 1000))

(defn- finished-at [run]
  (some run [:completed-at :interrupted-at :updated-at :started-at]))

(defn select-prunable
  "Workflow-ids to delete from `runs` under `policy` {:max-age-days :max-count}
   at `now-ms`. Runs whose id is in `live` are never selected. A finished run
   with no timestamp is never aged out; under the count rule it ranks oldest."
  [runs {:keys [max-age-days max-count]} now-ms live]
  (let [done    (->> runs
                     (filter #(contains? finished-statuses (:status %)))
                     (remove #(contains? live (:workflow-id %)))
                     (sort-by (fn [run] [(- (or (finished-at run) 0)) (str (:workflow-id run))])))
        too-old (when (pos? (or max-age-days 0))
                  (let [cutoff (- now-ms (* max-age-days day-ms))]
                    (filter #(some-> (finished-at %) (< cutoff)) done)))
        surplus (when (pos? (or max-count 0)) (drop max-count done))]
    (vec (distinct (map :workflow-id (concat too-old surplus))))))

(defn prune!
  "Delete the finished runs `policy` selects from `store` at `now-ms`, skipping
   `live` ids. Returns {:pruned [id ...] :failed [id ...]}, with
   :reason :run-store/no-delete when the store cannot delete."
  ([store policy now-ms] (prune! store policy now-ms #{}))
  ([store policy now-ms live]
   (if-not (satisfies? run-store/IRunDeletion store)
     {:pruned [] :failed [] :reason :run-store/no-delete}
     (let [ids  (select-prunable (rescue [] (eng/list-workflows store {})) policy now-ms live)
           gone (group-by #(true? (rescue false (run-store/delete-state store %))) ids)]
       {:pruned (vec (get gone true)) :failed (vec (get gone false))}))))

(defn prune-engine-runs!
  "Prune the run store behind `engine` (a CombinatorWorkflowEngine) under
   `policy` at `now-ms`. Every run this engine holds in process counts as live
   and is skipped, whatever its persisted status says."
  [engine policy now-ms]
  (if-let [store (some-> (:store engine) deref)]
    (prune! store policy now-ms (set (keys (some-> (:runs engine) deref))))
    {:pruned [] :failed [] :reason :run-store/absent}))

(defn resolve-policy
  "The retention policy: `overrides` (the operator's config.edn map) > env >
   defaults. An invalid or negative value falls back to the defaults whole, so
   a typo neither disables retention silently nor prunes with a garbage bound."
  ([overrides] (resolve-policy overrides {}))
  ([overrides opts]
   (let [res    (resolve-RunRetentionConfig (or overrides {}) opts)
         bound? #(and (int? %) (not (neg? %)))]
     (if (and (r/ok? res) (every? bound? (vals (:ok res))))
       (:ok res)
       (:ok (resolve-RunRetentionConfig {} {:env-fn (constantly nil)}))))))
