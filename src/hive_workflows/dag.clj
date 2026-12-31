(ns hive-workflows.dag
  "Kahn topological wave-grouping over a :depends-on step DAG — the shared
   plan-ordering primitive reused by the Plan-EDN compiler (frontend.plan) and
   the plan soundness checker (verify.soundness). Pure leaf; no deps.")

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- known-deps [id->step step]
  (into [] (filter id->step) (:depends-on step)))

(defn kahn-waves
  "Group `steps` into dependency waves (Kahn). Returns a vector of vectors of
   step maps; wave 0 has no in-plan deps. Throws ex-info {:error :graph/cycle}
   on a cycle. Dangling :depends-on ids (not a step) are ignored for ordering."
  [steps]
  (let [id->step (into {} (map (juxt :id identity)) steps)]
    (loop [pending (mapv :id steps), done #{}, waves []]
      (if (empty? pending)
        waves
        (let [ready (filterv (fn [id] (every? done (known-deps id->step (id->step id)))) pending)]
          (if (empty? ready)
            (throw (ex-info "plan dependency cycle" {:error :graph/cycle :pending (vec pending)}))
            (recur (vec (remove (set ready) pending))
                   (into done ready)
                   (conj waves (mapv id->step ready)))))))))
