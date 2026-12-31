(ns hive-workflows.vocab.federation
  "HWF2-M3 read-facade: list/describe over the five OCP homes
   (hive-workflows.vocab.home) plus the describe-catalog."
  (:require [hive-workflows.vocab :as vocab]
            [hive-workflows.vocab.home :as home]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; Read-facade — one row per verb, unioning live homes + the describe-catalog
;;; ===========================================================================

(defn- sorted-ids [ids] (vec (sort (or ids #{}))))

(defn home-verbs
  "Map of home-tag -> sorted vector of the ids currently live in that home."
  []
  (update-vals home/homes (fn [h] (sorted-ids (home/live-verb-ids h)))))

(defn- homes-by-verb
  "Invert a home->ids map into id -> #{home-tag ...}."
  [home->ids]
  (reduce (fn [acc [home id]] (update acc id (fnil conj #{}) home))
          {}
          (for [[home ids] home->ids, id ids] [home id])))

(defn- verb-summary
  "One unified listing row for `id`: which homes it lives in and, when authored
   through vocab, its tags, describability, and effect ontology."
  [homes id]
  (let [spec (vocab/lookup id)]
    {:id         id
     :homes      (get homes id #{})
     :described? (some? spec)
     :tags       (:tags spec #{})
     :ontology   (when spec (vocab/verb-ontology spec))}))

(defn list-verbs
  "Unified verb listing: one summary row per id, unioning every live home with
   the describe-catalog, sorted by id."
  []
  (let [homes    (homes-by-verb (home-verbs))
        authored (map :id (vocab/all-specs))
        all-ids  (into (set (keys homes)) authored)]
    (->> all-ids
         (map (fn [id] (verb-summary homes id)))
         (sort-by (comp str :id))
         vec)))

(defn describe-verb
  "Full introspection map for `id` from the describe-catalog (IIntrospectable),
   or a minimal home-only stub for an id that lives in a live home but was not
   authored through vocab. nil if unknown everywhere."
  [id]
  (or (vocab/describe-verb id)
      (when-let [homes (get (homes-by-verb (home-verbs)) id)]
        {:id id :homes homes :described? false})))
