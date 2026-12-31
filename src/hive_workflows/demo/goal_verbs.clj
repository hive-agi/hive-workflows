(ns hive-workflows.demo.goal-verbs
  "Demo verb pack for goal-directed workflow synthesis: four ontology'd
   propositional verbs whose STRIPS effects chain into a scan -> test -> commit
   pipeline alongside an independent notify.

   Public surface (contract):
     verbs       - vector of VerbSpec (hive-workflows.vocab/verb-spec) carrying
                   the effect ontology plus a pure fact-flipping :handler.
     verb-index  - verb-id -> {:requires :provides :deletes :cost}; the
                   projection a goal planner and the soundness checker consume.
     handlers    - verb-id -> (FactSet -> FactSet) pure world transition
                   (union :provides, minus :deletes).
     goal-spec   - the canonical demo GoalSpec {:goal FactSet :init FactSet}.
     simulate    - (init verb-order) -> FactSet; fold handlers in order.
     fake-dispatch - (world recorded) -> a :dispatch-method fn for ev/run.

   Load-pure: builds records and maps only; registers nothing in any shared
   catalog, so it is safe to load in any JVM including a live nREPL. Facts are
   qualified-keyword-headed ground tuples (hive-contracts.workflow.facts/Fact). See
   hive-workflows.vocab for the VerbSpec ontology contract."
  (:require [clojure.set :as set]
            [hive-dsl.result :as r]
            [hive-workflows.vocab :as vocab]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; Facts — propositional ground tuples (qualified-keyword-headed)
;;; ===========================================================================

(def scanned     "carto scan completed"  [:carto/scanned])
(def tests-green "test suite passed"      [:tests/green])
(def committed   "work committed"         [:work/committed])
(def notified    "human notified"         [:human/notified])

;;; ===========================================================================
;;; Pure world transitions
;;; ===========================================================================

(defn- flip
  "World-state transition for an effect ontology: FactSet -> FactSet, adding
   :provides and removing :deletes."
  [{:keys [provides deletes]}]
  (fn [facts] (set/difference (set/union (set facts) (set provides)) (set deletes))))

(defn- fact-handler
  "VerbSpec :handler as a pure fake (fn [ctx args] -> Result): flips the ctx's
   :facts FactSet by `ontology`, wrapped in a hive-dsl ok Result."
  [ontology]
  (let [f (flip ontology)]
    (fn [ctx _args] (r/ok (update (or ctx {}) :facts f)))))

;;; ===========================================================================
;;; The verb pack
;;; ===========================================================================

(defn- demo-verb [{:keys [id] :as m}]
  (vocab/verb-spec (assoc m :tags [:demo] :handler (fact-handler m)
                          :doc (str "demo verb " id))))

(def verbs
  "The four demo VerbSpecs (scan, test, commit, notify)."
  [(demo-verb {:id :demo/scan   :provides #{scanned}})
   (demo-verb {:id :demo/test   :requires #{scanned}     :provides #{tests-green}})
   (demo-verb {:id :demo/commit :requires #{tests-green} :provides #{committed}})
   (demo-verb {:id :demo/notify :provides #{notified}})])

(def verb-index
  "verb-id -> effect ontology {:requires :provides :deletes :cost}. The
   verb-index a planner and the soundness checker consume."
  (into {} (map (juxt :id vocab/verb-ontology)) verbs))

(def handlers
  "verb-id -> (FactSet -> FactSet) pure world transition."
  (into {} (map (fn [[vid onto]] [vid (flip onto)])) verb-index))

(def goal-spec
  "Canonical demo GoalSpec: reach committed work AND a notified human from an
   empty world. The planner emits scan -> test -> commit plus an independent
   notify (notify shares the first dependency wave with scan)."
  {:goal #{committed notified} :init #{}})

;;; ===========================================================================
;;; Fake execution harness (pure)
;;; ===========================================================================

(defn simulate
  "Fold the pack handlers over `init` FactSet, applying each verb-id in
   `verb-order`; returns the resulting FactSet. Unknown ids are identity."
  [init verb-order]
  (reduce (fn [facts vid] ((get handlers vid identity) facts)) (set init) verb-order))

(defn fake-dispatch
  "Build a :dispatch-method (fn [verb args ctx] -> Result) for
   hive-workflows.algebra.eval/run. Reads the ontology verb-id from
   (:step/id args), appends it to `recorded`, flips `world` (an atom holding a
   FactSet) by that verb's pack handler, and returns (r/ok {:ran verb-id})."
  [world recorded]
  (fn [_verb args _ctx]
    (let [vid (:step/id args)]
      (swap! recorded conj vid)
      (swap! world (get handlers vid identity))
      (r/ok {:ran vid}))))
