(ns hive-workflows.verify.soundness
  "Plan soundness checker — a pure verification kernel over Plan-EDN.

   Given a plan's `steps`, an `init` FactSet, and a `verb-index`
   (verb-id -> effect ontology {:requires :provides :deletes :cost}; a plain map
   for tests, or hive-workflows.vocab/verb-ontology against the live federation),
   `check-soundness` folds the Kahn dependency waves and verifies that every
   step's :requires holds in the world state BEFORE its wave. Parallel-wave
   semantics: facts a step's OWN wave provides do NOT satisfy that step's
   preconditions (same-wave providers are concurrent, not ordered-before).

   State transition per wave: state' = (state UNION (union provides)) MINUS
   (union deletes) — union first, then delete (a fact both provided and deleted
   in one wave is absent afterward).

   A step's ontology verb-id is read by opts :verb-fn (default :verb). A step
   whose verb-index lookup yields nil is OPAQUE; opts :opaque policy is :skip
   (default — the step contributes no facts and its preconditions are unchecked)
   or :reject.

   Railway result (hive-dsl.result), total — never throws:
     ok  {:sound true :fact-trace [WaveTrace ...]}
     err :plan/unsound     {:step-id :missing #{Fact} :wave-idx}  precondition unmet
     err :plan/opaque-verb {:step-id :verb :wave-idx}             opaque verb, :reject
     err :plan/cyclic      {:pending [step-id ...]}               cyclic :depends-on"
  (:require [clojure.set :as set]
            [hive-dsl.result :as r]
            [hive-contracts.workflow.facts :as facts]
            [hive-workflows.dag :as dag]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; Value-objects (malli) — the checker's report shapes
;;; ===========================================================================

(def StepId
  "A plan step identifier."
  [:or :keyword :string :int])

(def WaveTrace
  "Per-wave fact-flow record: the world state entering the wave, the facts the
   wave's steps collectively provide/delete, and the state it produces."
  [:map {:closed true}
   [:wave-idx nat-int?]
   [:step-ids [:vector StepId]]
   [:state-before facts/FactSet]
   [:provides facts/FactSet]
   [:deletes facts/FactSet]
   [:state-after facts/FactSet]])

(def SoundnessReport
  "ok payload of a sound plan; :fact-trace is the per-wave proof."
  [:map {:closed true}
   [:sound [:= true]]
   [:fact-trace [:vector WaveTrace]]])

(def UnsoundError
  "err data for :plan/unsound — the first step whose preconditions are unmet."
  [:map {:closed true}
   [:step-id StepId]
   [:missing facts/FactSet]
   [:wave-idx nat-int?]])

;;; ===========================================================================
;;; Checker
;;; ===========================================================================

(def ^:private default-opts {:opaque :skip :verb-fn :verb})

(defn- resolve-step
  "Project `step` to {:id :requires :provides :deletes :opaque?} via `verb-index`
   (verb-id read by `verb-fn`). nil ontology -> opaque (empty fact-sets)."
  [verb-index verb-fn step]
  (let [sid  (:id step)
        vid  (verb-fn step)
        onto (when (and verb-index vid) (verb-index vid))]
    (if onto
      {:id sid :opaque? false
       :requires (set (:requires onto)) :provides (set (:provides onto))
       :deletes  (set (:deletes onto))}
      {:id sid :verb vid :opaque? true
       :requires #{} :provides #{} :deletes #{}})))

(defn- check-wave
  "state (FactSet before the wave) + resolved steps -> {:state' :entry}, or a
   railway err (:plan/opaque-verb | :plan/unsound)."
  [opaque wave-idx state resolved]
  (if-let [op (and (= opaque :reject) (first (filter :opaque? resolved)))]
    (r/err :plan/opaque-verb {:step-id (:id op) :verb (:verb op) :wave-idx wave-idx})
    (if-let [bad (first (remove #(set/subset? (:requires %) state) resolved))]
      (r/err :plan/unsound {:step-id  (:id bad)
                            :missing  (set/difference (:requires bad) state)
                            :wave-idx wave-idx})
      (let [provides (reduce set/union #{} (map :provides resolved))
            deletes  (reduce set/union #{} (map :deletes resolved))
            state'   (set/difference (set/union state provides) deletes)]
        {:state' state'
         :entry  {:wave-idx wave-idx :step-ids (mapv :id resolved)
                  :state-before state :provides provides :deletes deletes
                  :state-after state'}}))))

(defn check-soundness
  "Verify Plan-EDN `steps` against `init` FactSet and `verb-index`
   (verb-id -> ontology, or nil = opaque). opts: {:opaque :skip|:reject
   (default :skip) :verb-fn (step -> verb-id, default :verb)}.

   Returns a hive-dsl Result (never throws): ok {:sound true :fact-trace [...]}
   or err :plan/unsound | :plan/opaque-verb | :plan/cyclic. See ns docstring."
  ([steps init verb-index] (check-soundness steps init verb-index nil))
  ([steps init verb-index opts]
   (let [{:keys [opaque verb-fn]} (merge default-opts opts)]
     (try
       (let [waves (dag/kahn-waves steps)]
         (loop [i 0, state (set init), trace []]
           (if (>= i (count waves))
             (r/ok {:sound true :fact-trace trace})
             (let [resolved (mapv #(resolve-step verb-index verb-fn %) (nth waves i))
                   res      (check-wave opaque i state resolved)]
               (if (r/err? res)
                 res
                 (recur (inc i) (:state' res) (conj trace (:entry res))))))))
       (catch clojure.lang.ExceptionInfo e
         (if (= :graph/cycle (:error (ex-data e)))
           (r/err :plan/cyclic {:pending (:pending (ex-data e))})
           (throw e)))))))
