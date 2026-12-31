(ns hive-workflows.planner.naive
  "NaivePlanner — the IGoalPlanner DefaultAdapter: a pure, deterministic STRIPS
   backward-regression planner (deps only hive-spi + hive-dsl).

   `plan-goal*` (and the NaivePlanner record) fold the open subgoals (:goal minus
   :init) back through a verb effect-ontology `verb-index`
   (verb-id -> {:requires :provides :deletes :cost}): for each still-open fact it
   selects — cost-first, then lexically — a verb whose :provides holds the fact
   and whose :deletes does not, then regresses that verb's :requires. Providers
   are DEDUPED per fact, so a diamond collapses to one producing step feeding
   several dependents and independent subgoals parallelize under kahn-waves.
   Each emitted step's :depends-on names the producer step of each of its
   preconditions. Search is iterative-deepening bounded by GoalSpec :max-depth;
   the shallowest plan wins and its :cost is the sum of the distinct chosen
   verbs' :cost.

   Emitted step = {:id verb-id :verb verb-id :depends-on [producer-verb-id ...]}
   (an open PlanStep; :verb is the ontology id the G2 checker reads by default).
   Result (hive-dsl.result; total — never throws):
     ok  GoalPlan {:steps [...] :proof {step-id -> Fact} :cost nat-int}
     err :goal/no-plan {:unsatisfiable [Fact ...]}  — the blocked-fact chain,
         goal-ward first (the fact nobody provides, or the frontier a chain
         deeper than :max-depth could not reach).

   Identical input yields an identical plan.

   NOT delete-threat resolving: verb selection only rejects a verb whose
   :deletes holds the fact it would provide. A chosen verb may still delete a
   fact that a LATER wave requires, so an ok output is NOT guaranteed to pass
   hive-workflows.verify.soundness/check-soundness when the verb-index carries
   :deletes. Callers must gate the emitted plan (see
   hive-workflows.frontend.goal/compile-goal, which validates with soundness on)."
  (:require [hive-dsl.result :as r]
            [hive-contracts.workflow.planner :as planner]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; Deterministic ordering — facts / verb-ids may mix scalar types, so a raw
;;; `compare` can throw; a canonical print string totally + safely orders them.
;;; ===========================================================================

(defn- order-key [x] (pr-str x))

;;; ===========================================================================
;;; Verb effect-ontology projection
;;; ===========================================================================

(defn- normalize-onto
  "Canonicalise a verb-index ontology entry to fact-sets + cost, filling the G1
   defaults (#{} fact-sets, cost 1)."
  [onto]
  {:requires (set (:requires onto))
   :provides (set (:provides onto))
   :deletes  (set (:deletes onto))
   :cost     (or (:cost onto) 1)})

(defn- normalized-index
  "verb-id -> normalized ontology, over the whole verb-index map."
  [verb-index]
  (into {} (map (fn [[vid onto]] [vid (normalize-onto onto)])) verb-index))

(defn- provider-index
  "fact -> vector of verb-ids that ESTABLISH it (fact in :provides and not in
   :deletes), ordered by [cost order-key] — cost-first, lexical tie-break."
  [nidx]
  (let [raw (reduce-kv
             (fn [idx vid {:keys [provides deletes]}]
               (reduce (fn [idx f]
                         (if (contains? deletes f)
                           idx
                           (update idx f (fnil conj #{}) vid)))
                       idx provides))
             {} nidx)]
    (into {}
          (map (fn [[f vids]]
                 [f (vec (sort-by (fn [vid] [(:cost (nidx vid)) (order-key vid)]) vids))]))
          raw)))

;;; ===========================================================================
;;; Backward regression — establish an open fact by selecting + regressing a
;;; provider verb. DEDUPE providers via `chosen` (fact -> producer verb-id,
;;; recorded on success only, so the producer graph is a DAG by completion
;;; order); `active` guards the recursion stack against provider cycles;
;;; `budget` is the remaining chain depth (the iterative-deepening bound).
;;; ===========================================================================

(defn- record-provides
  "Record `vid` as the producer of each fact it provides that has no producer
   yet (keep the FIRST producer — consumers' :depends-on point at it)."
  [chosen vid provides]
  (reduce (fn [c f] (if (contains? c f) c (assoc c f vid))) chosen provides))

(defn- best-fail
  "Pick the most actionable child failure (an unprovidable leaf over a depth
   cutoff, then lexically) and extend its blocked chain with `fact`."
  [fact fails]
  (let [{:keys [reason chain]}
        (first (sort-by (fn [{:keys [reason chain]}]
                          [(if (= reason :unprovidable) 0 1) (order-key chain)])
                        fails))]
    {:fact fact :reason reason :chain (vec (cons fact chain))}))

(declare establish-all)

(defn- establish
  "Establish `fact`. -> {:ok chosen'} | {:fail {:fact :reason :chain}}."
  [nidx pidx init fact chosen active budget]
  (cond
    (contains? init fact)   {:ok chosen}
    (contains? chosen fact) {:ok chosen}
    (< budget 1)            {:fail {:fact fact :reason :depth :chain [fact]}}
    :else
    (let [providers (get pidx fact)
          cands     (remove active providers)]
      (if (empty? cands)
        {:fail {:fact fact
                :reason (if (seq providers) :depth :unprovidable)
                :chain  [fact]}}
        (loop [[vid & more] cands, fails []]
          (if (nil? vid)
            {:fail (best-fail fact fails)}
            (let [reqs (sort-by order-key (:requires (nidx vid)))
                  res  (establish-all nidx pidx init reqs chosen (conj active vid) (dec budget))]
              (if-let [chosen' (:ok res)]
                {:ok (record-provides chosen' vid (:provides (nidx vid)))}
                (recur more (conj fails (:fail res)))))))))))

(defn- establish-all
  "Fold `establish` across `facts`, threading `chosen`; short-circuit on the
   first failure."
  [nidx pidx init facts chosen active budget]
  (reduce (fn [acc f]
            (let [res (establish nidx pidx init f (:ok acc) active budget)]
              (if (:ok res) res (reduced res))))
          {:ok chosen} facts))

;;; ===========================================================================
;;; Plan assembly
;;; ===========================================================================

(defn- build-plan
  "chosen (fact -> producer verb-id) -> GoalPlan {:steps :proof :cost}. Each
   step's :depends-on = the distinct producer verbs of its non-init :requires."
  [nidx init chosen]
  (let [verbs       (vec (sort-by order-key (distinct (vals chosen))))
        provided-by (reduce-kv (fn [m f vid] (update m vid (fnil conj []) f)) {} chosen)
        producers   (fn [vid]
                      (->> (:requires (nidx vid))
                           (remove init)
                           (keep chosen)
                           distinct
                           (sort-by order-key)
                           vec))
        steps (mapv (fn [vid] {:id vid :verb vid :depends-on (producers vid)}) verbs)
        proof (into {} (map (fn [vid] [vid (first (sort-by order-key (provided-by vid)))])) verbs)
        cost  (reduce + 0 (map #(:cost (nidx %)) verbs))]
    {:steps steps :proof proof :cost cost}))

;;; ===========================================================================
;;; IGoalPlanner
;;; ===========================================================================

(defn plan-goal*
  "Pure IGoalPlanner core: GoalSpec x verb-index x opts -> Result
   (GoalPlan ok | :goal/no-plan err). Total — never throws. `opts` is reserved."
  [goal-spec verb-index _opts]
  (let [spec (planner/coerce-goal-spec goal-spec)
        goal (set (:goal spec))
        init (set (:init spec))
        maxd (:max-depth spec)
        nidx (normalized-index verb-index)
        pidx (provider-index nidx)
        open (vec (sort-by order-key (remove init goal)))]
    (loop [d 1, last-fail nil]
      (if (> d maxd)
        (planner/no-plan (or (:chain last-fail) open))
        (let [res (establish-all nidx pidx init open {} #{} d)]
          (if-let [chosen (:ok res)]
            (r/ok (build-plan nidx init chosen))
            (recur (inc d) (:fail res))))))))

(defrecord NaivePlanner []
  planner/IGoalPlanner
  (plan-goal [_ goal-spec verb-index opts]
    (plan-goal* goal-spec verb-index opts)))

(defn naive-planner
  "Construct the NaivePlanner DefaultAdapter — a pure, stateless IGoalPlanner."
  []
  (->NaivePlanner))

(def default-planner
  "A shared stateless NaivePlanner instance (the DIP default for the goal
   front-end to inject)."
  (->NaivePlanner))
