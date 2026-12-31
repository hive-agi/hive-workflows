(ns hive-workflows.vocab
  "HWF2-M3 effect-vocabulary authoring facade. `register-verb!` places a
   self-describing VerbSpec into the OCP home(s) its :tags select
   (hive-workflows.vocab.home). Verb ids must be namespaced. The describe-catalog
   backs introspection; VerbSpec, verb-spec, and the register/unregister surface
   live here."
  (:require [hive-dsl.result :as result]
            [hive-contracts.workflow.ports :as ports]
            [hive-workflows.vocab.home :as home]
            [hive-contracts.workflow.facts :as facts]
            [malli.core :as m]
            [malli.error :as me]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; VerbSpec — self-describing verb (IEffectHandler + IIntrospectable)
;;; ===========================================================================

(defn schema-violation
  "Result error when `schema` (a verb's :schema) is present but is not a valid
   malli schema, nil otherwise. A nil schema means \"args unchecked\" and is
   always accepted. Pure."
  [id schema]
  (when (some? schema)
    (when-let [failure (try (m/schema schema) nil
                            (catch Exception e (or (ex-message e) (str e))))]
      (result/err :vocab/invalid-schema
                  {:id id :schema schema :reason failure}))))

(defn args-violation
  "Result error when `args` do not conform to `schema`, nil when they do or
   when `schema` is nil. The dispatch-side half of argv-schema enforcement: a
   VerbSpec refuses to run its handler on args its own schema rejects. Pure."
  [id schema args]
  (when (and (some? schema) (not (m/validate schema args)))
    (result/err :vocab/invalid-args
                {:id id :args args
                 :errors (me/humanize (m/explain schema args))})))

(defrecord VerbSpec [id tags handler schema doc examples home-opts
                     requires provides deletes cost]
  ports/IEffectHandler
  (verb-id       [_] id)
  (verb-tags     [_] tags)
  (handle-effect [_ ctx args] (or (args-violation id schema args) (handler ctx args)))
  (argv-schema   [_] schema)

  ports/IIntrospectable
  (describe [_]
    {:id       id
     :title    (name id)
     :doc      doc
     :tags     tags
     :inputs   (when schema [{:name :args :schema schema}])
     :examples (vec examples)
     :ontology {:requires requires :provides provides
                :deletes  deletes  :cost     cost}}))

(defn verb-spec
  "Build a VerbSpec from a map. Required: :id (namespaced keyword), :tags (coll
   of routing-tags), :handler (fn [ctx args] -> Result|value). Optional:
   :schema (malli args schema), :doc, :examples, :home-opts (home-specific
   registration payload — e.g. {:scope :step} for :plan-field).

   Effect ontology (optional, STRIPS-style; drives goal-directed planning —
   an empty ontology = an opaque, non-plannable verb): :requires / :provides /
   :deletes are FactSets (see hive-contracts.workflow.facts), :cost a positive int.
   Defaults: #{} #{} #{} 1."
  [{:keys [id tags handler schema doc examples home-opts
           requires provides deletes cost]}]
  (->VerbSpec id
              (set tags)
              (or handler (fn [_ctx _args] nil))
              schema
              (or doc "")
              (or examples [])
              (or home-opts {})
              (set requires)
              (set provides)
              (set deletes)
              (or cost 1)))

;;; ===========================================================================
;;; describe-catalog — metadata sidecar (introspection only, NOT dispatch)
;;; ===========================================================================

(defonce ^:private catalog (atom {}))

(defn lookup
  "Return the VerbSpec registered under `id`, or nil."
  [id]
  (get @catalog id))

(defn all-specs
  "Every VerbSpec in the describe-catalog, sorted by id."
  []
  (->> @catalog vals (sort-by :id) vec))

(defn describe-verb
  "Introspection map for `id` (via IIntrospectable), or nil if unknown."
  [id]
  (some-> (lookup id) ports/describe))

(defn verb-ontology
  "The effect ontology {:requires :provides :deletes :cost} of `spec-or-id`
   (a VerbSpec, or a verb id resolved through the describe-catalog), or nil when
   the id is unknown. This is the verb-index projection a plan soundness checker
   or goal planner consumes."
  [spec-or-id]
  (when-let [spec (if (instance? VerbSpec spec-or-id) spec-or-id (lookup spec-or-id))]
    {:requires (:requires spec) :provides (:provides spec)
     :deletes  (:deletes spec)  :cost     (:cost spec)}))

(defn reset-catalog!
  "Clear the describe-catalog. Test-only — does NOT unregister from live homes."
  []
  (reset! catalog {}))

;;; ===========================================================================
;;; Guards
;;; ===========================================================================

(defn- namespaced-verb? [id]
  (and (keyword? id) (some? (namespace id))))

;;; ===========================================================================
;;; register-verb! — coerce, validate, route
;;; ===========================================================================

(defn- as-verb-spec
  "Coerce a plain spec map into a VerbSpec; pass a VerbSpec through unchanged."
  [spec]
  (if (instance? VerbSpec spec) spec (verb-spec spec)))

(defn- validation-error
  "Fail-loud Result error for a spec that must not route, or nil when it may."
  [{:keys [id tags]}]
  (let [unknown-tags (remove home/routing-tags tags)]
    (cond
      (not (namespaced-verb? id))
      (result/err :vocab/unnamespaced-verb
                  {:id id :reason "verb id must be a namespaced keyword"})

      (empty? tags)
      (result/err :vocab/no-tags {:id id :routing-tags home/routing-tags})

      (seq unknown-tags)
      (result/err :vocab/unknown-tags
                  {:id id :unknown (vec unknown-tags) :routing-tags home/routing-tags}))))

(defn- route-into-homes!
  "Route `spec` into every OCP home its tags select; return {tag outcome}."
  [owner spec]
  (into {}
        (map (fn [tag] [tag (home/admit-verb! (home/homes tag) owner spec)]))
        (ports/verb-tags spec)))

(defn- ontology-error
  "Fail-loud Result error when `spec`'s effect ontology is malformed, or — when
   `strict?` — references a fact predicate absent from the fact vocabulary; nil
   when the ontology is acceptable. A non-positive :cost -> :vocab/invalid-cost;
   a non-Fact in :requires/:provides/:deletes -> :vocab/invalid-fact; an
   unregistered fact predicate under strict mode -> :vocab/unknown-fact."
  [{:keys [id requires provides deletes cost]} strict?]
  (let [all (into #{} cat [requires provides deletes])
        bad (remove facts/fact? all)]
    (cond
      (not (pos-int? cost))
      (result/err :vocab/invalid-cost
                  {:id id :cost cost
                   :reason "verb :cost must be a positive integer"})

      (seq bad)
      (result/err :vocab/invalid-fact
                  {:id id :invalid (vec bad)
                   :explanation (facts/explain-fact-set all)
                   :reason "verb ontology facts must conform to the Fact schema"})

      strict?
      (let [unknown (into #{} (comp (map first) (remove facts/known-fact?)) all)]
        (when (seq unknown)
          (result/err :vocab/unknown-fact
                      {:id id :unknown (vec (sort unknown))
                       :reason "fact predicate not in the vocabulary; register-fact! it or pass :strict-facts? false"}))))))

(defn register-verb!
  "Register a VerbSpec (or a plain spec map, coerced via `verb-spec`) into every
   home its :tags select. `opts` may carry :owner (default :wf/vocab) and
   :strict-facts? (default true).

   The effect ontology is validated: every fact in :requires/:provides/:deletes
   must conform to the Fact schema and, under strict mode, its predicate must be
   registered in the fact vocabulary. Pass :strict-facts? false to opt out of the
   vocabulary-membership check (bootstrap). An empty ontology is always accepted
   (opaque verb — author/run-able, not plannable).

   Returns a hive-dsl Result. ok: {:id <verb-id> :routed {<tag> <outcome> ...}}.
   err: :vocab/unnamespaced-verb, :vocab/no-tags, :vocab/unknown-tags,
   :vocab/invalid-cost, :vocab/invalid-fact, or :vocab/unknown-fact.

   The argv :schema, when present, must be a valid malli schema
   (:vocab/invalid-schema otherwise, checked before any home is touched), and
   the registered VerbSpec enforces it at dispatch: handle-effect answers
   :vocab/invalid-args without calling the handler when args do not conform."
  ([spec] (register-verb! spec {}))
  ([spec {:keys [owner strict-facts?] :or {owner :wf/vocab strict-facts? true}}]
   (let [spec (as-verb-spec spec)]
     (or (validation-error spec)
         (schema-violation (:id spec) (:schema spec))
         (ontology-error spec strict-facts?)
         (let [routed (route-into-homes! owner spec)]
           (swap! catalog assoc (:id spec) spec)
           (result/ok {:id (:id spec) :routed routed}))))))

(defn unregister-verb!
  "Retract `id` from every home + the describe-catalog. Returns a hive-dsl
   Result; per-home outcome is a boolean or :owner-scoped."
  [id]
  (let [retracted (update-vals home/homes (fn [h] (home/retract-verb! h id)))]
    (swap! catalog dissoc id)
    (result/ok {:id id :retracted retracted})))