(ns hive-workflows.vocab.home
  "The OCP homes a verb routes into: the IVerbHome protocol, one record per home
   (fx / method / plan-field / saa-port / forge-ext), the `homes` registry keyed
   by tag, and the derived `routing-tags`."
  (:require [hive-dsl.result :as result :refer [rescue]]
            [hive-contracts.workflow.ports :as ports]
            [hive-spi.workflow.strategy :as strategy]
            [hive.events.fx :as fx]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; IVerbHome — the routing seam
;;; ===========================================================================

(defprotocol IVerbHome
  "One OCP registry a verb can be routed into."
  (home-tag [this]
    "The routing tag (keyword) this home answers to.")
  (admit-verb! [this owner spec]
    "Register `spec` (a hive-spi IEffectHandler) into the backing registry under
     `owner`. Returns an outcome keyword — :ok | :replaced | :conflict |
     :home-absent | :ignored. Never throws.")
  (live-verb-ids [this]
    "The set of ids currently live in the backing registry (#{} when absent).")
  (retract-verb! [this id]
    "Best-effort removal of `id`. Returns a boolean, or :owner-scoped for a home
     that only deregisters by owner."))

;;; ===========================================================================
;;; DIP + adapter helpers
;;; ===========================================================================

(defn- resolve-fn
  "Lazily resolve a fully-qualified symbol, nil when its home ns is absent."
  [sym]
  (rescue nil (requiring-resolve sym)))

(defn- resolve-call
  "Invoke a fully-qualified fn if its home ns is present; nil otherwise."
  [sym & args]
  (when-let [f (resolve-fn sym)] (rescue nil (apply f args))))

(defn- ->result
  "Coerce a handler return into a hive-dsl Result (idempotent on Results)."
  [r]
  (if (or (result/ok? r) (result/err? r)) r (result/ok r)))

(defn- ctxless-handler
  "Adapt a verb (IEffectHandler) to a fire-and-forget handler fn: invoke
   handle-effect with an empty ctx on the given args (fx / extension semantics)."
  [spec]
  (fn [args] (ports/handle-effect spec {} args)))

(defn- method-key
  "The bare (name-only) keyword a namespaced verb registers under in a registry
   keyed by short method name."
  [spec]
  (keyword (name (ports/verb-id spec))))

;;; ===========================================================================
;;; Homes — one record per OCP registry
;;; ===========================================================================

(defrecord FxHome []
  IVerbHome
  (home-tag      [_] :fx)
  (admit-verb!   [_ _owner spec]
    (fx/reg-fx (ports/verb-id spec) (ctxless-handler spec))
    :ok)
  (live-verb-ids [_] (set (fx/registered-fx-ids)))
  (retract-verb! [_ id] (boolean (rescue nil (fx/unreg-fx id)))))

(defrecord MethodHome []
  IVerbHome
  (home-tag      [_] :method)
  (admit-verb!   [_ owner spec]
    (if-let [reg (resolve-fn 'hive-mcp.workflows.strategy-registry/register!)]
      (let [strat (reify strategy/IDispatchStrategy
                    (dispatch [_ plan opts]
                      (->result (ports/handle-effect spec (assoc opts :plan plan) plan))))]
        (reg owner (method-key spec) {:strategy strat}))
      :home-absent))
  (live-verb-ids [_]
    (set (or (resolve-call 'hive-mcp.workflows.strategy-registry/all-methods) #{})))
  (retract-verb! [_ _id] :owner-scoped))

(defrecord PlanFieldHome []
  IVerbHome
  (home-tag      [_] :plan-field)
  (admit-verb!   [_ owner spec]
    (if-let [reg (resolve-fn 'hive-mcp.plan.field-registry/register-by-key!)]
      (do (reg owner (ports/verb-id spec)
               (merge {:scope :step :key (method-key spec)} (:home-opts spec)))
          :ok)
      :home-absent))
  (live-verb-ids [_]
    (set (into (or (resolve-call 'hive-mcp.plan.field-registry/step-field-keys) #{})
               (or (resolve-call 'hive-mcp.plan.field-registry/plan-field-keys) #{}))))
  (retract-verb! [_ _id] :owner-scoped))

(defn saa-live-ids
  "The verb ids a hive-mcp.saa.registry `snapshot` holds. The aggregate snapshot
   is {child-key {:version h :data {:by-id {...} :by-owner {...}}} ... :version h},
   so the ids are the :by-id keys one level BELOW each child's :data. Folding one
   level too shallow yields the children's own :data / :version keys as phantom
   verbs. Non-map entries (the aggregate :version hash) are skipped. Pure."
  [snapshot]
  (into #{}
        (comp (filter map?)
              (mapcat (comp keys :by-id :data)))
        (vals (or snapshot {}))))

(defn admitted-live-ids
  "The ids this home admitted that are still live in its backing registry.
   A home backed by a SHARED registry must answer what it registered, not
   everything the registry happens to hold. Pure."
  [admitted registered]
  (into #{} (filter (set registered)) admitted))

(defrecord SaaPortHome []
  IVerbHome
  (home-tag      [_] :saa-port)
  (admit-verb!   [_ owner spec]
    (if-let [reg (resolve-fn 'hive-mcp.saa.registry/register-by-key!)]
      (if-let [entries (:entries (:home-opts spec))]
        (do (reg owner (ports/verb-id spec) entries) :ok)
        :ignored)
      :home-absent))
  (live-verb-ids [_]
    (saa-live-ids (resolve-call 'hive-mcp.saa.registry/snapshot)))
  (retract-verb! [_ _id] :owner-scoped))

(defrecord ForgeExtHome [admitted]
  ;; `admitted` is an atom of the ids THIS home registered. The backing
  ;; extension registry is shared with every forge-ext delegate (hundreds of
  ;; opaque internal keys), so listing the registry would publish ids this
  ;; home never admitted and the evaluator cannot dispatch.
  IVerbHome
  (home-tag      [_] :forge-ext)
  (admit-verb!   [_ _owner spec]
    (if-let [reg (resolve-fn 'hive-mcp.extensions.registry/register!)]
      (do (reg (ports/verb-id spec)
               (fn [& args] (ports/handle-effect spec {} (vec args))))
          (swap! admitted conj (ports/verb-id spec))
          :ok)
      :home-absent))
  (live-verb-ids [_]
    (admitted-live-ids @admitted
                       (or (resolve-call 'hive-mcp.extensions.registry/registered-keys) #{})))
  (retract-verb! [_ _id] :owner-scoped))

;;; ===========================================================================
;;; The home registry — the ONE place a new home is wired
;;; ===========================================================================

(def homes
  "All OCP homes, keyed by routing tag.

  Keys are LITERAL rather than derived by calling `home-tag` on each record.
  Deriving them dispatched a protocol at load time, and under AOT that is a
  fault: the build's scratch directory is on the compile classpath, so a
  namespace another namespace loaded as source before this one's own compile
  pass leaves FxHome's class bound to the protocol interface from the first
  load while `defprotocol` re-runs and produces a second one. The map then
  fails to build with \"No implementation of method: :home-tag ... for class:
  hive_workflows.vocab.home.FxHome\", and jar-aot cannot complete.

  The duplication that buys is one keyword per home, and it is not silent:
  `homes-are-keyed-by-their-own-tag` asserts every key equals its record's
  `home-tag`, so a home wired under the wrong key fails a test rather than
  routing verbs into the wrong registry."
  {:fx         (->FxHome)
   :method     (->MethodHome)
   :plan-field (->PlanFieldHome)
   :saa-port   (->SaaPortHome)
   :forge-ext  (->ForgeExtHome (atom #{}))})

(def routing-tags
  "The closed set of tags a verb's :tags may name — derived from `homes`."
  (set (keys homes)))
