(ns hive-workflows.algebra.eval
  "EvalAlgebra: the effectful wf-IR runner. Threads a ctx (env, injected
   effect dispatch, progress sink) through the fold. :wf.op/call is the sole
   world-touching leaf, routed by verb namespace to injected dispatch fns
   (DIP); every other op is pure control flow. Emits :workflow/* progress per
   node through an injected sink. Returns a hive-dsl Result whose ok payload
   is {:value v :ctx ctx'}."
  (:require [hive-dsl.result :as result :refer [rescue]]
            [hive-spi.workflow.events :as events]
            [hive-workflows.ir :as ir]
            [hive-spi.workflow.strategy :as strategy]
            [hive-workflows.strategy-registry :as registry]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; ok-payload helpers ({:value v :ctx ctx'} threaded through the fold)
;;; ===========================================================================

(defn- ev-ok [value ctx] (result/ok {:value value :ctx ctx}))
(defn- ev-value [r] (get-in r [:ok :value]))
(defn- ev-ctx   [r] (get-in r [:ok :ctx]))

;;; ===========================================================================
;;; Progress emission — injected sink receives WorkflowEvent ADT values
;;; ===========================================================================

(defn- emit!
  ([ctx variant node] (emit! ctx variant node {}))
  ([ctx variant node extra]
   (when-let [sink (:sink ctx)]
     (rescue nil
             (sink (events/workflow-event
                    variant
                    (merge {:run-id  (:run-id ctx)
                            :node-id (:wf/id node)
                            :op      (:wf/op node)
                            :ts      (System/currentTimeMillis)
                            :payload {}}
                           extra)))))
   nil))

;;; ===========================================================================
;;; Cooperative cancellation
;;; ===========================================================================

(defprotocol ICancelSignal
  "Asks one question of whatever a caller uses to signal cancellation.

   The token set is OPEN: a caller may hold its cancel state in something this
   namespace has never heard of (a cluster lease, a deadline, an agent's own
   status record). A `cond` over known types would close a set this module does
   not own, so the next token kind would be a kernel edit here rather than an
   extension there."
  (-cancelled? [this]
    "True when the run guarded by this token should stop."))

;; Extended on CONCRETE classes wherever two interfaces would both match, which
;; is the whole reason this is spelled out rather than left to IDeref: a promise
;; is IPending AND IDeref AND IFn, and protocol dispatch across overlapping
;; interfaces is not ordered. IPending is the one that matters, because
;; dereferencing an UNDELIVERED promise blocks, and a cancel check that blocks
;; hangs the very run it exists to interrupt. Atom and Volatile carry no
;; IPending, plain fns are AFn and carry neither, so these cases cannot overlap.
(extend-protocol ICancelSignal
  nil
  (-cancelled? [_] false)

  clojure.lang.Atom
  (-cancelled? [this] (boolean (rescue false @this)))

  clojure.lang.Volatile
  (-cancelled? [this] (boolean (rescue false @this)))

  clojure.lang.IPending
  (-cancelled? [this] (and (realized? this) (boolean (rescue false @this))))

  clojure.lang.AFn
  (-cancelled? [this] (boolean (rescue false (this))))

  Object
  (-cancelled? [this] (boolean this)))

(defn- cancelled?
  "True when this run's cancel token has been tripped. No token never cancels,
   which is what keeps every existing caller unchanged."
  [ctx]
  (-cancelled? (:cancel-token ctx)))

(defn- cancel-err
  "The err a node yields INSTEAD of running, emitted as a step failure first.

   Cancellation is reported at the node it stopped on rather than only at the
   run: a progress stream that says a run ended without saying where it stopped
   cannot tell a cancel from a crash."
  [ctx node]
  (let [r (result/err :wf/cancelled {:run-id (:run-id ctx)
                                     :wf/id  (:wf/id node)
                                     :op     (:wf/op node)})]
    (emit! ctx :workflow/step-failed node {:error r})
    r))

;;; ===========================================================================
;;; Predicate + binding-expr resolution (named-only in M2)
;;; ===========================================================================

(defn- resolve-pred
  "Resolve a predicate to a boolean Result. `pred` is nil (⇒ ok true), a fn
   called on ctx, or a named keyword looked up in (:predicates ctx) then
   (:env ctx). An unknown named keyword ⇒ err :wf/unknown-predicate."
  [ctx pred]
  (cond
    (nil? pred) (result/ok true)
    (fn? pred)  (result/ok (boolean (pred ctx)))
    :else
    (let [p (get (:predicates ctx) pred)]
      (cond
        (fn? p)   (result/ok (boolean (p ctx)))
        (some? p) (result/ok (boolean p))
        (contains? (:env ctx) pred)
        (result/ok (boolean (get-in ctx [:env pred])))
        :else
        (result/err :wf/unknown-predicate
                    {:predicate pred
                     :available (vec (keys (:predicates ctx)))
                     :env-keys  (vec (keys (:env ctx)))})))))

(defn- resolve-expr [env expr]
  (if (and (keyword? expr) (= "wf.ref" (namespace expr)))
    (get env (keyword (name expr)))
    expr))

;;; ===========================================================================
;;; Verb dispatch — :wf.op/call routing by verb namespace (DIP)
;;; ===========================================================================

(defn default-dispatch-fx
  "Route an :fx/* verb into hive.events.fx. Returns a Result.

   Two spellings meet here and they did not agree. `dispatch-verb` routes on
   the `fx` NAMESPACE, so the verb arrives as `:fx/db`; the fx registry is
   keyed by the RAW effect id, `:db`. Passing the verb through verbatim found
   no handler, and `do-fx` only LOGS an unknown effect — so this fn returned
   `(result/ok nil)` for an effect that never ran, and every fx step in every
   workflow reported success while doing nothing.

   Resolve to the id the registry actually holds, and fail loud when nothing is
   registered under either spelling: a step that cannot run must not report ok."
  [verb args _ctx]
  (let [get-fx (rescue nil (requiring-resolve 'hive.events.fx/get-fx))
        do-fx  (rescue nil (requiring-resolve 'hive.events.fx/do-fx))]
    (if (or (nil? get-fx) (nil? do-fx))
      (result/err :wf/fx-unavailable {:verb verb})
      (let [bare   (keyword (name verb))
            target (cond (get-fx verb) verb
                         (get-fx bare) bare
                         :else         nil)]
        (if target
          (do (rescue nil (do-fx {target (dissoc args :verb)}))
              (result/ok nil))
          (result/err :wf/fx-handler-missing {:verb verb :tried [verb bare]}))))))

(defn- provision-wave-latch!
  "Best-effort: ensure the per-run wave-latch consumer for a workflow run-id so
   the agentic wave it spawns is zero-token watchable (`swarm ling-wave watch
   wave_id=<run-id>` / `bin/wave-watch.sh <run-id>`). Graceful no-op when the
   run-id or the hive-agent wave-latch addon is absent."
  [run-id]
  (when run-id
    (when-let [prov (rescue nil (requiring-resolve 'hive-agent.swarm.wave-latch/provision!))]
      (rescue nil (prov run-id 0)))))

(defn default-dispatch-method
  "Default :method/* dispatch — resolve the method to an IDispatchStrategy in the
   strategy registry through its port (hive-workflows.strategy-registry), then
   dispatch it. Threads the workflow :run-id from ctx into the dispatch opts and
   pre-provisions the wave-latch so the spawned agentic wave is zero-token
   watchable. Returns a Result. When no registry is present (hive-workflows
   compiled or tested in isolation), fails loud with :wf/method-not-activated."
  [verb args ctx]
  (if-let [strat (registry/strategy-or-default (keyword (name verb)))]
    (let [plan   (dissoc args :verb)
          run-id (:run-id ctx)
          opts   (merge (:dispatch-opts ctx)
                        {:resources (:resources ctx)}
                        (when run-id {:run-id run-id}))]
      (provision-wave-latch! run-id)
      (strategy/dispatch strat plan opts))
    (result/err :wf/method-not-activated {:verb verb :milestone :M4})))

(defn- dispatch-verb [ctx verb args]
  (if-not (keyword? verb)
    (result/err :wf/missing-verb {:args args})
    (case (namespace verb)
      "fx"     ((:dispatch-fx ctx) verb args ctx)
      "method" ((:dispatch-method ctx) verb args ctx)
      (result/err :wf/unknown-verb-ns {:verb verb}))))

;;; ===========================================================================
;;; EvalAlgebra
;;; ===========================================================================

(defrecord EvalAlgebra []
  ir/IWorkflowAlgebra

  ;; Every method opens with the same cancel check, and that is what makes the
  ;; fold interruptible without a thread interrupt: control re-enters an algebra
  ;; method at EVERY node, so checking on entry means the node after the cancel
  ;; is the last one, whether the run is a long seq, a loop body coming round
  ;; again, or a branch just chosen.

  (a-seq [_ node ctx descend]
    (if (cancelled? ctx)
      (cancel-err ctx node)
      (do
        (emit! ctx :workflow/step-started node)
        (loop [kids (:wf/children node), c ctx, last-v nil]
          (if (empty? kids)
            (do (emit! ctx :workflow/step-completed node) (ev-ok last-v c))
            (let [r (descend (first kids) c)]
              (if (result/ok? r)
                (recur (rest kids) (ev-ctx r) (ev-value r))
                (do (emit! ctx :workflow/step-failed node {:error r}) r))))))))

  (a-par [_ node ctx descend]
    (if (cancelled? ctx)
      (cancel-err ctx node)
      (do
        (emit! ctx :workflow/step-started node)
        (let [results (mapv #(descend % ctx) (:wf/children node))]
          (if-let [err (first (filter result/err? results))]
            (do (emit! ctx :workflow/step-failed node {:error err}) err)
            (do (emit! ctx :workflow/step-completed node)
                (ev-ok (mapv ev-value results) ctx)))))))

  (a-gate [_ node ctx descend]
    (if (cancelled? ctx)
      (cancel-err ctx node)
      (do
        (emit! ctx :workflow/step-started node)
        (let [pred-r (resolve-pred ctx (get-in node [:wf/args :when]))]
          (if (result/err? pred-r)
            (do (emit! ctx :workflow/step-failed node {:error pred-r}) pred-r)
            (let [kids   (:wf/children node)
                  branch (if (:ok pred-r) (first kids) (second kids))]
              (if (nil? branch)
                (do (emit! ctx :workflow/step-completed node) (ev-ok nil ctx))
                (let [r (descend branch ctx)]
                  (if (result/ok? r)
                    (emit! ctx :workflow/step-completed node)
                    (emit! ctx :workflow/step-failed node {:error r}))
                  r))))))))

  (a-loop [_ node ctx descend]
    (if (cancelled? ctx)
      (cancel-err ctx node)
      (do
        (emit! ctx :workflow/step-started node)
        (let [body  (first (:wf/children node))
              until (get-in node [:wf/args :until])
              max-i (get-in node [:wf/args :max-iters] 1000)]
          (loop [c ctx, i 0, last-v nil]
            (if (nil? body)
              (do (emit! ctx :workflow/step-completed node) (ev-ok last-v c))
              (let [stop-r (if (and (< i max-i) (some? until))
                             (resolve-pred c until)
                             (result/ok false))]
                (cond
                  (result/err? stop-r)
                  (do (emit! ctx :workflow/step-failed node {:error stop-r}) stop-r)

                  (or (>= i max-i) (:ok stop-r))
                  (do (emit! ctx :workflow/step-completed node) (ev-ok last-v c))

                  :else
                  (let [r (descend body c)]
                    (if (result/ok? r)
                      (recur (ev-ctx r) (inc i) (ev-value r))
                      (do (emit! ctx :workflow/step-failed node {:error r}) r)))))))))))

  (a-let [_ node ctx descend]
    (if (cancelled? ctx)
      (cancel-err ctx node)
      (do
        (emit! ctx :workflow/step-started node)
        (let [pairs (partition 2 (get-in node [:wf/args :bindings] []))
              env'  (reduce (fn [env [k expr]] (assoc env k (resolve-expr env expr)))
                            (:env ctx) pairs)
              c'    (assoc ctx :env env')]
          (loop [kids (:wf/children node), c c', last-v nil]
            (if (empty? kids)
              (do (emit! ctx :workflow/step-completed node) (ev-ok last-v ctx))
              (let [r (descend (first kids) c)]
                (if (result/ok? r)
                  (recur (rest kids) (ev-ctx r) (ev-value r))
                  (do (emit! ctx :workflow/step-failed node {:error r}) r)))))))))

  (a-call [_ node ctx _descend]
    ;; the one world-touching leaf, so checking BEFORE dispatch is the difference
    ;; between a cancelled run and a cancelled run that still fired an effect
    (if (cancelled? ctx)
      (cancel-err ctx node)
      (do
        (emit! ctx :workflow/step-started node)
        (let [args (:wf/args node)
              verb (:verb args)
              raw  (rescue (result/err :wf/call-threw {:verb verb :wf/id (:wf/id node)})
                           (dispatch-verb ctx verb args))
              r    (if (or (result/ok? raw) (result/err? raw))
                     raw
                     (result/err :wf/dispatch-non-result {:verb verb :value raw}))]
          (if (result/ok? r)
            (do (emit! ctx :workflow/step-completed node) (ev-ok (:ok r) ctx))
            (do (emit! ctx :workflow/step-failed node {:error r}) r))))))

  (a-pure [_ node ctx _descend]
    (if (cancelled? ctx)
      (cancel-err ctx node)
      (do
        (emit! ctx :workflow/step-started node)
        (emit! ctx :workflow/step-completed node)
        (ev-ok (get-in node [:wf/args :value]) ctx)))))

;;; ===========================================================================
;;; run entrypoint
;;; ===========================================================================

(defn run
  "Execute `ast` under EvalAlgebra. opts keys (all optional): :env :predicates
   :dispatch-fx :dispatch-method :sink :run-id :cancel-token. The injected
   dispatch fns MUST return a hive-dsl Result. Returns a hive-dsl Result.

   :cancel-token makes the run cooperatively interruptible. The fold is
   synchronous, so a cancel can only arrive from another thread: pass an atom
   (or a 0-arg fn, or a promise/future) that a caller flips to truthy, and the
   run stops at the next node with an err :wf/cancelled naming where it stopped.
   Without a token nothing changes, and no run can be interrupted."
  ([ast] (run ast {}))
  ([ast opts]
   (let [ctx (merge {:env             {}
                     :predicates      {}
                     :dispatch-fx     default-dispatch-fx
                     :dispatch-method default-dispatch-method
                     :sink            nil
                     :cancel-token    nil
                     :run-id          "wf-run"}
                    opts)]
     (emit! ctx :workflow/started ast)
     (let [r (ir/fold (->EvalAlgebra) ast ctx)]
       (emit! ctx (if (result/ok? r) :workflow/completed :workflow/failed) ast
              (when (result/err? r) {:error r}))
       r))))
