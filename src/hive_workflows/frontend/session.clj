(ns hive-workflows.frontend.session
  "The session lifecycle flows (catchup, wrap, complete) authored as wf-IR.

   This is HWF2-M7's fourth proof: a SESSION workflow running end to end through
   the same fold as any other, rather than as hand-written imperative handlers
   that happen to do similar things.

   WHY NOT Plan-EDN, which the M7b card assumed. Plan-EDN's lowering is
   `step->call`, and it builds `(keyword \"method\" ...)` unconditionally: every
   step becomes a :method/* dispatch. That shape fits a DAG of dispatch
   strategies (dag-wave, saa, forge-belt) and cannot express a session phase,
   which is an EFFECT. Routing catchup's phases through :method/* would mean
   registering a dispatch strategy per phase to describe a straight line. So the
   flows are authored as wf-IR directly, where :fx/* is the effect leaf and
   `dispatch-fx` is injected (DIP). Same compile target, same evaluator, same
   progress events; only the frontend differs.

   NOTHING HERE PERFORMS AN EFFECT. Each phase is a named :fx/session.* verb;
   the concrete handler is supplied by the caller's :dispatch-fx. That is what
   lets the whole lifecycle be executed, described, or dry-run by swapping one
   injected fn, and it is why these definitions are values rather than code."
  (:require [hive-workflows.ir :as ir]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; Phases
;;; ===========================================================================

(defn- phase
  "One session phase: an :fx/session.<id> leaf carrying its own args.

   :step/id is stamped so a progress frame, a failure, and a cancel all name the
   phase a reader recognises rather than a positional :wf/id."
  ([id] (phase id {}))
  ([id args]
   (ir/call* (merge args {:verb    (keyword "fx" (str "session." (name id)))
                          :step/id id}))))

;;; ===========================================================================
;;; The flows
;;; ===========================================================================

(def catchup-ir
  "Restore context at session start.

   Sequential on purpose. The phases are not independent: hydration reads the
   scopes resolution produced, and the report reads everything before it. A par
   here would be a lie about the data flow that happens to work while the phases
   are fast."
  (ir/seq* {}
           [(phase :resolve-scopes)
            (phase :drain-memory)
            (phase :load-kanban)
            (phase :index-status)
            (phase :render-report)]
           {:session/flow :catchup :plan/source :session-ir}))

(def wrap-ir
  "Crystallize what the session learned, at its end.

   `harvest` and `crystallize` are the two that actually cost something, and
   `link` depends on crystallize having produced entries to link."
  (ir/seq* {}
           [(phase :harvest)
            (phase :synthesize)
            (phase :crystallize)
            (phase :link-kg)]
           {:session/flow :wrap :plan/source :session-ir}))

(def complete-ir
  "The full lifecycle: catchup, the session's own work, then wrap.

   Composed from the other two rather than restating their phases, so a phase
   added to catchup cannot go missing from complete. That composition is the
   whole argument for authoring these as values."
  (ir/seq* {}
           [catchup-ir
            (phase :session-work)
            wrap-ir]
           {:session/flow :complete :plan/source :session-ir}))

;;; ===========================================================================
;;; Registry — an OPEN set, so lookup is a map, not a case
;;; ===========================================================================

(def flows
  "Session flow id -> wf-IR."
  {:catchup  catchup-ir
   :wrap     wrap-ir
   :complete complete-ir})

(defn flow
  "The wf-IR for `flow-id`, or nil. nil rather than a throw: a caller asking
   whether a flow exists should not have to catch to find out."
  [flow-id]
  (get flows flow-id))

(defn flow-ids
  "Every authored session flow id."
  []
  (vec (keys flows)))

(defn phase-ids
  "The :step/id of every phase in `flow-id`, in execution order, descending into
   composed flows. What a caller needs to supply handlers for."
  [flow-id]
  (when-let [ast (flow flow-id)]
    (letfn [(walk [node]
              (if-let [kids (seq (:wf/children node))]
                (vec (mapcat walk kids))
                (if-let [sid (get-in node [:wf/args :step/id])]
                  [sid]
                  [])))]
      (walk ast))))
