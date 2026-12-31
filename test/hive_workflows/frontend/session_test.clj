(ns hive-workflows.frontend.session-test
  "HWF2-M7's fourth proof: a SESSION workflow runs end to end through the same
   fold as any other workflow. The engine already ran any plan e2e; what was
   missing was the session flows existing as IR at all.

   Every test here injects :dispatch-fx, so nothing in the real lifecycle is
   touched: that injectability IS the deliverable, since it is what lets the
   same definitions be executed, dry-run or described."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-workflows.algebra.eval :as ev]
            [hive-workflows.ir :as ir]
            [hive-workflows.frontend.session :as session]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- recording-fx
  "Records each verb, in order. `fail-on` makes that one phase return an err,
   standing in for a phase that genuinely cannot complete."
  ([seen] (recording-fx seen nil))
  ([seen fail-on]
   (fn [verb _args _ctx]
     (swap! seen conj verb)
     (if (= verb fail-on)
       (result/err :fx/phase-failed {:verb verb})
       (result/ok verb)))))

(defn- run-flow [flow-id seen & [fail-on]]
  (ev/run (session/flow flow-id)
          {:dispatch-fx (recording-fx seen fail-on)
           :run-id (str "session-" (name flow-id))}))

;;; ===========================================================================
;;; The flows are well-formed IR
;;; ===========================================================================

(deftest every-flow-is-valid-wf-ir
  (doseq [id (session/flow-ids)]
    (testing (str id)
      (is (ir/valid? (session/flow id))
          "an authored flow that is not valid IR cannot be folded, described or
           round-tripped, which is the entire reason for authoring it as IR"))))

(deftest an-unknown-flow-is-nil-not-a-throw
  (is (nil? (session/flow :no-such-flow)))
  (is (nil? (session/phase-ids :no-such-flow))))

;;; ===========================================================================
;;; They run e2e through the ordinary evaluator
;;; ===========================================================================

(deftest catchup-runs-its-phases-in-order
  (let [seen (atom [])
        r    (run-flow :catchup seen)]
    (is (result/ok? r))
    (is (= [:fx/session.resolve-scopes
            :fx/session.drain-memory
            :fx/session.load-kanban
            :fx/session.index-status
            :fx/session.render-report]
           @seen)
        "these phases are sequential because they are not independent:
         hydration reads what scope resolution produced")))

(deftest wrap-runs-its-phases-in-order
  (let [seen (atom [])
        r    (run-flow :wrap seen)]
    (is (result/ok? r))
    (is (= [:fx/session.harvest
            :fx/session.synthesize
            :fx/session.crystallize
            :fx/session.link-kg]
           @seen))))

(deftest complete-is-catchup-then-work-then-wrap
  (let [seen (atom [])
        r    (run-flow :complete seen)]
    (is (result/ok? r))
    (is (= (concat (session/phase-ids :catchup)
                   [:session-work]
                   (session/phase-ids :wrap))
           (mapv #(keyword (subs (name %) (count "session."))) @seen))
        "complete COMPOSES the other two rather than restating them, so a phase
         added to catchup cannot go missing here")))

;;; ===========================================================================
;;; Failure and cancellation behave as they do for any other workflow
;;; ===========================================================================

(deftest a-failing-phase-short-circuits-the-rest
  (let [seen (atom [])
        r    (run-flow :catchup seen :fx/session.load-kanban)]
    (is (result/err? r))
    (is (= [:fx/session.resolve-scopes
            :fx/session.drain-memory
            :fx/session.load-kanban]
           @seen)
        "the phases after a failure must not run; a wrap that crystallizes after
         harvest failed would persist a report of nothing")))

(deftest a-session-flow-is-cancellable-like-any-other-run
  (testing "authoring the lifecycle as IR means it inherits the evaluator's
            cancellation rather than needing its own"
    (let [seen (atom [])
          r    (ev/run (session/flow :complete)
                       {:dispatch-fx (recording-fx seen)
                        :cancel-token (atom true)})]
      (is (result/err? r))
      (is (= :wf/cancelled (:error r)))
      (is (empty? @seen) "a cancelled run fires no effect at all"))))

;;; ===========================================================================
;;; phase-ids tells a caller what handlers it owes
;;; ===========================================================================

(deftest phase-ids-lists-what-a-caller-must-handle
  (is (= [:resolve-scopes :drain-memory :load-kanban :index-status :render-report]
         (session/phase-ids :catchup)))
  (testing "and descends into composed flows"
    (let [ids (session/phase-ids :complete)]
      (is (= (count ids) (+ (count (session/phase-ids :catchup))
                            1
                            (count (session/phase-ids :wrap)))))
      (is (some #{:session-work} ids)))))
