(ns hive-workflows.cancel-test
  "Cancelling a run used to be a LABEL: cancel-workflow flipped a registry entry
   to :cancelled while the fold underneath kept going and then overwrote that
   status with its own outcome. ev/run is synchronous, so the only way to stop a
   fold in flight is for the fold itself to look, and the only thing a canceller
   on another thread can touch is a token.

   These tests trip the token from inside a dispatch fn rather than from a real
   thread: the fold is single-threaded, so a mid-run cancel and a cancel arriving
   between two nodes are the same event, and this way the test has no race."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-spi.workflow.engine :as engine]
            [hive-workflows.algebra.eval :as ev]
            [hive-workflows.engine :as wf-engine]
            [hive-workflows.ir :as ir]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- recording-fx
  "A dispatch-fx that records every verb it is asked to run. When `trip` is
   given, running `on-verb` flips it, standing in for a cancel that lands from
   another thread while this step is in flight."
  ([seen] (recording-fx seen nil nil))
  ([seen trip on-verb]
   (fn [verb _args _ctx]
     (swap! seen conj verb)
     (when (and trip (= verb on-verb)) (reset! trip true))
     (result/ok verb))))

(def ^:private three-calls
  (ir/seq* {} [(ir/call* {:verb :fx/a})
               (ir/call* {:verb :fx/b})
               (ir/call* {:verb :fx/c})]))

;;; ===========================================================================
;;; The algebra
;;; ===========================================================================

(deftest without-a-token-nothing-changes
  (let [seen (atom [])
        r    (ev/run three-calls {:dispatch-fx (recording-fx seen)})]
    (is (result/ok? r))
    (is (= [:fx/a :fx/b :fx/c] @seen)
        "a run with no token must not become interruptible by accident")))

(deftest a-token-tripped-before-the-run-stops-it-at-the-first-node
  (let [seen (atom [])
        r    (ev/run three-calls {:dispatch-fx (recording-fx seen)
                                  :cancel-token (atom true)})]
    (is (result/err? r))
    (is (= :wf/cancelled (:error r)))
    (is (empty? @seen)
        "the call op is the one world-touching leaf, so a cancelled run must not
         fire even the first effect")))

(deftest a-cancel-mid-run-stops-the-next-node
  (let [seen (atom [])
        trip (atom false)
        r    (ev/run three-calls {:dispatch-fx (recording-fx seen trip :fx/b)
                                  :cancel-token trip})]
    (is (result/err? r))
    (is (= :wf/cancelled (:error r)))
    (is (= [:fx/a :fx/b] @seen)
        "the step in flight finishes; the one after it is where the run stops")))

(deftest the-error-names-where-the-run-stopped
  ;; result/err MERGES its data map into the result, so the detail keys sit at
  ;; the top level next to :error
  (let [r (ev/run three-calls {:cancel-token (atom true) :run-id "run-7"})]
    (is (= "run-7" (:run-id r)))
    (is (contains? r :wf/id) "a cancel that cannot say WHERE it stopped reads as a crash")
    (is (= :wf.op/seq (:op r)))))

(deftest a-cancelled-run-still-reports-through-the-progress-sink
  (let [frames (atom [])
        _ (ev/run three-calls {:cancel-token (atom true)
                               :sink (fn [ev] (swap! frames conj ev))})]
    (is (<= 2 (count @frames))
        "a run that stops must still say so: the node it stopped on, and the run")))

(deftest a-loop-stops-on-its-next-iteration
  (let [seen (atom [])
        trip (atom false)
        ast  (ir/loop* {:max-iters 5} [(ir/call* {:verb :fx/tick})])
        r    (ev/run ast {:dispatch-fx (recording-fx seen trip :fx/tick)
                          :cancel-token trip})]
    (is (result/err? r))
    (is (= :wf/cancelled (:error r)))
    (is (= 1 (count @seen))
        "an uncancellable loop is the worst case: it is the op that can run
         longest, so the body must be re-checked every time round")))

;;; ===========================================================================
;;; The token set is OPEN (OCP)
;;; ===========================================================================

(defrecord DeadlineToken [expires-at]
  ev/ICancelSignal
  (-cancelled? [_] (>= (System/currentTimeMillis) expires-at)))

(deftest a-caller-brings-its-own-token-type-without-editing-the-algebra
  (testing "a deadline is a perfectly good cancel signal, and eval.clj has never
            heard of one; extending the protocol is the whole integration"
    (let [seen (atom [])
          past (->DeadlineToken (- (System/currentTimeMillis) 1000))
          r    (ev/run three-calls {:dispatch-fx (recording-fx seen)
                                    :cancel-token past})]
      (is (result/err? r))
      (is (= :wf/cancelled (:error r)))
      (is (empty? @seen))))
  (testing "an unexpired deadline does not cancel"
    (let [seen   (atom [])
          future (->DeadlineToken (+ (System/currentTimeMillis) 60000))
          r      (ev/run three-calls {:dispatch-fx (recording-fx seen)
                                      :cancel-token future})]
      (is (result/ok? r))
      (is (= [:fx/a :fx/b :fx/c] @seen)))))

(deftest the-built-in-token-shapes-each-dispatch-to-their-own-impl
  (testing "a promise is IPending AND IDeref AND IFn; the IPending impl must win
            or an undelivered promise would BLOCK the cancel check forever"
    (let [undelivered (promise)]
      (is (false? (ev/-cancelled? undelivered))
          "an undelivered promise reads as not-cancelled, without blocking"))
    (let [delivered (doto (promise) (deliver true))]
      (is (true? (ev/-cancelled? delivered)))))
  (testing "the other shapes"
    (is (false? (ev/-cancelled? nil)) "no token never cancels")
    (is (true?  (ev/-cancelled? (atom true))))
    (is (false? (ev/-cancelled? (atom false))))
    (is (true?  (ev/-cancelled? (volatile! true))))
    (is (true?  (ev/-cancelled? (fn [] true))))
    (is (false? (ev/-cancelled? (fn [] false))))
    (is (true?  (ev/-cancelled? true)) "a bare truthy value is its own signal")))

;;; ===========================================================================
;;; The engine
;;; ===========================================================================

(defn- engine+workflow
  "An engine and a hand-built workflow map. The compiler is unused here because
   the AST is supplied directly, which keeps this test about cancellation."
  [ast]
  [(wf-engine/combinator-engine nil)
   {:workflow-id "wf-cancel-probe" :ast ast :steps [{:id :a} {:id :b} {:id :c}]}])

(deftest cancel-workflow-trips-the-running-fold
  (let [seen (atom [])
        [eng workflow] (engine+workflow three-calls)
        ;; cancelling from inside :fx/b is what a cancel from another thread
        ;; looks like to a synchronous fold
        fx  (fn [verb _args _ctx]
              (swap! seen conj verb)
              (when (= verb :fx/b)
                (engine/cancel-workflow eng "wf-cancel-probe" {}))
              (result/ok verb))
        res (engine/execute-workflow eng workflow {:dispatch-fx fx})]
    (is (false? (:success? res)))
    (is (= [:fx/a :fx/b] @seen)
        "before the token existed, cancel flipped a label and every remaining
         step still ran")
    (testing "the run reports as cancelled, not merely failed"
      (is (= :cancelled (:status (engine/get-status eng "wf-cancel-probe")))))))

(deftest a-status-report-never-carries-the-live-token
  (let [[eng workflow] (engine+workflow (ir/pure* {:value 1}))]
    (engine/execute-workflow eng workflow {})
    (let [status (engine/get-status eng "wf-cancel-probe")]
      (is (= :completed (:status status)))
      (is (not-any? #(instance? clojure.lang.IDeref %) (vals status))
          "the token is an atom and a status report crosses a serializer"))))

(deftest cancelling-an-unknown-run-is-refused-not-thrown
  (let [[eng _] (engine+workflow (ir/pure* {:value 1}))
        res (engine/cancel-workflow eng "no-such-run" {})]
    (is (false? (:success? res)))
    (is (= :unknown (:status res)))))
