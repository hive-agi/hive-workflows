(ns hive-workflows.progress-addon-test
  "The progress addon's contribution is an EFFECT — taps composed onto event
   handlers other namespaces own — so it has no hook data the host can route and
   its lifecycle is only correct if stop! puts every tapped event back exactly as
   install! found it. These tests pin that reversibility."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive.events :as ev]
            [hive.events.multi :as ev-multi]
            [hive-contracts.workflow.progress :as p]
            [hive-workflows.progress-addon :as addon]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private dispatched :workflow/wave-dispatched)
(def ^:private completed :workflow/wave-completed)

(defn- handler-of
  "The handler fn currently installed for `event-id`, or nil. Goes through
   handler-registered? because get-method falls back to the :default method,
   which THROWS rather than returning nil."
  [event-id]
  (when (ev-multi/handler-registered? event-id)
    (:handler ((get-method ev-multi/handle event-id) [event-id]))))

(defn- reset-world! []
  (addon/stop!)
  (ev-multi/remove-handler! dispatched)
  (ev-multi/remove-handler! completed)
  (p/clear-models!)
  (p/set-sink! nil))

(use-fixtures :each (fn [t] (reset-world!) (t) (reset-world!)))

(deftest stop-restores-the-handler-install-composed-over
  (let [calls (atom [])
        prior (fn [_coeffects event-v] (swap! calls conj (second event-v)) {:prior true})]
    (ev/register-handler! dispatched [] prior)
    (addon/install!)
    (testing "the tap composes over the prior handler instead of replacing it"
      (is (not (identical? prior (handler-of dispatched))))
      ((handler-of dispatched) {} [dispatched {:wave-id "w1"}])
      (is (= [{:wave-id "w1"}] @calls) "the prior handler still runs"))
    (addon/stop!)
    (testing "stop! puts the prior handler back, unwrapped"
      (is (identical? prior (handler-of dispatched))
          "a composed tap left behind keeps firing against a closed transport"))))

(deftest stop-removes-a-tap-that-had-no-prior-handler
  (is (nil? (handler-of completed)) "precondition: nothing registered for the event")
  (addon/install!)
  (is (some? (handler-of completed)) "the tap installed")
  (addon/stop!)
  (is (nil? (handler-of completed))
      "with no prior handler to restore, the tap must be REMOVED, not left in place"))

(deftest install-stop-cycles-do-not-stack-taps
  (let [prior (fn [_coeffects _event-v] {:prior true})]
    (ev/register-handler! dispatched [] prior)
    (dotimes [_ 3]
      (addon/install!)
      (addon/stop!))
    (is (identical? prior (handler-of dispatched))
        "each cycle restores the ORIGINAL handler; without that, cycle N composes
         over cycle N-1's tap and nothing can ever unwrap it")))

(deftest stop-hands-the-projector-sink-back
  (testing "after shutdown the projector no longer pushes into the addon's
            transport, so a later owner's sink is the only one that fires"
    (addon/install!)
    (addon/stop!)
    (let [frames (atom [])]
      (p/set-sink! (fn [ev data] (swap! frames conj [ev data])))
      (p/record-transition! "run-x" "run-x" {:state :running})
      (is (= 1 (count @frames)) "exactly one sink is live — the caller's"))))
