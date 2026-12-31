(ns hive-workflows.progress-reconnect-test
  "The backbone watch fires ONCE, when the backbone slot is filled, so it cannot
   see a later NATS drop/restore: the slot still holds the same NatsBackbone
   while the client's connection object is replaced underneath it. A stop!/start!
   cycle there drops the dispatcher and clears every tracked subscription, which
   silently unsubscribes the NATS->ws bridge while `connected?` reports healthy
   again. These tests pin the second watch that re-arms the bridge, using
   transport record stubs (no live NATS, no host)."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-workflows.progress-addon :as addon]
            [hive-workflows.transport :as transport]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; the atom itself, not its var: it is a defonce, so deref-at-load is stable
(def ^:private active-transport @#'addon/active-transport)
(def ^:private reopen-nats-bridge! #'addon/reopen-nats-bridge!)
(def ^:private on-connection-change! #'addon/on-connection-change!)
(def ^:private arm-reconnect-watch! #'addon/arm-reconnect-watch!)
(def ^:private disarm-reconnect-watch! #'addon/disarm-reconnect-watch!)

(defn- nats-stub
  "A NatsTransport wired to recording stubs. Returns [transport subscribed]
   where `subscribed` accumulates every subject the transport subscribes to."
  []
  (let [subscribed (atom [])
        subscribe  (fn [_bb subject _handler] (swap! subscribed conj subject))]
    [(transport/->NatsTransport ::backbone
                               (fn [_bb _subject _payload] nil)
                               subscribe
                               (fn [_bb _subject] nil)
                               (fn [_ev _data] nil))
     subscribed]))

(defn- reset-world! []
  (addon/stop!)
  (reset! active-transport nil))

(use-fixtures :each (fn [t] (reset-world!) (t) (reset-world!)))

(deftest reopen-resubscribes-the-bridge-on-a-nats-transport
  (let [[t subscribed] (nats-stub)]
    (reset! active-transport t)
    (reset! subscribed [])
    (is (some? (reopen-nats-bridge!)) "a :nats transport is re-armed")
    (is (some #{transport/subject-wildcard} @subscribed)
        "without re-subscribing the wildcard the bridge publishes into NATS and
         nothing ever comes back out to the ws clients")))

(deftest reopen-is-a-no-op-on-a-non-nats-transport
  (reset! active-transport (transport/->WsTransport (fn [_ _] nil)))
  (is (nil? (reopen-nats-bridge!))
      "ws needs no bridge; re-opening it would be a pointless side effect")
  (reset! active-transport nil)
  (is (nil? (reopen-nats-bridge!)) "no transport installed, nothing to re-arm"))

(deftest a-cleared-connection-does-not-re-arm
  (let [[t subscribed] (nats-stub)]
    (reset! active-transport t)
    (reset! subscribed [])
    (on-connection-change! t nil)
    (is (empty? @subscribed)
        "stop! sets the connection to nil; re-subscribing against a dead
         dispatcher would arm a bridge that can never deliver")))

(deftest double-firing-does-not-stack-subscriptions
  (let [[t subscribed] (nats-stub)]
    (reset! active-transport t)
    (reset! subscribed [])
    (dotimes [_ 3] (on-connection-change! nil ::conn))
    (is (= 3 (count (filter #{transport/subject-wildcard} @subscribed)))
        "each fire re-subscribes the SAME subject, which jnats replaces rather
         than stacking, and that is what makes the watch safe to double-arm")))

(deftest arming-degrades-when-the-host-client-is-absent
  (testing "the addon soft-resolves hive-mcp.nats.client, so a host without it
            must still install cleanly rather than throw"
    (is (nil? (disarm-reconnect-watch!)) "disarm is safe when unresolvable")
    (let [armed (arm-reconnect-watch!)]
      (is (contains? #{nil true} armed) "arm returns true or degrades to nil"))
    (let [res (addon/install!)]
      (is (some? (:transport res)) "install! completes with a live transport")
      (is (= :stopped (addon/stop!))))))
