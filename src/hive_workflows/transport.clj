(ns hive-workflows.transport
  "Swappable progress transports behind IProgressTransport. Each record owns its
   own resources — the NATS transport owns its NATS->ws render bridge. The
   factory resolves host capabilities (hive-mcp ws channel + event backbone) at
   construction and injects them.

   Transport selection is config-driven with a degrade chain:
     config.edn [:progress :transport] > env HIVE_PROGRESS_TRANSPORT > :auto
   then the chosen kind is tried first and degrades through fallback-order,
   finally NoopTransport."
  (:require [hive-dsl.result :refer [rescue]]
            [hive-workflows.progress-config :as progress-config]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;;; ===========================================================================
;;; Protocol
;;; ===========================================================================

(defprotocol IProgressTransport
  "Carries projected progress wire frames off the projector to subscribers."
  (transport-id [this]
    "Keyword identifying the transport backend (:ws :nats :fanout :noop).")
  (emit-progress! [this event data]
    "Push a wire frame — event is a keyword, data a flat map.")
  (open! [this]
    "Acquire resources (e.g. a NATS->ws bridge subscription). Returns this.")
  (close! [this]
    "Release resources. Safe to call when not open."))

(defprotocol IProgressReplay
  "Optional transport capability: deliver the current SSOT to late-joining
   subscribers. `snapshot-fn` is injected — a 0-arg fn returning a seq of
   `[event data]` frames — so the transport never depends on the projector."
  (attach-replay! [this snapshot-fn]
    "Arrange for the snapshot to reach each newly-appearing subscriber."))

;;; ===========================================================================
;;; Subjects
;;; ===========================================================================

(def ^:const subject-prefix "hive.v1.progress")

(def ^:const subject-wildcard "hive.v1.progress.>")

(def ^:const snapshot-request-subject "hive.v1.progress.snapshot.request")

(defn progress-subject
  "NATS subject for a progress event, e.g. hive.v1.progress.workflow-transition."
  [event]
  (str subject-prefix "." (name event)))

;;; ===========================================================================
;;; Records
;;; ===========================================================================

(defrecord NoopTransport []
  IProgressTransport
  (transport-id [_] :noop)
  (emit-progress! [_ _event _data] nil)
  (open! [this] this)
  (close! [_] nil))

(defrecord WsTransport [ws-emit]
  IProgressTransport
  (transport-id [_] :ws)
  (emit-progress! [_ event data] (ws-emit event data))
  (open! [this] this)
  (close! [_] nil))

(defrecord NatsTransport [backbone publish subscribe unsubscribe ws-emit]
  IProgressTransport
  (transport-id [_] :nats)
  (emit-progress! [_ event data]
    (publish backbone (progress-subject event)
             (assoc data :progress-event (name event))))
  (open! [this]
    (subscribe backbone subject-wildcard
               (fn bridge-nats->ws [payload]
                 (when-let [ev (:progress-event payload)]
                   (rescue nil (ws-emit (keyword ev) (dissoc payload :progress-event))))))
    this)
  (close! [_]
    (unsubscribe backbone subject-wildcard)
    (unsubscribe backbone snapshot-request-subject)))

(defrecord FanoutTransport [transports]
  IProgressTransport
  (transport-id [_] :fanout)
  (emit-progress! [_ event data]
    (doseq [t transports] (rescue nil (emit-progress! t event data))))
  (open! [this]
    (doseq [t transports] (open! t))
    this)
  (close! [_]
    (doseq [t transports] (close! t))))

;;; ===========================================================================
;;; Host ports — resolve hive-mcp capabilities, inject into records
;;; ===========================================================================

(defn- resolve-fn [sym]
  (rescue nil (requiring-resolve sym)))

(defn resolve-host-ports
  "Resolve the hive-mcp capabilities this module rides on. Each is optional —
   a missing port degrades the corresponding transport."
  []
  {:ws-emit      (resolve-fn 'hive-mcp.channel.websocket/emit!)
   :get-backbone (resolve-fn 'hive-mcp.protocols.event-backbone/get-backbone)
   :publish      (resolve-fn 'hive-mcp.protocols.event-backbone/publish!)
   :subscribe    (resolve-fn 'hive-mcp.protocols.event-backbone/subscribe!)
   :unsubscribe  (resolve-fn 'hive-mcp.protocols.event-backbone/unsubscribe!)
   :connected?   (resolve-fn 'hive-mcp.protocols.event-backbone/connected?)})

(defn- backbone-connected? [{:keys [get-backbone connected?]}]
  (boolean
   (when (and get-backbone connected?)
     (rescue false (connected? (get-backbone))))))

;;; ===========================================================================
;;; Constructors (nil when the required ports are absent)
;;; ===========================================================================

(defn- ws-transport [{:keys [ws-emit]}]
  (when ws-emit (->WsTransport ws-emit)))

(defn- nats-transport [{:keys [get-backbone publish subscribe unsubscribe ws-emit]}]
  (when (and get-backbone publish subscribe unsubscribe)
    (->NatsTransport (get-backbone) publish subscribe unsubscribe ws-emit)))

(defn- fanout-transport [ports]
  (let [ts (remove nil? [(ws-transport ports) (nats-transport ports)])]
    (when (seq ts) (->FanoutTransport (vec ts)))))

(defn- kind->transport [kind ports]
  (case kind
    :ws     (ws-transport ports)
    :nats   (nats-transport ports)
    :fanout (fanout-transport ports)
    nil))

;;; ===========================================================================
;;; Selection — config.edn [:progress :transport] > env > :auto, then degrade
;;; ===========================================================================

(defn- config-value
  "Read a value at `path` from ~/.config/hive-mcp/config.edn via
   hive-mcp.config.core/get-in-config. nil when hive-mcp config is absent."
  [path]
  (when-let [getf (resolve-fn 'hive-mcp.config.core/get-in-config)]
    (rescue nil (getf path))))

(defn- preferred-kind
  "Operator-preferred transport: config.edn [:progress :transport] >
   env HIVE_PROGRESS_TRANSPORT > :auto."
  []
  (progress-config/transport-kind (config-value [:progress :transport])
                                  (System/getenv "HIVE_PROGRESS_TRANSPORT")))

(defn- resolve-auto [ports]
  (if (backbone-connected? ports) :nats :ws))

(def ^:private fallback-order
  "Degrade order tried after the preferred transport can't be built."
  [:nats :ws])

(defn- candidate-chain
  "Ordered transport kinds to attempt: preferred first (resolving :auto), then
   the fallback order, de-duplicated."
  [ports]
  (let [pref (preferred-kind)
        head (if (= pref :auto) (resolve-auto ports) pref)]
    (distinct (cons head fallback-order))))

(defn make-transport
  "Build the active IProgressTransport. Tries the config-selected kind first,
   degrades through fallback-order, and finally NoopTransport."
  []
  (let [ports (resolve-host-ports)]
    (or (some #(kind->transport % ports) (candidate-chain ports))
        (->NoopTransport))))

;;; ===========================================================================
;;; Replay — snapshot delivery to late-joining subscribers (IProgressReplay)
;;; ===========================================================================

(defn- attach-ws-snapshot-replay!
  "Register a ws on-connect hook replaying `(snapshot-fn)` to each new client."
  [snapshot-fn]
  (when-let [add-hook! (resolve-fn 'hive-mcp.channel.websocket/add-on-connect-hook!)]
    (add-hook! (fn [emit-to]
                 (doseq [[ev data] (snapshot-fn)]
                   (rescue nil (emit-to ev data)))))
    true))

(extend-protocol IProgressReplay
  NoopTransport
  (attach-replay! [_ _snapshot-fn] nil)

  WsTransport
  (attach-replay! [_ snapshot-fn]
    (attach-ws-snapshot-replay! snapshot-fn)
    nil)

  NatsTransport
  (attach-replay! [{:keys [backbone subscribe] :as this} snapshot-fn]
    (attach-ws-snapshot-replay! snapshot-fn)
    (rescue nil
      (subscribe backbone snapshot-request-subject
                 (fn on-snapshot-request [_req]
                   (doseq [[ev data] (snapshot-fn)]
                     (rescue nil (emit-progress! this ev data))))))
    nil)

  FanoutTransport
  (attach-replay! [{:keys [transports]} snapshot-fn]
    (doseq [t transports] (rescue nil (attach-replay! t snapshot-fn)))
    nil))
