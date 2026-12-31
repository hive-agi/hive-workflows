(ns hive-workflows.progress-addon
  "Composition root: taps hive.events transcript entries + fsm transitions into
   hive-contracts.workflow.progress, then pushes projected frames through a swappable
   IProgressTransport. Self-registered via META-INF classpath discovery."
  (:require [hive.events :as ev]
            [hive.events.multi :as ev-multi]
            [hive.events.fsm :as fsm]
            [hive-dsl.result :refer [rescue]]
            [hive-contracts.workflow.progress :as progress]
            [hive-workflows.transport :as transport]
            [hive-addon.protocol]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defonce ^:private started? (atom false))

(defonce ^:private active-transport (atom nil))

;; event-id -> the handler meta install! composed over, or nil when the event
;; had none. stop! reads this to put every tapped event back as it found it.
(defonce ^:private prior-handlers (atom {}))

(def ^:private ^:const transcript-event :transcript/entry-recorded)

;;; ===========================================================================
;;; Subagent transcript tap (clobber-safe: compose over any existing handler)
;;; ===========================================================================

(defn- capture-prior [event-id]
  (when-let [mf (get-method ev-multi/handle event-id)]
    (rescue nil (mf [event-id]))))

(defn- compose-tap [prior]
  (fn transcript-tap [coeffects event-v]
    (let [base (if prior (or (prior coeffects event-v) {}) {})]
      (rescue nil (progress/record-subagent-turn! (second event-v)))
      base)))

(defn- install-subagent-tap! []
  (rescue false
    (do (require 'hive-agent.loop.transcript.handlers)
        (let [prior (capture-prior transcript-event)]
          (swap! prior-handlers assoc transcript-event prior)
          (ev/register-handler! transcript-event
                                (or (:interceptors prior) [])
                                (compose-tap (:handler prior))))
        true)))

;;; ===========================================================================
;;; Workflow fsm transition tap
;;; ===========================================================================

(defn- install-workflow-tap! []
  (rescue false
    (do (fsm/set-transition-tap!
         (fn [run-token fsm] (progress/record-transition! run-token run-token fsm)))
        true)))

(defn- compose-wave-tap [prior variant]
  (fn wave-tap [coeffects event-v]
    (let [base (if prior (or (prior coeffects event-v) {}) {})]
      (rescue nil (progress/record-wave! variant (second event-v)))
      base)))

(defn- install-wave-tap! []
  (rescue false
    (do
      (doseq [variant [:workflow/wave-dispatched :workflow/wave-completed]]
        (let [prior (capture-prior variant)]
          (swap! prior-handlers assoc variant prior)
          (ev/register-handler! variant
                                (or (:interceptors prior) [])
                                (compose-wave-tap (:handler prior) variant))))
      true)))

(defn- restore-taps!
  "Put every tapped event back the way install! found it: re-register the prior
   handler, or remove ours outright when the event had none.

   Without this a shutdown leaves the composed tap firing against a closed
   transport, and the next install! composes over the tap it left behind —
   each cycle nesting one more layer that nothing can remove."
  []
  (doseq [[event-id prior] @prior-handlers]
    (rescue nil
      (if prior
        (ev/register-handler! event-id (or (:interceptors prior) []) (:handler prior))
        (ev-multi/remove-handler! event-id))))
  (reset! prior-handlers {})
  nil)

;;; ===========================================================================
;;; Lifecycle
;;; ===========================================================================

(defn- transport-sink
  "Adapt a transport to the projector's (fn [event data]) sink signature."
  [t]
  (fn [event data] (transport/emit-progress! t event data)))

(def ^:private upgrade-watch-key ::backbone-upgrade)

(defn- resolve-fn [sym]
  (rescue nil (requiring-resolve sym)))

(defn- clear-ws-hooks! []
  (when-let [clr (resolve-fn 'hive-mcp.channel.websocket/clear-on-connect-hooks!)]
    (rescue nil (clr))))

(defn- install-replay!
  "Attach snapshot replay for late joiners when the transport supports it,
   injecting the pure projector snapshot fn (DIP)."
  [t]
  (when (satisfies? transport/IProgressReplay t)
    (rescue nil (transport/attach-replay! t progress/snapshot-frames))
    true))

(defn- upgrade-to-nats!
  "Rebuild the transport once the backbone is connected and swap ws->nats.
   No-op unless the current transport isn't nats and a nats transport builds."
  []
  (let [cur @active-transport]
    (when (not= (some-> cur transport/transport-id) :nats)
      (let [t (transport/make-transport)]
        (when (= (transport/transport-id t) :nats)
          (rescue nil (transport/open! t))
          (clear-ws-hooks!)
          (install-replay! t)
          (progress/set-sink! (transport-sink t))
          (reset! active-transport t)
          (when cur (rescue nil (transport/close! cur)))
          (when-let [rm (resolve-fn 'hive-mcp.protocols.event-backbone/remove-backbone-watch!)]
            (rescue nil (rm upgrade-watch-key)))
          t)))))

(defn- arm-upgrade-watch! []
  (when-let [add! (resolve-fn 'hive-mcp.protocols.event-backbone/add-backbone-watch!)]
    (rescue nil (add! upgrade-watch-key (fn [_ _] (upgrade-to-nats!))))
    true))

(defn- disarm-upgrade-watch! []
  (when-let [rm (resolve-fn 'hive-mcp.protocols.event-backbone/remove-backbone-watch!)]
    (rescue nil (rm upgrade-watch-key))))

(def ^:private reconnect-watch-key ::nats-reconnect)

(defn- reopen-nats-bridge!
  "Re-subscribe the NATS->ws bridge after the client's connection object was
   replaced. A stop!/start! cycle drops the dispatcher and clears every tracked
   subscription, so the transport still reports :nats and `connected?` reports
   true while the bridge subscription no longer exists, so progress frames
   publish into NATS and never come back out to the ws clients.

   No-op unless the active transport is :nats. Double-firing is harmless:
   open! re-subscribes the same subject, and the ws hooks are cleared before
   replay re-attaches so the on-connect hooks cannot stack."
  []
  (when-let [t @active-transport]
    (when (= (transport/transport-id t) :nats)
      (rescue nil (transport/open! t))
      (clear-ws-hooks!)
      (install-replay! t)
      t)))

(defn- on-connection-change!
  "The NATS connection object was replaced. Re-arm the bridge when we already
   ride NATS; otherwise take the chance to upgrade off ws. Both legs are
   idempotent, so this may fire alongside the backbone watch without harm."
  [_old new]
  (when new
    (or (reopen-nats-bridge!) (upgrade-to-nats!))))

(defn- arm-reconnect-watch!
  "Belt-and-suspenders to the backbone watch: `set-backbone!` fires once, when
   the slot is filled, and a later NATS drop/restore never re-fires it because
   the slot still holds the same NatsBackbone. The client's connection atom is
   the only thing that does move, so watch that too."
  []
  (when-let [add! (resolve-fn 'hive-mcp.nats.client/add-connection-watch!)]
    (rescue nil (add! reconnect-watch-key on-connection-change!))
    true))

(defn- disarm-reconnect-watch! []
  (when-let [rm (resolve-fn 'hive-mcp.nats.client/remove-connection-watch!)]
    (rescue nil (rm reconnect-watch-key))))

(defn install!
  "Wire the projector to a config-selected transport and install the taps.
   Idempotent. Returns the active transport id + what was registered."
  []
  (if-not (compare-and-set! started? false true)
    {:registered [] :total 0 :already? true}
    (let [t (transport/make-transport)]
      (reset! active-transport t)
      (progress/set-sink! (transport-sink t))
      (rescue nil (transport/open! t))
      ;; armed for every transport kind, not just ws: the backbone watch only
      ;; covers the first ws->nats upgrade, this one covers every later
      ;; connection replacement.
      (arm-reconnect-watch!)
      (when (not= (transport/transport-id t) :nats)
        (arm-upgrade-watch!))
      (let [sub-tap?   (install-subagent-tap!)
            wf-tap?    (install-workflow-tap!)
            wave-tap?  (install-wave-tap!)
            replay?    (install-replay! t)]
        {:transport  (transport/transport-id t)
         :registered (cond-> [:progress/sink]
                       sub-tap?  (conj :progress/subagent-tap)
                       wf-tap?   (conj :progress/workflow-tap)
                       wave-tap? (conj :progress/wave-tap)
                       replay?   (conj :progress/replay))
         :total      (+ 1 (if sub-tap? 1 0) (if wf-tap? 1 0) (if wave-tap? 1 0) (if replay? 1 0))}))))

(defn stop! []
  (disarm-upgrade-watch!)
  (disarm-reconnect-watch!)
  (clear-ws-hooks!)
  (rescue nil (fsm/set-transition-tap! nil))
  (restore-taps!)
  ;; the projector must stop pushing before the transport under it closes
  (rescue nil (progress/set-sink! nil))
  (when-let [t @active-transport]
    (rescue nil (transport/close! t))
    (reset! active-transport nil))
  (reset! started? false)
  :stopped)

(defn- make-addon-record
  "Create the `hive.workflows.progress` IAddon (hive-addon.protocol/IAddon).
   All host wiring runs inside initialize! via install! (idempotent); shutdown!
   delegates to stop!. Returns nil when the IAddon protocol is off the classpath.

   `hooks` is EMPTY by design, not by omission: this addon's contribution is an
   effect — composing taps onto existing event handlers and owning a transport's
   lifecycle — and the host's hook router only routes DATA into keyed registries
   (:wf/*, :plan/*, :multi/*, :saa/*, :op-schema/*). There is no hook key that
   means \"install this tap\", so install!/stop! carry the wiring and stop! is
   what makes it reversible."
  []
  (when (resolve-fn 'hive-addon.protocol/IAddon)
    (reify hive-addon.protocol/IAddon
      (addon-id [_] "hive.workflows.progress")
      (addon-type [_] :native)
      (capabilities [_] #{:progress})
      (initialize! [_ _config]
        (let [r (install!)]
          (if (:already? r)
            {:success? true :already-initialized? true}
            {:success? true :errors [] :metadata r})))
      (shutdown! [_] (stop!) nil)
      (tools [_] [])
      (schema-extensions [_] [])
      (excluded-tools [_] #{})
      (hooks [_] {})
      (health [_]
        (if @started?
          {:status :ok :details {}}
          {:status :down :details {:reason "not installed"}})))))

(defn addon-ctor
  "Pure constructor for the `hive.workflows.progress` IAddon —
   (config -> IAddon | nil). The mounter (hive-addon.mount.compose) resolves
   this via :addon/init-fn; the host then drives register!/initialize! (which
   runs install!). Returns nil when the IAddon protocol is absent. Additive:
   the self-registering init-as-addon! path stays for the legacy hive-mcp loader."
  [_config]
  (make-addon-record))

(defn init-as-addon! [] (install!))

(defn init! [] (install!))