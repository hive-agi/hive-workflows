(ns hive-workflows.engine-addon
  "Installs the CombinatorWorkflowEngine into the host's active-engine slot.

   The seam already existed on both sides and nothing joined them: hive-mcp
   publishes `set-workflow-engine!` (the DIP slot), hive-workflows.mcp holds the
   CombinatorWorkflowEngine singleton and an `install!` that fills the slot, and
   `install!` had ZERO callers. Measured on the live host 2026-09-10: the active
   engine was FSMWorkflowEngine while the facade held a different, uninstalled
   CombinatorWorkflowEngine object. Two engines, one slot, nobody connecting
   them. This addon is the connection.

   OFF BY DEFAULT, deliberately. Swapping the active engine changes how every
   workflow in the process runs, which is not a change a host should acquire by
   merely gaining a dependency. Opt in with config.edn [:workflows :engine]
   :combinator, or env HIVE_WORKFLOW_ENGINE=combinator.

   Reversible: install! records the engine it displaced and shutdown! puts it
   back, so a mount/unmount cycle leaves the host on the engine it started with.
   An addon that swaps a singleton without restoring it makes the second cycle
   behave differently from the first."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-workflows.mcp :as wf-mcp]
            [hive-addon.protocol]
            [hive-workflows.run-store :as run-store]
            [hive-workflows.run-retention :as retention]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private owner "hive.workflows.engine")

(defonce ^:private started? (atom false))

;; The engine displaced by install!, or ::none when the slot was empty. Held so
;; shutdown! can restore it; nil would be ambiguous with "there was no engine".
(defonce ^:private prior-engine (atom ::none))

(defn- resolve-fn [sym] (rescue nil (requiring-resolve sym)))

;;; ===========================================================================
;;; Collect — operator preference
;;; ===========================================================================

(defn- config-value
  "Read `path` from the host config, or nil when the host config is absent."
  [path]
  (when-let [getf (resolve-fn 'hive-mcp.config.core/get-in-config)]
    (rescue nil (getf path))))

(defn- normalize-engine [x]
  (case (some-> x name str/lower-case)
    ("combinator" "wf-ir" "ir") :combinator
    ("legacy" "fsm")           :legacy
    nil))

(defn preferred-engine
  "Which engine the operator asked for: config.edn [:workflows :engine] >
   env HIVE_WORKFLOW_ENGINE > :legacy.

   :legacy is the default because it is what the host boots with today. A
   default of :combinator would mean installing this library silently changes
   the execution engine of every existing workflow."
  []
  (or (normalize-engine (config-value [:workflows :engine]))
      (normalize-engine (System/getenv "HIVE_WORKFLOW_ENGINE"))
      :legacy))

;;; ===========================================================================
;;; Boundary — the slot
;;; ===========================================================================

(defn- current-engine []
  (when-let [getf (resolve-fn 'hive-mcp.protocols.workflow/get-workflow-engine)]
    (rescue nil (getf))))

(defn run-store-dir
  "Where the installed engine keeps run state: config.edn
   [:workflows :run-store-dir] > env HIVE_WORKFLOW_RUN_DIR >
   $XDG_DATA_HOME/hive/workflow-runs (default ~/.local/share/hive/workflow-runs)."
  []
  (or (some-> (config-value [:workflows :run-store-dir]) str)
      (System/getenv "HIVE_WORKFLOW_RUN_DIR")
      (str (or (System/getenv "XDG_DATA_HOME")
               (str (System/getProperty "user.home") "/.local/share"))
           "/hive/workflow-runs")))

(defn- attach-durable-store!
  "Back the facade engine with a durable run store so its runs outlive the
   process, then prune its finished runs under the retention policy
   (config.edn [:workflows :run-retention] > env > defaults). Returns the
   attach report with :retention, or {:attached? false} on failure."
  []
  (rescue {:attached? false :reason :run-store/attach-failed}
          (let [report (wf-mcp/attach-run-store! (run-store/edn-dir-run-store (run-store-dir)))
                policy (retention/resolve-policy (config-value [:workflows :run-retention]))]
            (assoc report
                   :dir (run-store-dir)
                   :retention (rescue {:pruned [] :reason :run-retention/threw}
                                      (retention/prune-engine-runs! (wf-mcp/engine) policy
                                                                    (System/currentTimeMillis)))))))

(defn install!
  "Fill the host's active-engine slot with the CombinatorWorkflowEngine when the
   operator asked for it, backed by a durable run store. Idempotent. Returns
   what it did, always as data:
     {:installed? bool :engine kw :reason kw [:run-store {...}]}"
  []
  (let [want (preferred-engine)]
    (cond
      (not= :combinator want)
      {:installed? false :engine want :reason :not-requested}

      (not (compare-and-set! started? false true))
      {:installed? true :engine :combinator :reason :already :already? true}

      :else
      (let [prior (current-engine)]
        (reset! prior-engine (if (some? prior) prior ::none))
        (case (rescue :host-absent (wf-mcp/install!))
          :installed   {:installed? true :engine :combinator :reason :installed
                        :displaced (some-> prior class .getSimpleName)
                        :run-store (attach-durable-store!)}
          :host-absent (do (reset! started? false)
                           {:installed? false :engine want :reason :host-absent})
          (do (reset! started? false)
              {:installed? false :engine want :reason :install-failed}))))))

(defn stop!
  "Put back the engine install! displaced. Safe when never installed."
  []
  (when @started?
    (when-let [setf (resolve-fn 'hive-mcp.protocols.workflow/set-workflow-engine!)]
      (let [prior @prior-engine]
        (when-not (= ::none prior)
          (rescue nil (setf prior)))))
    (reset! prior-engine ::none)
    (reset! started? false))
  :stopped)

;;; ===========================================================================
;;; IAddon
;;; ===========================================================================

(defn- make-addon-record
  "Create the `hive.workflows.engine` IAddon. `hooks` is EMPTY by design: this
   addon's contribution is an effect on a host SLOT, and the hook router only
   routes data into keyed registries. install!/stop! carry the wiring, and
   stop! is what makes it reversible. Returns nil without the IAddon protocol."
  []
  (when (resolve-fn 'hive-addon.protocol/IAddon)
    (reify hive-addon.protocol/IAddon
      (addon-id [_] owner)
      (addon-type [_] :native)
      (capabilities [_] #{:workflow-engine})
      (initialize! [_ _config]
        (let [r (install!)]
          {:success? true :errors [] :metadata r}))
      (shutdown! [_] (stop!) nil)
      (tools [_] [])
      (schema-extensions [_] [])
      (excluded-tools [_] #{})
      (hooks [_] {})
      (health [_]
        ;; not-installed is HEALTHY when nobody asked for it; a doctor that
        ;; reports :down for an opt-in addon left off is noise that trains
        ;; readers to ignore it
        (cond
          @started?                        {:status :ok :details {:engine :combinator}}
          (= :legacy (preferred-engine))   {:status :ok :details {:engine :legacy
                                                                 :reason "not requested"}}
          :else                            {:status :down
                                            :details {:reason "requested but not installed"}})))))

(defn addon-ctor
  "Pure constructor for the `hive.workflows.engine` IAddon (config -> IAddon|nil).
   The mounter resolves this via :addon/init-fn; the host drives
   register!/initialize!, which runs install!."
  [_config]
  (make-addon-record))

(defn init-as-addon! [] (install!))
(defn init! [] (install!))
