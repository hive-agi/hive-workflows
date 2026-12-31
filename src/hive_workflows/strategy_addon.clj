(ns hive-workflows.strategy-addon
  "Contributes the workflow :method dispatch strategies (dag-wave, saa,
   forge-belt) plus the :method / :default-method plan fields into hive-mcp's
   generic strategy-registry + plan field-registry. Self-wired via
   requiring-resolve (no hive-mcp compile dependency); discovered via
   META-INF/hive-addons and started through init-as-addon!."
  (:require [hive-dsl.result :as result :refer [rescue]]
            [hive-workflows.method :as method]
            [hive-spi.workflow.strategy :as spi]
            [hive-addon.protocol]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private owner
  "Registry owner key: the IAddon id string. The host stamps exactly this value as
   owner when it routes `(hooks)`, so the hooks path and install!'s direct path
   address ONE owner and either shutdown reaps both."
  "hive.workflows.strategy")

(def ^:private owner-kw
  "Keyword projection of `owner` — WorkflowStrategyEntry declares :owner keyword?."
  (keyword owner))

(defn- resolve-fn [sym] (rescue nil (requiring-resolve sym)))

;; =============================================================================
;; Dispatch adapters: normalized plan -> concrete hive-mcp runner.
;; opts carries runtime :resources; each returns a hive-dsl Result.
;; =============================================================================

(def ^:private strategies
  "method-key -> IDispatchStrategy record (HWF2-M4). Sourced from hive-workflows.method."
  method/strategies)

;; =============================================================================
;; Plan fields (plan-field OCP seam): :method per-step + :default-method plan
;; =============================================================================

(defn- kw-coerce [v] (if (string? v) (keyword v) v))

(defn- registered-methods []
  (if-let [all (resolve-fn 'hive-mcp.workflows.strategy-registry/all-methods)]
    (set (rescue nil (all)))
    #{}))

(defn- validate-method
  "Reject a :method not present in the strategy registry."
  [v]
  (when-not (contains? (registered-methods) v)
    {:error :plan/unknown-method :method v}))

(def ^:private field-specs
  [{:scope :step :key :method :owner owner-kw
    :normalize kw-coerce :default-from :default-method :validate validate-method}
   {:scope :plan :key :default-method :owner owner-kw :normalize kw-coerce}])

(defn hooks
  "IAddon hook data — the OCP contribution surface. Keys are NAMESPACED KEYWORDS:
   the host routes every hook key through (namespace k), which throws on a String.

   :wf/strategy      — vector of WorkflowStrategyEntry; the strategy-registry
                       accepts one entry or a vector of them.
   :plan/<field-key> — ONE plan field-spec per key, because
                       field-registry/register-by-key! takes a single spec."
  []
  (into {:wf/strategy (mapv (fn [[m s]]
                              (spi/workflow-strategy-entry :wf/strategy
                                {:method m :strategy s :owner owner-kw}))
                            strategies)}
        (map (fn [spec] [(keyword "plan" (name (:key spec))) spec]))
        field-specs))

;; =============================================================================
;; Lifecycle
;; =============================================================================

(defonce ^:private started? (atom false))

(declare stop!)

(defn install!
  "Register this addon's contributions by walking `(hooks)` and routing each key
   the way the host routes it — for hosts that do not route IAddon hooks.
   Idempotent, and safe alongside the hooks path: both stamp `owner`.
   A failed registration rolls back both owner-scoped registries and permits retry."
  []
  (if-not (compare-and-set! started? false true)
    {:registered [] :total 0 :already? true}
    (try
      (let [reg-wf!    (resolve-fn 'hive-mcp.workflows.strategy-registry/register-by-key!)
            reg-field! (resolve-fn 'hive-mcp.plan.field-registry/register-by-key!)
            h          (hooks)
            entries    (:wf/strategy h)
            methods    (when reg-wf!
                         (reg-wf! owner :wf/strategy entries)
                         (mapv :method entries))
            fields     (when reg-field!
                         (vec (for [[k spec] h :when (= "plan" (namespace k))]
                                (do (reg-field! owner k spec) (:key spec)))))]
        {:registered (into (vec methods) fields)
         :total      (+ (count methods) (count fields))})
      (catch Throwable t
        (stop!)
        {:error :strategy-addon/registration-failed
         :message (ex-message t)
         :registered [] :total 0}))))

(defn stop!
  "Deregister everything this addon owns. Idempotent."
  []
  (rescue nil (when-let [f (resolve-fn 'hive-mcp.workflows.strategy-registry/deregister-by-owner!)]
                (f owner)))
  (rescue nil (when-let [f (resolve-fn 'hive-mcp.plan.field-registry/deregister-by-owner!)]
                (f owner)))
  (reset! started? false)
  :stopped)

(defn- make-addon-record
  "Create the `hive.workflows.strategy` IAddon (hive-addon.protocol/IAddon).

   Contributions are published as hook DATA through `hooks`, which a routing host
   applies itself; initialize! additionally runs install! (idempotent, same owner)
   so a host that does not route hooks still gets them. shutdown! delegates to
   stop!. Returns nil when the IAddon protocol is off the classpath."
  []
  (when (resolve-fn 'hive-addon.protocol/IAddon)
    (reify hive-addon.protocol/IAddon
      (addon-id [_] owner)
      (addon-type [_] :native)
      (capabilities [_] #{:workflow-method})
      (initialize! [_ _config]
        (let [r (install!)]
          (cond
            (:already? r) {:success? true :already-initialized? true}
            (:error r) {:success? false :errors [r] :metadata r}
            :else {:success? true :errors [] :metadata r})))
      (shutdown! [_] (stop!) nil)
      (tools [_] [])
      (schema-extensions [_] [])
      (excluded-tools [_] #{})
      (hooks [_] (hooks))
      (health [_]
        (if @started?
          {:status :ok :details {}}
          {:status :down :details {:reason "not installed"}})))))

(defn addon-ctor
  "Pure constructor for the `hive.workflows.strategy` IAddon —
   (config -> IAddon | nil). The mounter (hive-addon.mount.compose) resolves
   this via :addon/init-fn; the host then drives register!/initialize! (which
   runs install!). Returns nil when the IAddon protocol is absent. Additive:
   the self-registering init-as-addon! path stays for the legacy hive-mcp loader."
  [_config]
  (make-addon-record))

(defn init-as-addon! [] (install!))
(defn init! [] (install!))