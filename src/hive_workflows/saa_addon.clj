(ns hive-workflows.saa-addon
  "IAddon `hive.workflows.saa`: contributes the SAA :saa/plan-store and the
   :forge :saa/dispatch-mode as hook data under the `saa` hook namespace.

   Both fns are built by hive-workflows.saa-act over the :tools/invoke port the
   host injects under :runtime/ports at initialize!. Hooks are {} until that
   port arrives, and {} on a host whose SaaRegistryEntry lacks either Act
   variant. No hive-mcp namespace is required at compile time."
  (:require [hive-dsl.result :refer [rescue]]
            [hive-workflows.saa-act :as act]
            [hive-addon.protocol]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-workflows.saa-run :as saa-run]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def addon-id
  "The IAddon id, which the host also stamps as registry owner for routed hooks."
  "hive.workflows.saa")

(def ^:private owner-kw
  "Keyword projection of `addon-id` for the SaaRegistryEntry :owner field."
  (keyword addon-id))

(def act-variants
  "The SaaRegistryEntry variants this addon emits."
  #{:saa/plan-store :saa/dispatch-mode})

(defn- resolve-fn [sym] (rescue nil (requiring-resolve sym)))

(defn host-act-variants
  "The variant set of the host's hive-mcp.saa.types/SaaRegistryEntry, resolved
   at call time; nil when the host is absent."
  []
  (some-> (resolve-fn 'hive-mcp.saa.types/SaaRegistryEntry) deref :variants))

(defn read-json
  "Parse JSON `text` to a value with keyword keys through clojure.data.json,
   resolved at call time. Throws ex-info :saa/json-reader-absent when it is not
   on the classpath."
  [text]
  (if-let [read-str (resolve-fn 'clojure.data.json/read-str)]
    (read-str text :key-fn keyword)
    (throw (ex-info "clojure.data.json is not on the classpath"
                    {:error :saa/json-reader-absent}))))

(defn- entry
  "A SaaRegistryEntry value of `variant` with `fields`."
  [variant fields]
  (merge {:adt/type :SaaRegistryEntry :adt/variant variant :owner owner-kw} fields))

(defn readiness
  "Why hooks would be empty for `ports` on a host declaring `variants`:
   :ready, :no-tools-invoke-port, or :host-lacks-act-ports."
  [ports variants]
  (cond
    (not (ifn? (:tools/invoke ports)))            :no-tools-invoke-port
    (not (every? (set variants) act-variants))    :host-lacks-act-ports
    :else                                         :ready))

(defn act-hooks
  "Hook data for `ports` on a host whose SaaRegistryEntry declares `variants`.
   {} unless (readiness ports variants) is :ready; otherwise
   {:saa/plan-store    [plan-store entry]
    :saa/dispatch-mode [:forge dispatch-mode entry]}."
  [ports variants]
  (if (not= :ready (readiness ports variants))
    {}
    (let [p {:invoke (:tools/invoke ports) :read-json read-json}]
      {:saa/plan-store    [(entry :saa/plan-store {:store (act/store-plan-fn p)})]
       :saa/dispatch-mode [(entry :saa/dispatch-mode {:mode     :forge
                                                      :dispatch (act/forge-dispatch-fn p)})]})))

(def contribution-targets
  "Host tools the `saa` command group is contributed to: workflow (canonical)
   and analysis (the composite the host rebuilds on contribution), the same
   targets the belt addon uses."
  ["workflow" "analysis"])

(defn contribute-run!
  "Contribute the `saa` command group (`workflow saa run`, the thinker-path
   caller of :saa/run-workflow) to every tool in contribution-targets, emitting
   through `emit!` (default hive-workflows.saa-run/emit-fx!). Idempotent.
   Returns the targets."
  ([] (contribute-run! saa-run/emit-fx!))
  ([emit!]
   (doseq [t contribution-targets]
     (addon-cmds/contribute! t owner-kw (saa-run/contribution emit!)))
   contribution-targets))

(defn retract-run!
  "Retract everything contribute-run! contributed. Safe when nothing was."
  []
  (rescue nil (doseq [t contribution-targets] (addon-cmds/retract! t owner-kw)))
  nil)

(defn make-addon
  "A fresh `hive.workflows.saa` IAddon. `host-variants` is a 0-arity fn answering
   the host SaaRegistryEntry variant set (default host-act-variants).
   initialize! keeps (:runtime/ports config) and contributes the `saa` command
   group (the thinker-path caller of :saa/run-workflow, hive-workflows.saa-run)
   to every tool in `contribution-targets`; hooks answers act-hooks over the
   ports; shutdown! drops the ports and retracts the commands; health is :ok
   only when hooks are non-empty."
  ([] (make-addon host-act-variants))
  ([host-variants]
   (let [ports (atom nil)]
     (reify hive-addon.protocol/IAddon
       (addon-id [_] addon-id)
       (addon-type [_] :native)
       (capabilities [_] #{:saa-act})
       (initialize! [_ config]
         (reset! ports (:runtime/ports config))
         (contribute-run!)
         {:success? true :errors []})
       (shutdown! [_] (reset! ports nil) (retract-run!) nil)
       (tools [_] [])
       (schema-extensions [_] [])
       (excluded-tools [_] #{})
       (hooks [_] (act-hooks @ports (host-variants)))
       (health [_]
         (let [r (readiness @ports (host-variants))]
           (if (= :ready r)
             {:status :ok :details {:modes [:forge] :plan-store? true}}
             {:status :down :details {:reason r}})))))))

(defn addon-ctor
  "Constructor resolved by the mounter through :addon/init-fn: (config -> IAddon)."
  [_config]
  (make-addon))
