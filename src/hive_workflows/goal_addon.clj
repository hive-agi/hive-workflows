(ns hive-workflows.goal-addon
  "IAddon: contributes goal-directed workflow verbs into the hive-mcp `swarm`
   consolidated tool via the extension registry.

     swarm goal-plan   — dry-run soundness-checked Plan-EDN from a GoalSpec
                         (author=true persists through the author path)
     swarm goal-run    — author + execute a synthesized workflow against live
                         agents (real :method dispatch)
     swarm goal-schema — project the GoalSpec contract for zero-source authoring

   Handlers delegate to the hive-workflows.mcp facade (pure Result values) and
   pr-str-shape MCP `{:content [{:type \"text\" :text ...}]}` responses — no JSON
   dependency. Reaches hive-mcp registry fns by requiring-resolve — no hive-mcp
   compile dependency; install!/stop! degrade to a no-op when the host is absent.
   Idempotent."
  (:require [clojure.edn :as edn]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-workflows.mcp :as wmcp]
            [hive-addon.protocol]
            [hive-addon.registry.commands :as addon-cmds]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private owner :hive.workflows.goal)
(def ^:private tool "swarm")

(defn- resolve-fn [sym] (rescue nil (requiring-resolve sym)))

;;; ---------------------------------------------------------------------------
;;; MCP response shaping — pr-str EDN text (matches analysis-bridge contract)
;;; ---------------------------------------------------------------------------

(defn- text-response
  ([v] (text-response v false))
  ([v error?]
   (cond-> {:content [{:type "text" :text (pr-str v)}]}
     error? (assoc :isError true))))

(defn- err-response [msg]
  (text-response {:error :goal/bad-input :message msg} true))

(defn- ->response
  "Bridge a facade Result to an MCP response: ok -> its payload; err -> the error
   map with :isError true; a bare value -> itself."
  [res]
  (cond
    (r/ok? res)  (text-response (:ok res))
    (r/err? res) (text-response res true)
    :else        (text-response res)))

;;; ---------------------------------------------------------------------------
;;; Param parsing
;;; ---------------------------------------------------------------------------

(def ^:private bad-edn ::bad-edn)

(defn- read-edn
  "Parse an EDN param that may arrive as a map (passed through) or string.
   Returns the bad-edn sentinel on nil / unparseable input."
  [x]
  (cond
    (map? x)    x
    (string? x) (rescue bad-edn (edn/read-string x))
    :else       bad-edn))

(defn- goal-opts [params vi]
  (cond-> {:author?        (boolean (:author params))
           :default-method (some-> (:default_method params) keyword)
           :predicates     (into #{} (map keyword) (:predicates params))
           :directory      (:directory params)
           :materialize?   (boolean (:materialize params))}
    (some? vi) (assoc :verb-index vi)))

;;; ---------------------------------------------------------------------------
;;; Command handlers
;;; ---------------------------------------------------------------------------

(defn- with-goal-spec
  "Parse :goal_spec + optional :verb_index, then call `f` with [goal-spec opts],
   or return a loud err-response for malformed input. Shared by plan / run."
  [verb params f]
  (let [gs     (read-edn (:goal_spec params))
        vi-raw (:verb_index params)
        vi     (when (some? vi-raw) (read-edn vi-raw))]
    (cond
      (= bad-edn gs)
      (err-response (str verb " requires :goal_spec — a GoalSpec {:goal #{facts} "
                        ":init #{facts}} as an EDN string or map. Call `swarm goal-schema`."))
      (or (= bad-edn vi) (and (some? vi-raw) (not (map? vi))))
      (err-response (str verb " :verb_index must be an EDN map verb-id -> "
                        "{:requires :provides :deletes :cost}."))
      :else (f gs (goal-opts params vi)))))

(defn- plan-goal-handler [params]
  (with-goal-spec "goal-plan" params
    (fn [gs opts] (->response (wmcp/plan-goal gs opts)))))

(defn- goal-run-handler [params]
  (with-goal-spec "goal-run" params
    (fn [gs opts] (->response (wmcp/goal-run gs opts)))))

(defn- goal-schema-handler [_params]
  (->response (wmcp/goal-schema)))

;;; ---------------------------------------------------------------------------
;;; Contribution payload
;;; ---------------------------------------------------------------------------

(def ^:private goal-params
  {"goal_spec"      {:type "string"
                     :description (str "GoalSpec as EDN (goal-plan/goal-run): {:goal #{facts} "
                                       ":init #{facts} :max-depth? :opaque?}. Each fact is a "
                                       "[:namespaced/kw args...] tuple. Call `swarm goal-schema` "
                                       "for the contract + example.")}
   "verb_index"     {:type "string"
                     :description (str "Verb effect-ontology index as an EDN map verb-id -> "
                                       "{:requires :provides :deletes :cost} (goal-plan/goal-run). "
                                       "Omit to plan over the live verb federation \u2014 but note it "
                                       "currently declares NO effect ontology, so an omitted index "
                                       "yields :goal/no-plan with :cause :goal/no-ontology. Pass an "
                                       "explicit index until verbs register :requires/:provides.")}
   "author"         {:type "boolean"
                     :description (str "goal-plan: when true, persist the compiled workflow through "
                                       "the author path (fail-loud on unsound/unknown refs). "
                                       "Default false = dry-run cert. (goal-run always authors.)")}
   "default_method" {:type "string"
                     :description "Dispatch method stamped on every compiled goal step; default dag-wave."}
   "materialize"    {:type "boolean"
                     :description (str "goal-run: lower the plan to kanban cards first and bound "
                                       "dispatch to exactly those cards. Without it a dag-wave step "
                                       "is refused (:wf/dag-unbounded) instead of draining the board.")}
   "predicates"     {:type "array" :items {:type "string"}
                     :description "Named predicates available at run time (goal-plan author / goal-run)."}})

(def ^:private goal-commands
  {"goal-plan"   {:handler plan-goal-handler
                  :params  goal-params
                  :description (str "Goal-directed synthesis: a soundness-checked Plan-EDN from a "
                                    "GoalSpec (dry-run cert; author=true persists). Reaches :goal "
                                    "facts from :init via the verb effect-ontology.")}
   "goal-run"    {:handler goal-run-handler
                  :params  goal-params
                  :description (str "Goal-directed EXECUTION: author + run a synthesized workflow "
                                    "against live agents (real :method dispatch). The "
                                    "self-writing-workflow verb.")}
   "goal-schema" {:handler goal-schema-handler
                  :params  {}
                  :description (str "Project the GoalSpec contract (JSON-Schema + example + how-to) "
                                    "for zero-source-read goal authoring.")}})

;;; ---------------------------------------------------------------------------
;;; Lifecycle
;;; ---------------------------------------------------------------------------

(defonce ^:private started? (atom false))

(defn install!
  "Contribute the goal verbs + their schema params into the host `swarm` tool.
   Idempotent. Returns {:registered [cmd ...] :total n} on success, or
   {:already? true} on a repeat call.

   There is no {:host-absent true} answer any more. The command store is
   hive-addon.registry.commands, a leaf library this addon already depends on,
   so contributing cannot fail for want of a host. register-schema! IS
   host-only and stays soft-resolved: with no hive-mcp the commands are still
   contributed, their schema params simply go unadvertised."
  []
  (let [reg-schema! (resolve-fn 'hive-mcp.extensions.registry/register-schema!)]
    (if-not (compare-and-set! started? false true)
      {:registered [] :total 0 :already? true}
      (do
        (addon-cmds/contribute! tool owner goal-commands)
        (when reg-schema! (reg-schema! tool goal-params))
        {:registered (vec (keys goal-commands)) :total (count goal-commands)}))))

(defn stop!
  "Retract this addon's contributed commands from the host `swarm` tool.
   Idempotent. Schema params are left registered (the registry has no per-addon
   schema retract)."
  []
  (rescue nil (addon-cmds/retract! tool owner))
  (reset! started? false)
  :stopped)

(defn- make-addon-record
  "Create the `hive.workflows.goal` IAddon (hive-addon.protocol/IAddon).
   All host wiring runs inside initialize! via install! (idempotent, host-absent
   safe); shutdown! delegates to stop!. Returns nil when the IAddon protocol is
   off the classpath.

   `hooks` is EMPTY because this addon contributes COMMANDS, and the host's hook
   router has no command route: init-addon! dispatches :multi/*, :saa/*, :plan/*,
   :wf/* and :op-schema/*, and commands instead go through
   extensions.registry/contribute-commands!. Moving them behind a hook key waits
   on the host-side delegation tracked separately."
  []
  (when (resolve-fn 'hive-addon.protocol/IAddon)
    (reify hive-addon.protocol/IAddon
      (addon-id [_] "hive.workflows.goal")
      (addon-type [_] :native)
      (capabilities [_] #{:workflow-goal})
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
  "Pure constructor for the `hive.workflows.goal` IAddon —
   (config -> IAddon | nil). The mounter (hive-addon.mount.compose) resolves
   this via :addon/init-fn; the host then drives register!/initialize! (which
   runs install!). Returns nil when the IAddon protocol is absent. Additive:
   the self-registering init-as-addon! path stays for the legacy hive-mcp loader."
  [_config]
  (make-addon-record))

(defn init-as-addon! [] (install!))
(defn init! [] (install!))