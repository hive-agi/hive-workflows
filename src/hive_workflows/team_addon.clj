(ns hive-workflows.team-addon
  "IAddon `hive.workflows.team`: persona teams that deliberate and vote, as
   `workflow team <verb>`.

     deliberate  run a team over a motion in the background     team question [artifact|artifact_path]
     poll        straw poll by a System One decision model      team question decider_url
     status      a deliberation's progress or result            id
     teams       stored teams
     personas    stored personas
     persona-add store a persona (EDN map)                      persona
     team-add    store a team (EDN map; members may be ids)     team"
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-addon.protocol]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-workflows.team.deliberate :as d]
            [hive-workflows.team.host :as host]
            [hive-workflows.team.store :as store]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def addon-id "hive.workflows.team")
(def ^:private owner (keyword addon-id))

(defn- resolve-fn [sym] (rescue nil (requiring-resolve sym)))

(defonce ^:private ports (atom nil))
(defonce ^:private runs (atom {}))

(defn- text [v error?]
  (cond-> {:type "text" :text (binding [*print-length* nil] (pr-str v))}
    error? (assoc :isError true)))

(defn- respond [res]
  (if (r/err? res) (text res true) (text (if (r/ok? res) (:ok res) res) false)))

(defn- need [params & ks]
  (let [missing (remove #(let [v (get params %)] (and v (not (and (string? v) (str/blank? v))))) ks)]
    (when (seq missing)
      (text {:error :team/missing-params :missing (mapv name missing)} true))))

(def ^:private artifact-cap 60000)

(defn- artifact [{:keys [artifact artifact_path]}]
  (or (when-not (str/blank? artifact) artifact)
      (when-not (str/blank? artifact_path)
        (let [s (rescue nil (slurp (io/file artifact_path)))]
          (when s (if (> (count s) artifact-cap) (subs s 0 artifact-cap) s))))))

(defn- config-value [path]
  (when-let [get-in-config (resolve-fn 'hive-mcp.config.core/get-in-config)]
    (rescue nil (get-in-config path))))

(defn decider-url [params]
  (or (not-empty (:decider_url params))
      (config-value [:team :decider-url])
      (not-empty (System/getenv "HIVE_DECIDER_URL"))))

(defn- overrides [team {:keys [rounds rule provider model]}]
  (cond-> team
    rounds                       (assoc :team/rounds (if (string? rounds) (parse-long rounds) rounds))
    (not (str/blank? rule))      (assoc :team/rule (keyword rule))
    (not (str/blank? provider))  (assoc :team/provider (keyword provider))
    (not (str/blank? model))     (assoc :team/model model)))

(defn- motion [params]
  (cond-> {:motion/question (:question params)}
    (artifact params)                (assoc :motion/artifact (artifact params))
    (not (str/blank? (:context params))) (assoc :motion/context (:context params))))

(defn- new-id [team-id] (str "delib-" (name team-id) "-" (System/currentTimeMillis)))

(defn- summarize [res]
  (if (r/ok? res)
    (let [{:keys [outcome rounds record]} (:ok res)]
      {:outcome (:tally/outcome outcome) :share (:tally/share outcome) :dissent (:tally/dissent outcome)
       :rounds (count rounds) :record record
       :ballots (mapv #(select-keys % [:ballot/member :ballot/vote :ballot/confidence :ballot/rationale :ballot/points])
                      (:ballots (peek rounds)))})
    res))

(defn- handle-deliberate [params]
  (or (need params :team :question)
      (let [loaded (store/load-team (:team params))]
        (if (r/err? loaded)
          (respond loaded)
          (let [team    (overrides (:ok loaded) params)
                id      (new-id (:team/id team))
                ports*  (host/host-ports {:invoke (:tools/invoke @ports), :team team, :id id, :cwd (or (not-empty (:cwd params)) (System/getProperty "user.dir")), :timeout-ms (:timeout_ms params), :spawner (:_caller_id params)})
                decider (host/http-decider {:url (decider-url params)})
                job     #(rescue (r/err :team/crashed {})
                           (d/deliberate ports* {:id id :team team :motion (motion params) :decider decider}))]
            (swap! runs assoc id {:status :running :team (:team/id team) :started (System/currentTimeMillis)})
            (if (true? (:wait params))
              (let [res (job)]
                (swap! runs assoc id {:status :done :result (summarize res)})
                (text (assoc (summarize res) :id id) (r/err? res)))
              (do (future (let [res (job)] (swap! runs assoc id {:status :done :result (summarize res)})))
                  (text {:id id :team (:team/id team) :members (mapv :persona/id (:team/members team))
                         :decider (some? decider)
                         :hint (str "poll: workflow team status id=" id)} false))))))))

(defn- handle-poll [params]
  (or (need params :team :question)
      (let [loaded (store/load-team (:team params))]
        (if (r/err? loaded)
          (respond loaded)
          (let [team (overrides (:ok loaded) params)
                res  (d/poll (host/host-ports {:invoke (:tools/invoke @ports), :team team, :id (new-id (:team/id team)), :spawner (:_caller_id params)})
                             {:team team :motion (motion params) :decider (host/http-decider {:url (decider-url params)})})]
            (respond (if (r/ok? res)
                       (r/ok {:outcome (get-in res [:ok :tally :tally/outcome])
                              :tally (get-in res [:ok :tally])
                              :ballots (get-in res [:ok :ballots])})
                       res)))))))

(defn- handle-status [params]
  (or (need params :id)
      (if-let [run (get @runs (:id params))]
        (text (assoc run :id (:id params)) false)
        (text {:error :team/unknown-run :known (vec (keys @runs))} true))))

(defn- read-map [x] (cond (map? x) x (string? x) (rescue nil (edn/read-string x))))

(defn- handle-persona-add [params]
  (or (need params :persona)
      (respond (store/save-persona! (read-map (:persona params))))))

(defn- handle-team-add [params]
  (or (need params :team)
      (respond (store/save-team! (read-map (:team params))))))

(def team-params
  {"team"          {:type "string" :description "[team deliberate|poll] Stored team id (e.g. design-council, doc-review, constitutional-review, code-swat) or an inline EDN team map. [team team-add] EDN team map."}
   "question"      {:type "string" :description "[team deliberate|poll] The motion: what the team decides."}
   "artifact"      {:type "string" :description "[team deliberate|poll] The text under review."}
   "artifact_path" {:type "string" :description "[team deliberate|poll] File whose text is under review (first 60k chars)."}
   "context"       {:type "string" :description "[team deliberate|poll] Background every member reads."}
   "rounds"        {:type "integer" :description "[team deliberate] Round cap override (1-5)."}
   "rule"          {:type "string" :description "[team deliberate|poll] majority | supermajority | unanimous | weighted."}
   "provider"      {:type "string" :description "[team deliberate] Ling provider for members without one (e.g. claude, kimi)."}
   "model"         {:type "string" :description "[team deliberate] Model for members without one."}
   "decider_url"   {:type "string" :description "[team deliberate|poll] Jev-compatible System One endpoint (e.g. http://127.0.0.1:8017, Rizzo Flow). Default config [:team :decider-url] or HIVE_DECIDER_URL. Types each vote; without it votes come from each member's BALLOT line."}
   "cwd"           {:type "string" :description "[team deliberate] Working directory the members run in."}
   "wait"          {:type "boolean" :description "[team deliberate] Block until decided (default false: background)."}
   "id"            {:type "string" :description "[team status] Deliberation id."}
   "persona"       {:type "string" :description "[team persona-add] EDN persona map {:persona/id :persona/title :persona/charter :persona/weight :persona/lens {:memory [...] :ingest [{:query :project-id}]}}."}})

(def contribution
  {"team"
   {:handler {:deliberate  handle-deliberate
              :poll        handle-poll
              :status      handle-status
              :teams       (fn [_] (text (store/list-teams) false))
              :personas    (fn [_] (text (store/list-personas) false))
              :persona-add handle-persona-add
              :team-add    handle-team-add}
    :params  team-params
    :description (str "Persona teams that deliberate and vote. Each persona reads its own lens first "
                      "(memory searches, ingested corpora by topic), then round 1 is independent judgement "
                      "with private confidence, later rounds show each member the others' ballots until the "
                      "votes settle; the tally (majority, supermajority, unanimous, weighted) becomes a "
                      "decision memory and progress goes to hivemind. A System One model (decider_url) can "
                      "type the votes, or run a straw poll with no reviews written. "
                      "deliberate, poll, status, teams, personas, persona-add, team-add.")}})

(defonce ^:private installed? (atom false))

(def contribution-targets ["workflow"])

(defn install! []
  (let [reg-schema! (resolve-fn 'hive-mcp.extensions.registry/register-schema!)]
    (doseq [t contribution-targets]
      (addon-cmds/contribute! t owner contribution)
      (when reg-schema! (rescue nil (reg-schema! t team-params))))
    (reset! installed? true)
    {:registered ["team"] :tools contribution-targets}))

(defn stop! []
  (rescue nil (doseq [t contribution-targets] (addon-cmds/retract! t owner)))
  (reset! installed? false)
  :stopped)

(defn make-addon []
  (reify hive-addon.protocol/IAddon
    (addon-id [_] addon-id)
    (addon-type [_] :native)
    (capabilities [_] #{:workflow-team})
    (initialize! [_ config]
      (reset! ports (:runtime/ports config))
      {:success? true :errors [] :metadata (install!)})
    (shutdown! [_] (stop!) (reset! ports nil) nil)
    (tools [_] [])
    (schema-extensions [_] [])
    (excluded-tools [_] #{})
    (hooks [_] {})
    (health [_]
      {:status  (if @installed? :ok :down)
       :details {:invoke? (ifn? (:tools/invoke @ports))
                 :runs    (count @runs)}})))

(defn addon-ctor [_config] (make-addon))
