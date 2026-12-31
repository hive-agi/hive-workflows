(ns hive-workflows.team.host
  "Boundary: ITeamPorts over the host. Lens via memory/ingest search through the
   :tools/invoke port, rounds via ling-wave, progress via hivemind, the decision
   as a memory entry; IDecider over HTTP. Host namespaces are soft-resolved."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-workflows.team.decide :as decide]
            [hive-workflows.team.deliberate :as d]
            [hive-workflows.team.report :as report]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- resolve-fn [sym] (rescue nil (requiring-resolve sym)))

(defn- read-json [s]
  (when-let [read-str (resolve-fn 'clojure.data.json/read-str)]
    (rescue nil (read-str s :key-fn keyword))))

(defn- write-json [v]
  (when-let [write-str (resolve-fn 'clojure.data.json/write-str)]
    (write-str v)))

(defn- invoke-json [invoke tool args]
  (let [res (rescue nil (invoke tool args))]
    (read-json (if (map? res) (:text res) (str res)))))

(def ^:private excerpt-chars 900)

(defn- excerpt [s]
  (let [t (str/trim (str s))]
    (if (> (count t) excerpt-chars) (str (subs t 0 excerpt-chars) "...") t)))

(defn memory-context
  "Top memory entries for `query`, with content."
  [invoke query]
  (let [hits (:results (invoke-json invoke "memory" {:command "search", :query query, :limit 3, :exclude_tags ["team-deliberation"]}))
        ids  (vec (keep :id hits))]
    (when (seq ids)
      (for [e (:entries (invoke-json invoke "memory" {:command "batch-get" :ids ids}))]
        {:source :memory :ref (str (:id e)) :text (excerpt (:content e))}))))

(defn- in-corpus? [project-id chunk]
  (or (nil? project-id)
      (some #{(str "scope:project:" project-id)} (get-in chunk [:metadata :tags]))))

(defn ingest-context
  "Top chunks of the corpus `project-id` for `query`. Over-fetches and keeps only
   the corpus's own chunks."
  [invoke {:keys [query project-id]}]
  (let [hits (invoke-json invoke "memory" (cond-> {:command "ingest search" :query query :limit 12}
                                            project-id (assoc :project-id project-id)))]
    (->> (if (sequential? hits) hits [])
         (filter #(in-corpus? project-id %))
         (take 3)
         (map (fn [c] {:source :ingest
                       :ref    (str (or (get-in c [:metadata :url]) (:id c)))
                       :text   (excerpt (:content c))})))))

(defn lens-context [invoke persona]
  (let [{:keys [memory ingest]} (:persona/lens persona)]
    (vec (concat (mapcat #(memory-context invoke %) memory)
                 (mapcat #(ingest-context invoke %) ingest)))))

(defn- member-index [ling-id]
  (when-let [i (some-> ling-id (str/last-index-of "-m"))]
    (rescue nil (Long/parseLong (subs ling-id (+ i 2))))))

(def default-provider {:provider :claude :model "claude-haiku-5-5" :tier :frontier})

(defn provider-spec [team persona cwd]
  (let [provider (or (:persona/provider persona) (:team/provider team))
        model    (or (:persona/model persona) (:team/model team))]
    (merge (if provider
             (cond-> {:provider provider :tier (if model :frontier :cheap)} model (assoc :model model))
             default-provider)
           {:cwd cwd})))

(defn wave-step
  "The ling-wave plan step for one round: one member per task, zipped onto its
   provider; :spawner names the coordinator the members report to."
  [{:keys [team cwd timeout-ms run-id tasks spawner]}]
  (cond-> {:tasks           (mapv :prompt tasks)
           :providers       (mapv #(provider-spec team (:persona %) cwd) tasks)
           :strategy        "zip"
           :deadline-policy :sliding
           :title           (str "team " (name (:team/id team)) ": " run-id)
           :timeout-ms      timeout-ms}
    (not (str/blank? spawner)) (assoc :spawner spawner)))

(defn member-results
  "member -> final text for one round's WAVE-RESULT (what ling-wave-fn returns),
   matching each outcome to its task by the member index in its ling id. Every
   backend, the OAuth one included (hive-agent #148), carries the text at
   [:result :result]; a bare string result is accepted too."
  [tasks wave-result]
  (into {}
        (keep (fn [o]
                (when-let [i (member-index (:ling-id o))]
                  (when-let [task (get tasks i)]
                    [(:member task) (or (get-in o [:result :result])
                                        (when (string? (:result o)) (:result o)))]))))
        (:outcomes wave-result)))

(defn- run-wave [{:keys [run-id tasks] :as round}]
  (let [wave-fn (resolve-fn 'hive-workflows.belt.run/ling-wave-fn)]
    (member-results tasks (when wave-fn (wave-fn (wave-step round) run-id)))))

(defn shout-args
  "hivemind shout params for a deliberation event: scoped to the members'
   project through their working directory, and addressed to the coordinator
   that launched the team when one is known, so no other coordinator reads it."
  [{:keys [agent-id event-type message directory to]}]
  (cond-> {:command    "hivemind shout"
           :agent_id   agent-id
           :event_type event-type
           :message    message}
    (not (str/blank? directory)) (assoc :directory directory)
    (not (str/blank? to))        (assoc :to to)))

(defrecord HostPorts [invoke team id cwd timeout-ms spawner]
  d/ITeamPorts
  (gather [_ persona] (if invoke (lens-context invoke persona) []))
  (convene [_ round tasks]
    (run-wave {:team team :cwd cwd :timeout-ms timeout-ms :run-id (str id "-r" round)
               :tasks tasks :spawner spawner}))
  (announce [_ event]
    (when invoke
      (rescue nil
        (invoke "swarm" (shout-args {:agent-id   (str "team:" id)
                                     :event-type (if (= :team/decided (:event event)) "completed" "progress")
                                     :message    (report/event-line event)
                                     :directory  cwd
                                     :to         spawner})))))
  (record [_ deliberation]
    (when invoke
      (let [res (invoke-json invoke "memory"
                             {:command "add", :type "decision", :async false, :duration "long", :directory cwd, :tags ["team-deliberation" "unverified-opinion" (str "team:" (name (get-in deliberation [:team :team/id]))) (str "outcome:" (name (get-in deliberation [:outcome :tally/outcome])))], :content (report/decision-markdown (assoc deliberation :titles (d/titles team)))})]
        (some-> res :id str)))))

(defn host-ports
  "HostPorts for one deliberation. `spawner` is the launching coordinator's id:
   the members report to it and the team's shouts are addressed to it."
  [{:keys [invoke team id cwd timeout-ms spawner]}]
  (->HostPorts invoke team id cwd (or timeout-ms 600000) (when-not (str/blank? spawner) spawner)))

(defrecord HttpDecider [url api-key timeout-ms]
  decide/IDecider
  (system-one [_ request]
    (rescue nil
      (let [client (java.net.http.HttpClient/newHttpClient)
            body   (write-json (assoc request :model "rizzo-latest"))
            req    (-> (java.net.http.HttpRequest/newBuilder (java.net.URI/create (str url "/v1/systemone")))
                       (.timeout (java.time.Duration/ofMillis timeout-ms))
                       (.header "Content-Type" "application/json")
                       (cond-> api-key (.header "Authorization" (str "Bearer " api-key)))
                       (.POST (java.net.http.HttpRequest$BodyPublishers/ofString body))
                       (.build))
            resp   (.send client req (java.net.http.HttpResponse$BodyHandlers/ofString))]
        (when (= 200 (.statusCode resp))
          (read-json (.body resp)))))))

(defn- strip-trailing-slashes [s]
  (if (str/ends-with? s "/") (recur (subs s 0 (dec (count s)))) s))

(defn http-decider
  "An IDecider on a Jev-compatible endpoint, nil when `url` is blank."
  [{:keys [url api-key timeout-ms]}]
  (when-not (str/blank? url)
    (->HttpDecider (strip-trailing-slashes url) api-key (or timeout-ms 30000))))
