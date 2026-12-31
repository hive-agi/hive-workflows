(ns hive-workflows.team.store-host-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-schemas.test :as hst]
            [hive-workflows.team.host :as host]
            [hive-workflows.team.report :as report]
            [hive-workflows.team.schema :as s]
            [hive-workflows.team.store :as store]))

(defn- temp-root []
  (str (doto (java.io.File/createTempFile "team-store" "") (.delete) (.mkdirs))))

(deftest every-bundled-team-loads-as-a-valid-team
  (binding [store/*user-root* (temp-root)]
    (doseq [id (:teams store/bundled)]
      (let [res (store/load-team id)]
        (is (r/ok? res) (str id " " (pr-str res)))
        (is (s/valid-team? (:ok res)) id)))))

(deftest a-reference-with-overrides-keeps-the-base-persona
  (binding [store/*user-root* (temp-root)]
    (let [team (:ok (store/load-team "constitutional-review"))
          j2   (some #(when (= :jurist-2 (:persona/id %)) %) (:team/members team))]
      (is (= "Second jurist" (:persona/title j2)))
      (is (= 2.0 (:persona/weight j2)))
      (is (= "topic:constitution" (get-in j2 [:persona/lens :ingest 0 :project-id]))))))

(deftest saved-personas-and-teams-shadow-the-bundled-ones
  (binding [store/*user-root* (temp-root)]
    (is (r/ok? (store/save-persona! {:persona/id :lawyer :persona/title "Lawyer" :persona/charter "Read contracts."})))
    (is (r/ok? (store/save-team! {:team/id :legal :team/title "Legal" :team/rule :majority
                                  :team/members [:lawyer :skeptic]})))
    (is (= ["Lawyer" "Devil's advocate"] (mapv :persona/title (:team/members (:ok (store/load-team "legal"))))))
    (is (some #{"lawyer"} (map (comp name :persona/id) (store/list-personas))))))

(deftest unknown-references-and-invalid-personas-are-refused
  (binding [store/*user-root* (temp-root)]
    (is (= :team/unknown-persona (:error (store/save-team! {:team/id :x :team/title "X" :team/rule :majority
                                                           :team/members [:nobody]}))))
    (is (r/err? (store/save-persona! {:persona/id :x})))
    (is (r/err? (store/load-team "no-such-team")))
    (is (r/ok? (store/load-team "{:team/id :inline :team/title \"Inline\" :team/rule :majority :team/members [:editor]}")))))

(defn- stub-invoke [calls]
  (fn [tool args]
    (swap! calls conj [tool (:command args)])
    {:type "text"
     :text (case (:command args)
             "search"        "{\"results\":[{\"id\":\"m1\"}]}"
             "batch-get"     "{\"entries\":[{\"id\":\"m1\",\"content\":\"a prior decision\"}]}"
             "ingest search" (str "[{\"id\":\"c1\",\"content\":\"Art. 5 equality\",\"metadata\":{\"tags\":[\"scope:project:topic:constitution\"],\"url\":\"cf88\"}},"
                                  "{\"id\":\"c2\",\"content\":\"kimi docs\",\"metadata\":{\"tags\":[\"scope:project:topic:web-crawl\"]}}]")
             "{}")}))

(deftest a-lens-reads-memory-and-only-its-own-corpus
  (let [calls (atom [])
        ctx   (host/lens-context (stub-invoke calls)
                                 {:persona/lens {:memory ["q"] :ingest [{:query "rights" :project-id "topic:constitution"}]}})]
    (is (= [[:memory "m1" "a prior decision"] [:ingest "cf88" "Art. 5 equality"]]
           (mapv (juxt :source :ref :text) ctx)))
    (is (= [["memory" "search"] ["memory" "batch-get"] ["memory" "ingest search"]] @calls))))

(deftest members-run-on-their-own-provider-or-the-teams
  (let [team {:team/provider :kimi}]
    (is (= {:provider :kimi :tier :cheap :cwd "/w"} (host/provider-spec team {} "/w")))
    (is (= {:provider :claude :model "claude-opus-5-5" :tier :frontier :cwd "/w"}
           (host/provider-spec team {:persona/provider :claude :persona/model "claude-opus-5-5"} "/w")))
    (is (= (assoc host/default-provider :cwd "/w") (host/provider-spec {} {} "/w")))))

(deftest wave-member-ids-map-back-to-their-task
  (is (= 0 (#'host/member-index "wave-d1b45fd4-m0")))
  (is (= 12 (#'host/member-index "wave-abc-m12")))
  (is (nil? (#'host/member-index "nope"))))

(deftest a-blank-decider-url-is-no-decider
  (is (nil? (host/http-decider {:url ""})))
  (is (= "http://h:8017" (:url (host/http-decider {:url "http://h:8017//"})))))

(def ^:private ShoutInput
  [:map [:agent-id [:string {:min 1}]] [:event-type [:enum "progress" "completed"]]
   [:message :string] [:directory [:maybe :string]]])

(defn- shout-law [{:keys [directory agent-id]} out]
  (and (= "hivemind shout" (:command out))
       (= agent-id (:agent_id out))
       (= (when-not (str/blank? directory) directory) (:directory out))))

(hst/deftrifecta-from-schema shout-args-contract
  #'host/shout-args
  {:in ShoutInput
   :out [:map [:command :string] [:agent_id :string] [:event_type :string] [:message :string]
         [:directory {:optional true} :string]]
   :rel shout-law
   :num-tests 40
   :seed 0
   :n-cases 6})

(deftest every-team-shout-is-scoped-to-the-members-project
  (let [sent  (atom [])
        cwd   "/r/PP/hive/hive-agent"
        ports (host/host-ports {:invoke (fn [tool args] (swap! sent conj [tool args]) {:type "text" :text "{}"})
                                :team {:team/id :t} :id "d1" :cwd cwd})]
    (doseq [e [{:event :team/convened :deliberation/id "d1" :team/id :t :members [:a] :rounds 2}
               {:event :team/round :deliberation/id "d1" :round 1 :outcome :approve :votes {:a :approve}}
               {:event :team/decided :deliberation/id "d1" :outcome :approve :record "m1"}]]
      (hive-workflows.team.deliberate/announce ports e))
    (is (= 3 (count @sent)))
    (is (every? (fn [[tool args]] (and (= "swarm" tool) (= cwd (:directory args)))) @sent))))

(def ^:private Event
  [:multi {:dispatch :event}
   [:team/convened [:map [:event [:= :team/convened]] [:deliberation/id :string] [:team/id :keyword]
                    [:members [:vector :keyword]] [:rounds :int]]]
   [:team/round [:map [:event [:= :team/round]] [:deliberation/id :string] [:round :int]
                 [:outcome s/Outcome] [:votes [:map-of :keyword s/Vote]]]]
   [:team/decided [:map [:event [:= :team/decided]] [:deliberation/id :string] [:outcome s/Outcome]
                   [:record [:maybe :string]]]]])

(defn- event-law [e out]
  (and (str/includes? out (:deliberation/id e))
       (or (not= :team/decided (:event e)) (str/includes? out (name (:outcome e))))))

(hst/deftrifecta-from-schema event-line-contract
  #'report/event-line
  {:in Event
   :out :string
   :rel event-law
   :num-tests 40
   :seed 0
   :n-cases 6})
