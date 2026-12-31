(ns hive-workflows.team.spawner-test
  "Waves launched by a workflow report to the coordinator that launched it, and
   a team's shouts reach that coordinator alone."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-schemas.test :as hst]
            [hive-workflows.method :as method]
            [hive-workflows.team.deliberate :as d]
            [hive-workflows.team.host :as host]))

(def ^:private Caller [:maybe [:enum "" "coordinator:246159" "coordinator:t300b-hive"]])

(def ^:private WaveInput
  [:map
   [:team [:map [:team/id [:enum :doc-review :code-swat]]]]
   [:cwd [:enum "/r/a" "/r/b"]]
   [:timeout-ms [:int {:min 1 :max 1000}]]
   [:run-id [:enum "d1-r1" "d2-r2"]]
   [:tasks [:vector {:max 3} [:map [:member :keyword] [:prompt :string]
                              [:persona [:map [:persona/id :keyword]]]]]]
   [:spawner Caller]])

(defn- wave-law [{:keys [tasks spawner]} out]
  (and (= (count tasks) (count (:tasks out)) (count (:providers out)))
       (= (when-not (str/blank? spawner) spawner) (:spawner out))))

(hst/deftrifecta-from-schema wave-step-contract
  #'host/wave-step
  {:in WaveInput
   :out [:map [:tasks [:vector :string]] [:providers [:vector :map]] [:spawner {:optional true} :string]]
   :rel wave-law
   :num-tests 40
   :seed 0
   :n-cases 6})

(deftest a-step-spawner-becomes-the-waves-caller
  (let [params #'method/wave-params]
    (is (= "coordinator:246159" (:_caller_id (params {:task "t" :providers [] :spawner "coordinator:246159"} "w1"))))
    (is (not (contains? (params {:task "t" :providers []} "w1") :_caller_id)))
    (is (not (contains? (params {:task "t" :providers [] :spawner ""} "w1") :_caller_id)))))

(deftest a-teams-shouts-are-addressed-to-its-launching-coordinator
  (let [sent  (atom [])
        ports (host/host-ports {:invoke (fn [tool args] (swap! sent conj [tool args]) {:type "text" :text "{}"})
                                :team {:team/id :t} :id "d1" :cwd "/r/p" :spawner "coordinator:246159"})]
    (d/announce ports {:event :team/decided :deliberation/id "d1" :outcome :approve :record nil})
    (is (= "coordinator:246159" (:to (second (first @sent)))))
    (is (= "/r/p" (:directory (second (first @sent)))))))

(deftest without-a-known-launcher-a-shout-names-no-recipient
  (let [sent  (atom [])
        ports (host/host-ports {:invoke (fn [_ args] (swap! sent conj args) {:type "text" :text "{}"})
                                :team {:team/id :t} :id "d1" :cwd "/r/p" :spawner ""})]
    (d/announce ports {:event :team/decided :deliberation/id "d1" :outcome :approve :record nil})
    (is (not (contains? (first @sent) :to)))))
