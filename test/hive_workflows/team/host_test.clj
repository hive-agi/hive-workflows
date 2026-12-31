(ns hive-workflows.team.host-test
  "A deliberation round reads each member's text straight off the wave result.
   hive-agent #148 made OAuth-backend wave members carry their final assistant
   text at [:result :result], so no transcript-archive fallback remains."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-workflows.team.host :as host]))

(def ^:private tasks
  [{:member :skeptic :prompt "p0"}
   {:member :builder :prompt "p1"}
   {:member :scribe :prompt "p2"}])

(def ^:private stub-wave-result
  "What ling-wave-fn returns for one round on the OAuth backend."
  {:wave-id "w-team-r1"
   :outcomes [{:ling-id "wave-abc-m0" :status :done :result {:result "PONG"}}
              {:ling-id "wave-abc-m1" :status :done :result "bare text"}
              {:ling-id "wave-abc-m2" :status :timeout :result nil}
              {:ling-id "stray-ling" :status :done :result {:result "ignored"}}]})

(deftest member-results-read-the-wave-result-directly
  (testing "each member maps to its own outcome's text, by member index"
    (is (= {:skeptic "PONG" :builder "bare text" :scribe nil}
           (host/member-results tasks stub-wave-result))))
  (testing "no outcomes, no members"
    (is (= {} (host/member-results tasks {:outcomes []})))
    (is (= {} (host/member-results tasks nil)))))

(deftest archive-text-workaround-is-retired
  (is (nil? (resolve 'hive-workflows.team.host/archive-text))
      "the transcript-archive fallback is gone; the wave result carries the text"))
