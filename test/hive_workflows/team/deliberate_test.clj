(ns hive-workflows.team.deliberate-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-schemas.test :as hst]
            [hive-workflows.team.deliberate :as d]
            [hive-workflows.team.prompt :as prompt]
            [hive-workflows.team.schema :as s]))

(defrecord ScriptedPorts [script log]
  d/ITeamPorts
  (gather [_ persona]
    (swap! log conj [:gather (:persona/id persona)])
    [{:source :memory :ref (str "m-" (name (:persona/id persona))) :text "prior decision"}])
  (convene [_ round tasks]
    (swap! log conj [:convene round (mapv (juxt :member :prompt) tasks)])
    (into {} (map (fn [{:keys [member]}] [member (script round member)])) tasks))
  (announce [_ event] (swap! log conj [:announce (:event event)]))
  (record [_ deliberation]
    (swap! log conj [:record (get-in deliberation [:outcome :tally/outcome])])
    "decision-1"))

(defn- ports [script] (->ScriptedPorts script (atom [])))

(defn- vote [v c] (str "My review.\nBALLOT {:vote " v " :confidence " c " :rationale \"" (name v) " because\"}"))

(def ^:private team
  {:team/id :review :team/title "Review board" :team/rule :majority :team/rounds 3
   :team/members [{:persona/id :jurist :persona/title "Jurist" :persona/charter "Guard rights."}
                  {:persona/id :pm :persona/title "Product" :persona/charter "Guard scope."}
                  {:persona/id :eng :persona/title "Engineer" :persona/charter "Guard feasibility."}]})

(def ^:private motion {:motion/question "Adopt the draft?" :motion/artifact "Draft text."})

(defn- convenes [log] (filter #(= :convene (first %)) @log))

(deftest a-round-one-consensus-stops-the-deliberation
  (let [p   (ports (fn [_ _] (vote :approve 0.9)))
        res (d/deliberate p {:id "d1" :team team :motion motion})]
    (is (r/ok? res))
    (is (= 1 (count (get-in res [:ok :rounds]))))
    (is (= :approve (get-in res [:ok :outcome :tally/outcome])))
    (is (= "decision-1" (get-in res [:ok :record])))
    (is (= [:team/convened :team/round :team/decided]
           (keep #(when (= :announce (first %)) (second %)) @(:log p))))))

(deftest a-split-converges-in-round-two-and-members-see-each-other
  (let [script (fn [round member]
                 (cond
                   (= member :jurist) (vote :reject 0.8)
                   (= round 1)        (if (= member :pm) (vote :approve 0.7) (vote :revise 0.6))
                   :else              (vote :approve 0.7)))
        p      (ports script)
        res    (d/deliberate p {:id "d2" :team team :motion motion})
        [_ r2] (convenes (:log p))
        briefs (into {} (nth r2 2))]
    (is (= 3 (count (get-in res [:ok :rounds]))) "round 2 changed votes, round 3 confirms them")
    (is (= :approve (get-in res [:ok :outcome :tally/outcome])))
    (is (= [:jurist] (get-in res [:ok :outcome :tally/dissent])))
    (testing "round two shows peers' ballots, not the member's own"
      (is (str/includes? (briefs :pm) "Jurist voted reject"))
      (is (not (str/includes? (briefs :pm) "Product voted")))
      (is (str/includes? (briefs :pm) "Your own last ballot: approve")))))

(deftest the-round-cap-ends-an-unsettled-deliberation
  (let [p   (ports (fn [round member] (vote (if (odd? (+ round (count (name member)))) :approve :reject) 0.5)))
        res (d/deliberate p {:id "d3" :team (assoc team :team/rounds 2) :motion motion})]
    (is (= 2 (count (get-in res [:ok :rounds]))))))

(deftest without-a-quorum-of-valid-ballots-nothing-is-decided
  (testing "one silent member of three: still a quorum"
    (let [p   (ports (fn [_ member] (when-not (= member :eng) (vote :approve 0.9))))
          res (d/deliberate p {:id "d4" :team (assoc team :team/rounds 1) :motion motion})]
      (is (= :approve (get-in res [:ok :outcome :tally/outcome])))))
  (testing "two silent members of three: no quorum, loudly undecided"
    (let [p   (ports (fn [_ member] (when (= member :eng) (vote :approve 0.9))))
          res (d/deliberate p {:id "d4b" :team (assoc team :team/rounds 1) :motion motion})]
      (is (= :no-decision (get-in res [:ok :outcome :tally/outcome])))
      (is (false? (get-in res [:ok :outcome :tally/quorum?])))
      (is (= 2 (count (filter :ballot/invalid? (get-in res [:ok :rounds 0 :ballots]))))))))

(deftest min-rounds-forces-debate-after-a-unanimous-first-round
  (let [p   (ports (fn [_ _] (vote :approve 0.9)))
        res (d/deliberate p {:id "d6" :team (assoc team :team/rounds 3 :team/min-rounds 2) :motion motion})]
    (is (= 2 (count (get-in res [:ok :rounds]))))
    (is (not (s/valid-team? (assoc team :team/rounds 1 :team/min-rounds 2))))))

(deftest an-invalid-team-runs-nothing
  (let [p   (ports (fn [_ _] (vote :approve 1.0)))
        res (d/deliberate p {:id "d5" :team (assoc team :team/members []) :motion motion})]
    (is (r/err? res))
    (is (empty? @(:log p)))))

(deftest duplicate-member-ids-are-refused
  (is (not (s/valid-team? (update team :team/members conj {:persona/id :pm :persona/title "X" :persona/charter "Y"})))))

(defn- prompt-law [{:keys [persona motion round]} out]
  (and (str/includes? out (:persona/title persona))
       (str/includes? out (:motion/question motion))
       (str/includes? out "BALLOT {")
       (= (= 1 round) (str/includes? out "independent judgement"))))

(hst/deftrifecta-from-schema round-prompt-contract
  #'prompt/round-prompt
  {:in prompt/RoundInput
   :out :string
   :rel prompt-law
   :contract true
   :num-tests 30
   :seed 0
   :n-cases 6})
