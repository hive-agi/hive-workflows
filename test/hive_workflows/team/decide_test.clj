(ns hive-workflows.team.decide-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-schemas.test :as hst]
            [hive-workflows.team.decide :as decide]
            [hive-workflows.team.deliberate :as d]
            [hive-workflows.team.deliberate-test]
            [hive-workflows.team.schema :as s]))

(defrecord StubDecider [answer seen]
  decide/IDecider
  (system-one [_ request]
    (swap! seen conj request)
    (answer request)))

(defn- decider [answer] (->StubDecider answer (atom [])))

(defn- choice [v p]
  {:answers {:vote {:type "choice" :choice (name v)
                    :probabilities {(keyword (name v)) p}
                    :confidence p}}})

(def ^:private Response
  [:map [:answers
         [:map [:vote
                [:map [:choice [:enum "approve" "reject" "revise" "abstain"]]
                 [:probabilities [:map
                                  [:approve [:double {:min 0.0 :max 1.0}]]
                                  [:reject [:double {:min 0.0 :max 1.0}]]
                                  [:revise [:double {:min 0.0 :max 1.0}]]
                                  [:abstain [:double {:min 0.0 :max 1.0}]]]]]]]]])

(def ^:private Input
  [:map [:member [:enum :a :b]]
   [:text [:maybe [:enum "plain review" "ok\nBALLOT {:vote :reject :confidence 0.2 :rationale \"mine\"}"]]]
   [:response Response]])

(defn- answer-law [{:keys [member response]} out]
  (let [choice (get-in response [:answers :vote :choice])]
    (and (some? out)
         (= member (:ballot/member out))
         (= (keyword choice) (:ballot/vote out))
         (== (get-in response [:answers :vote :probabilities (keyword choice)]) (:ballot/confidence out))
         (string? (:ballot/rationale out)))))

(hst/deftrifecta-from-schema answer->ballot-contract
  #'decide/answer->ballot
  {:in Input
   :out [:maybe s/Ballot]
   :rel answer-law
   :contract true
   :num-tests 60
   :seed 0
   :n-cases 8})

(def ^:private persona {:persona/id :jurist :persona/title "Jurist" :persona/charter "Guard rights."})
(def ^:private motion {:motion/question "Adopt the draft?"})

(deftest the-typed-vote-wins-and-the-members-rationale-is-kept
  (let [dec (decider (constantly (choice :approve 0.83)))
        b   (decide/read-ballot dec {:member :jurist :persona persona :motion motion
                                     :text "Fine.\nBALLOT {:vote :reject :confidence 0.2 :rationale \"mine\"}"})]
    (is (= [:approve 0.83 "mine"] ((juxt :ballot/vote :ballot/confidence :ballot/rationale) b)))
    (is (str/includes? (:state (first @(:seen dec))) "Jurist"))))

(deftest an-unreachable-decider-falls-back-to-the-ballot-line
  (let [b (decide/read-ballot (decider (constantly nil))
                              {:member :jurist :persona persona :motion motion
                               :text "BALLOT {:vote :revise :confidence 0.6 :rationale \"fix\"}"})]
    (is (= :revise (:ballot/vote b)))))

(deftest a-decider-types-replies-that-carry-no-ballot-line
  (let [ports (#'hive-workflows.team.deliberate-test/ports (fn [_ _] "A thoughtful review with no ballot line."))
        team  {:team/id :t :team/title "T" :team/rule :majority :team/rounds 1
               :team/members [persona {:persona/id :pm :persona/title "Product" :persona/charter "Scope."}]}
        res   (d/deliberate ports {:id "x" :team team :motion motion
                                   :decider (decider (constantly (choice :approve 0.9)))})]
    (is (= :approve (get-in res [:ok :outcome :tally/outcome])))
    (is (not-any? :ballot/invalid? (get-in res [:ok :rounds 0 :ballots])))))

(deftest a-straw-poll-asks-each-persona-without-reviews
  (let [ports (#'hive-workflows.team.deliberate-test/ports (fn [_ _] (throw (ex-info "no lings in a poll" {}))))
        team  {:team/id :t :team/title "T" :team/rule :majority
               :team/members [persona
                              {:persona/id :pm :persona/title "Product" :persona/charter "Scope."}
                              {:persona/id :eng :persona/title "Engineer" :persona/charter "Feasibility."}]}
        dec   (decider #(if (str/includes? (:state %) "Jurist") (choice :reject 0.7) (choice :approve 0.8)))
        res   (d/poll ports {:team team :motion motion :decider dec})]
    (is (r/ok? res))
    (is (= :approve (get-in res [:ok :tally :tally/outcome])))
    (is (= [:jurist] (get-in res [:ok :tally :tally/dissent])))
    (is (= 3 (count @(:seen dec))))
    (testing "every persona's lens reached its poll"
      (is (every? #(str/includes? (:state %) "prior decision") @(:seen dec))))))

(deftest a-poll-without-a-decider-is-refused
  (is (r/err? (d/poll nil {:team {:team/id :t :team/title "T" :team/rule :majority :team/members [persona]}
                           :motion motion}))))
