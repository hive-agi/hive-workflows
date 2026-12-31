(ns hive-workflows.team.ballot-trifecta-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.properties :refer [defprop-metamorphic]]
            [hive-workflows.team.ballot :as ballot]
            [hive-workflows.team.schema :as s]))

(def ^:private replies
  ["Looks fine.\nBALLOT {:vote :approve :confidence 0.9 :rationale \"clear\" :points [\"a\"]}"
   "BALLOT {:vote \"Reject\" :confidence 2 :rationale \"no\"}"
   "```edn\nBALLOT {:vote :revise :confidence 0.4 :rationale \"fix x\"}\n```"
   "I copy the template BALLOT {:vote :approve|:reject} then decide\nBALLOT {:vote :reject :confidence 0.7 :rationale \"r\"}"
   "no ballot here"
   "BALLOT {:vote :maybe :confidence 0.5}"
   "BALLOT {:vote :approve"
   ""])

(def ^:private Input
  [:map [:member [:enum :a :b]] [:text (into [:enum] replies)]])

(defn- parse-law [{:keys [member]} out]
  (and (= member (:ballot/member out))
       (or (not (:ballot/invalid? out)) (= :abstain (:ballot/vote out)))))

(hst/deftrifecta-from-schema parse-ballot-contract
  #'ballot/parse-ballot
  {:in Input
   :out s/Ballot
   :rel parse-law
   :contract true
   :num-tests 40
   :seed 0
   :n-cases 8})

(def ^:private gen-ballot-text
  (gen/fmap (fn [[v c]]
              {:member :a
               :text   (str "BALLOT {:vote " v " :confidence " c " :rationale \"why\"}")})
            (gen/tuple (gen/elements [":approve" ":reject" ":revise" ":abstain"])
                       (gen/double* {:min 0.0 :max 1.0 :NaN? false}))))

(defprop-metamorphic prose-before-the-ballot-does-not-change-it
  ballot/parse-ballot
  #(update % :text (fn [t] (str "A long review with {braces} and BALL words.\n\n" t)))
  =
  gen-ballot-text
  {:num-tests 60})

(deftest the-last-ballot-wins-and-fields-are-normalised
  (let [p #(ballot/parse-ballot {:member :m :text %})]
    (is (= :reject (:ballot/vote (p (nth replies 3)))))
    (is (= :reject (:ballot/vote (p (nth replies 1)))))
    (is (= 1.0 (:ballot/confidence (p (nth replies 1)))))
    (is (= :revise (:ballot/vote (p (nth replies 2)))))
    (is (= ["a"] (:ballot/points (p (first replies)))))))

(deftest an-unreadable-reply-is-an-invalid-abstention
  (doseq [t [nil "no ballot here" "BALLOT {:vote :maybe :confidence 0.5}" "BALLOT {:vote :approve"]]
    (let [b (ballot/parse-ballot {:member :m :text t})]
      (is (:ballot/invalid? b))
      (is (= :abstain (:ballot/vote b)))
      (is (not (str/blank? (:ballot/rationale b)))))))

(deftest a-ballot-written-with-escaped-quotes-is-still-read
  (let [b (ballot/parse-ballot {:member :jurist
                                :text "Review.\nBALLOT {:vote :reject :confidence 0.93 :rationale \\\"Prior restraint.\\\" :points [\\\"Sec. 1 (Near)\\\" \\\"Sec. 2 (Riley)\\\"]}"})]
    (is (not (:ballot/invalid? b)))
    (is (= :reject (:ballot/vote b)))
    (is (= ["Sec. 1 (Near)" "Sec. 2 (Riley)"] (:ballot/points b)))))
