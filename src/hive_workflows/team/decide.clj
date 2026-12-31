(ns hive-workflows.team.decide
  "Typed votes from a System One decision model (Jev-compatible POST /v1/systemone:
   Rizzo Flow, Kev, hosted Jev). Requests and answers are pure; the HTTP call is
   the IDecider port."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-workflows.team.ballot :as ballot]
            [hive-workflows.team.prompt :as prompt]
            [hive-workflows.team.schema :as s]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defprotocol IDecider
  (system-one [this request]
    "Answer a Jev-compatible request {:state :questions}; the parsed response
     {:answers {qid {:choice :probabilities}}}, or nil when the model is unreachable."))

(def vote-criteria
  {"approve" "accept the motion as it stands"
   "reject"  "do not accept the motion"
   "revise"  "accept only with the specific changes asked for"
   "abstain" "no verdict is given or it cannot be determined"})

(defn vote-question [motion]
  {:type         "choice"
   :instructions (str "What is the final verdict on this motion: " (:motion/question motion))
   :criteria     vote-criteria})

(defn review-request
  "Request reading a member's written review into a vote."
  [{:keys [persona motion text]}]
  {:state     (str "Reviewer: " (:persona/title persona) "\n"
                   "Charter: " (:persona/charter persona) "\n\n"
                   "Their written review:\n" text)
   :questions {"vote" (vote-question motion)}})

(defn poll-request
  "Request asking a persona's verdict straight from the artifact (no review written)."
  [{:keys [persona motion context]}]
  {:state     (str/join "\n\n"
                        (remove nil?
                                [(str "Decide as " (:persona/title persona) ". " (:persona/charter persona))
                                 (str "Motion: " (:motion/question motion))
                                 (some->> (:motion/artifact motion) (str "Artifact:\n"))
                                 (when (seq context) (str "Context:\n" (prompt/lens-section context)))]))
   :questions {"vote" (vote-question motion)}})

(defn- vote-answer [response]
  (let [{:keys [choice probabilities]} (get-in response [:answers :vote])
        vote (some-> choice name keyword)]
    (when (and (contains? #{:approve :reject :revise :abstain} vote) (map? probabilities))
      {:vote vote
       :p    (double (or (get probabilities (keyword (name choice)))
                         (get probabilities (name choice))
                         0.0))})))

(defn answer->ballot
  "Ballot for `member` from a System One `response`, keeping the rationale and points
   of the member's own BALLOT line when `text` has one. nil when the response holds
   no usable vote."
  [{:keys [member text response]}]
  (when-let [{:keys [vote p]} (vote-answer response)]
    (let [own (ballot/parse-ballot {:member member :text text})]
      (cond-> {:ballot/member     member
               :ballot/vote       vote
               :ballot/confidence (max 0.0 (min 1.0 p))
               :ballot/rationale  (if (:ballot/invalid? own)
                                    (let [t (str/trim (str text))]
                                      (if (> (count t) 400) (str (subs t 0 400) "...") t))
                                    (:ballot/rationale own))}
        (seq (:ballot/points own)) (assoc :ballot/points (:ballot/points own))))))

(def AnswerInput
  [:map
   [:member :keyword]
   [:text [:maybe :string]]
   [:response [:maybe [:map [:answers {:optional true} [:map-of :keyword :map]]]]]])

(m/=> answer->ballot [:=> [:cat AnswerInput] [:maybe s/Ballot]])

(defn read-ballot
  "Ballot for a member's reply: the decider's typed vote when it answers, else the
   reply's own BALLOT line."
  [decider {:keys [member text persona motion]}]
  (or (when (and decider (string? text))
        (answer->ballot {:member member :text text
                         :response (system-one decider (review-request {:persona persona :motion motion :text text}))}))
      (ballot/parse-ballot {:member member :text text})))
