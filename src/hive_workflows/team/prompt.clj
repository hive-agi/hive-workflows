(ns hive-workflows.team.prompt
  "The brief each member reads in each round. Pure."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-workflows.team.schema :as s]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ContextEntry
  "One piece of lens context: where it came from, a reference, the text."
  [:map [:source :keyword] [:ref :string] [:text :string]])

(defn lens-section
  "Lens context entries as a numbered list, or a note that there is none."
  [entries]
  (if (empty? entries)
    "(no prior context was found for your lens)"
    (str/join "\n\n"
              (map-indexed (fn [i {:keys [source ref text]}]
                             (str "[" (inc i) "] " (name source) " " ref "\n" text))
                           entries))))

(defn- ballot-line [titles {:ballot/keys [member vote confidence rationale points invalid?]}]
  (str "- " (get titles member (name member))
       (if invalid?
         " (no valid ballot)"
         (str " voted " (name vote) " with confidence " confidence
              "\n  Rationale: " rationale
              (when (seq points)
                (str "\n  Points: " (str/join "; " points)))))))

(defn peers-section
  "The other members' previous-round ballots."
  [titles ballots]
  (str/join "\n" (map #(ballot-line titles %) ballots)))

(def ballot-instructions
  (str "End your reply with exactly one ballot line, an EDN map, as the LAST thing you write:\n"
       "BALLOT {:vote :approve :confidence 0.8 :rationale \"one paragraph\" :points [\"a concrete point\"]}\n"
       ":vote is one of :approve :reject :revise :abstain. :confidence is 0.0 to 1.0, your honest\n"
       "certainty. :revise means approve only with the changes your :points name."))

(defn round-prompt
  "The brief for `persona` in `round` of `rounds`. `peers` are the other members'
   ballots from the previous round, `own` this member's previous ballot."
  [{:keys [team persona motion round rounds context peers own titles]}]
  (str/join
   "\n\n"
   (remove nil?
           [(str "You are " (:persona/title persona) ", a member of the team \"" (:team/title team) "\".")
            (str "## Your charter\n" (:persona/charter persona))
            (str "## Motion\n" (:motion/question motion))
            (when-let [a (:motion/artifact motion)] (str "## Artifact under review\n" a))
            (when-let [c (:motion/context motion)] (str "## Background\n" c))
            (str "## What your lens found\n" (lens-section context))
            (if (= 1 round)
              (str "## Round 1 of " rounds ": independent judgement\n"
                   "You have not seen any other member's view, and they have not seen yours. "
                   "Judge from your charter alone and rate your confidence honestly.")
              (str "## Round " round " of " rounds ": deliberation\n"
                   "The other members voted as follows last round:\n"
                   (peers-section titles peers)
                   (when own
                     (str "\n\nYour own last ballot: " (name (:ballot/vote own))
                          " with confidence " (:ballot/confidence own)))
                   "\n\nReconsider. Answer the strongest argument against your position explicitly. "
                   "Change your vote only if you are persuaded, and say what persuaded you."))
            (str "## Tools\n"
                 "You may verify claims with your tools: memory search, memory ingest search "
                 "(pass project_id to search one corpus), and memory kg traverse. "
                 "Do not edit files, commit, or spawn agents.")
            (str "## Your answer\n" ballot-instructions)])))

(def RoundInput
  [:map
   [:team [:map [:team/title :string]]]
   [:persona [:map [:persona/title :string] [:persona/charter :string]]]
   [:motion s/Motion]
   [:round [:int {:min 1}]]
   [:rounds [:int {:min 1}]]
   [:context [:vector ContextEntry]]
   [:peers [:vector s/Ballot]]
   [:own {:optional true} [:maybe s/Ballot]]
   [:titles [:map-of :keyword :string]]])

(m/=> round-prompt [:=> [:cat RoundInput] :string])
