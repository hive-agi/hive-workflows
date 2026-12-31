(ns hive-workflows.team.schema
  "Value objects of a deliberating team: Persona, Team, Motion, Ballot, Tally."
  (:require [malli.core :as m]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def Vote
  "A member's position on a motion."
  [:enum :approve :reject :revise :abstain])

(def Rule
  "How ballots become an outcome."
  [:enum :majority :supermajority :unanimous :weighted])

(def IngestQuery
  "One search over an ingested corpus; project-id names the corpus (topic:<id>)."
  [:map
   [:query [:string {:min 1}]]
   [:project-id {:optional true} [:string {:min 1}]]])

(def Lens
  "What a persona reads before it speaks: memory searches and corpus searches."
  [:map
   [:memory {:optional true} [:vector [:string {:min 1}]]]
   [:ingest {:optional true} [:vector IngestQuery]]])

(def Persona
  [:map
   [:persona/id :keyword]
   [:persona/title [:string {:min 1}]]
   [:persona/charter [:string {:min 1}]]
   [:persona/weight {:optional true} [:double {:min 0.0 :max 10.0}]]
   [:persona/lens {:optional true} Lens]
   [:persona/provider {:optional true} :keyword]
   [:persona/model {:optional true} [:string {:min 1}]]])

(def Team
  [:and
   [:map
    [:team/id :keyword]
    [:team/title [:string {:min 1}]]
    [:team/members [:vector {:min 1} Persona]]
    [:team/rule Rule]
    [:team/rounds {:optional true} [:int {:min 1 :max 5}]]
    [:team/min-rounds {:optional true} [:int {:min 1 :max 5}]]
    [:team/provider {:optional true} :keyword]
    [:team/model {:optional true} [:string {:min 1}]]]
   [:fn {:error/message "member ids must be distinct"}
    (fn [{:team/keys [members]}]
      (apply distinct? (map :persona/id members)))]
   [:fn {:error/message "min-rounds cannot exceed rounds"}
    (fn [{:team/keys [rounds min-rounds]}]
      (<= (or min-rounds 1) (or rounds 5)))]])

(def Motion
  "What the team decides: a question about an artifact (inline text)."
  [:map
   [:motion/question [:string {:min 1}]]
   [:motion/artifact {:optional true} :string]
   [:motion/context {:optional true} :string]])

(def Ballot
  [:map
   [:ballot/member :keyword]
   [:ballot/vote Vote]
   [:ballot/confidence [:double {:min 0.0 :max 1.0}]]
   [:ballot/rationale :string]
   [:ballot/points {:optional true} [:vector :string]]
   [:ballot/invalid? {:optional true} :boolean]])

(def Outcome
  [:enum :approve :reject :revise :no-decision])

(def Tally
  [:map
   [:tally/rule Rule]
   [:tally/outcome Outcome]
   [:tally/leading [:maybe Vote]]
   [:tally/share [:double {:min 0.0 :max 1.0}]]
   [:tally/support [:map-of Vote [:double {:min 0.0}]]]
   [:tally/quorum? :boolean]
   [:tally/valid [:int {:min 0}]]
   [:tally/dissent [:vector :keyword]]])

(defn valid-team? [team] (m/validate Team team))

(defn explain-team [team] (m/explain Team team))
