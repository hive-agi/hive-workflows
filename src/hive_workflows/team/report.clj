(ns hive-workflows.team.report
  "Deliberations and their events as text. Pure."
  (:require [clojure.string :as str]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- votes-line [votes]
  (str/join ", " (map (fn [[m v]] (str (name m) "=" (name v))) (sort-by key votes))))

(defmulti event-line
  "One hivemind line for a deliberation event."
  :event)

(defmethod event-line :team/convened [e]
  (str "team " (some-> (:team/id e) name) " convened for " (:deliberation/id e)
       ": " (count (:members e)) " members, up to " (:rounds e) " rounds"))

(defmethod event-line :team/round [e]
  (str (:deliberation/id e) " round " (:round e) ": " (votes-line (:votes e)) " -> " (name (:outcome e))))

(defmethod event-line :team/decided [e]
  (str (:deliberation/id e) " decided " (name (:outcome e))
       (when (:record e) (str " (memory " (:record e) ")"))))

(defmethod event-line :default [e] (pr-str e))

(defn- ballot-md [titles {:ballot/keys [member vote confidence rationale points invalid?]}]
  (str "- **" (get titles member (name member)) "**: "
       (if invalid? "no valid ballot" (str (name vote) " (confidence " (format "%.2f" (double confidence)) ")"))
       (when-not (str/blank? rationale) (str ". " (str/replace (str/trim rationale) "\n" " ")))
       (when (seq points) (str "\n" (str/join "\n" (map #(str "  - " %) points))))))

(defn decision-markdown
  "The decision memory entry for a finished deliberation."
  [{:keys [motion rounds outcome team] :as delib}]
  (let [titles (or (:titles delib) {})
        final  (peek rounds)]
    (str "# Team decision: " (:motion/question motion) "\n\n"
         "**Outcome:** " (name (:tally/outcome outcome))
         " under rule " (name (:tally/rule outcome))
         ", leading share " (format "%.2f" (double (:tally/share outcome)))
         ", " (count rounds) " round(s). Team: " (:team/title team)
         " (" (some-> (:team/id team) name) "). Deliberation " (:deliberation/id delib) ".\n\n"
         (when (seq (:tally/dissent outcome))
           (str "**Dissent:** " (str/join ", " (map #(get titles % (name %)) (:tally/dissent outcome))) "\n\n"))
         "## Final ballots\n"
         (str/join "\n" (map #(ballot-md titles %) (:ballots final)))
         "\n\n## Vote history\n"
         (str/join "\n" (map (fn [{:keys [round ballots tally]}]
                               (str "- round " round ": "
                                    (votes-line (into {} (map (juxt :ballot/member :ballot/vote)) ballots))
                                    " -> " (name (:tally/outcome tally))))
                             rounds)))))
