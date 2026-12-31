(ns hive-workflows.team.deliberate
  "Run a team over a motion: gather each persona's lens, then rounds of
   independent ballots and deliberation until the votes settle or the round cap,
   then tally and record. Every effect goes through ITeamPorts."
  (:require [malli.core :as m]
            [hive-dsl.result :as r]
            [hive-workflows.team.schema :as s]
            [hive-workflows.team.ballot :as ballot]
            [hive-workflows.team.prompt :as prompt]
            [hive-workflows.team.tally :as tally]
            [hive-workflows.team.decide :as decide]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defprotocol ITeamPorts
  (gather [this persona]
    "Lens context for `persona`: a vector of {:source :ref :text}.")
  (convene [this round tasks]
    "Run one round. `tasks` is [{:member kw :persona p :prompt s}]; answers
     {member reply-text}, a member with no reply mapped to nil or absent.")
  (announce [this event]
    "Publish a progress event map. The return value is ignored.")
  (record [this deliberation]
    "Persist a finished deliberation; answers a reference string or nil."))

(def default-rounds 2)

(defn weights [team]
  (into {} (map (juxt :persona/id #(double (:persona/weight % 1.0)))) (:team/members team)))

(defn titles [team]
  (into {} (map (juxt :persona/id :persona/title)) (:team/members team)))

(defn- votes-of [ballots]
  (into {} (map (juxt :ballot/member :ballot/vote)) ballots))

(defn settled?
  "Whether deliberation can stop after `round`: never before `min-rounds`; then a
   decided round whose votes equal the last round's, or a decided round-1
   consensus that every valid ballot shares."
  [{:keys [round min-rounds previous ballots tally]}]
  (and (>= round (or min-rounds 1))
       (not= :no-decision (:tally/outcome tally))
       (if (= 1 round)
         (and (empty? (:tally/dissent tally))
              (not-any? :ballot/invalid? ballots))
         (= (votes-of previous) (votes-of ballots)))))

(defn round-tasks
  "One brief per member for `round`, each showing the others' `previous` ballots."
  [{:keys [team motion round rounds contexts previous]}]
  (let [ts (titles team)]
    (mapv (fn [p]
            (let [id (:persona/id p)]
              {:member  id
               :persona p
               :prompt  (prompt/round-prompt
                         {:team    team
                          :persona p
                          :motion  motion
                          :round   round
                          :rounds  rounds
                          :context (vec (get contexts id []))
                          :peers   (vec (remove #(= id (:ballot/member %)) previous))
                          :own     (first (filter #(= id (:ballot/member %)) previous))
                          :titles  ts})}))
          (:team/members team))))

(defn ballots-of
  "One ballot per member from `replies`: typed by `decider` when it answers, else
   read from the reply's BALLOT line."
  [team motion decider replies]
  (mapv (fn [p]
          (let [id (:persona/id p)]
            (decide/read-ballot decider {:member id :text (get replies id) :persona p :motion motion})))
        (:team/members team)))

(defn- run-round [ports {:keys [team motion round decider] :as ctx}]
  (let [replies (convene ports round (round-tasks ctx))
        ballots (ballots-of team motion decider replies)
        t       (tally/tally {:rule (:team/rule team) :weights (weights team) :ballots ballots})]
    {:round round :ballots ballots :tally t :replies replies}))

(defn deliberate
  "Deliberate `motion` with `team` over `ports`; `decider` (an IDecider, optional)
   types each reply into a vote. ok carries
   {:deliberation/id :team :motion :rounds [{:round :ballots :tally :replies}] :outcome :record}."
  [ports {:keys [id team motion decider]}]
  (cond
    (not (m/validate s/Team team))
    (r/err :team/invalid-team {:explain (s/explain-team team)})

    (not (m/validate s/Motion motion))
    (r/err :team/invalid-motion {:explain (m/explain s/Motion motion)})

    :else
    (let [rounds   (:team/rounds team default-rounds)
          contexts (into {} (map (fn [p] [(:persona/id p) (vec (gather ports p))])) (:team/members team))]
      (announce ports {:event :team/convened :deliberation/id id :team/id (:team/id team)
                       :members (mapv :persona/id (:team/members team)) :rounds rounds})
      (loop [round 1 previous [] done []]
        (let [{:keys [ballots tally] :as res}
              (run-round ports {:team team :motion motion :round round :rounds rounds
                                :contexts contexts :previous previous :decider decider})
              done (conj done res)]
          (announce ports {:event :team/round :deliberation/id id :round round
                           :outcome (:tally/outcome tally) :share (:tally/share tally)
                           :votes (votes-of ballots)})
          (if (or (= round rounds)
                  (settled? {:round round, :min-rounds (:team/min-rounds team), :previous previous, :ballots ballots, :tally tally}))
            (let [result {:deliberation/id id
                          :team            (select-keys team [:team/id :team/title :team/rule])
                          :motion          motion
                          :rounds          done
                          :outcome         tally}
                  ref    (record ports result)]
              (announce ports {:event :team/decided :deliberation/id id
                               :outcome (:tally/outcome tally) :record ref})
              (r/ok (assoc result :record ref)))
            (recur (inc round) ballots done)))))))

(defn poll
  "A straw poll: every persona's vote typed straight from the motion and its lens
   by `decider`, no member writes a review. ok carries {:ballots :tally}; err when
   the decider answers for nobody."
  [ports {:keys [team motion decider]}]
  (cond
    (not (m/validate s/Team team)) (r/err :team/invalid-team {:explain (s/explain-team team)})
    (nil? decider)                 (r/err :team/no-decider {:hint "a poll needs a System One decision model"})
    :else
    (let [ballots (mapv (fn [p]
                          (let [id (:persona/id p)]
                            (or (decide/answer->ballot
                                 {:member   id
                                  :text     nil
                                  :response (decide/system-one
                                             decider
                                             (decide/poll-request {:persona p :motion motion
                                                                   :context (vec (gather ports p))}))})
                                (ballot/invalid-ballot id "the decision model gave no vote"))))
                        (:team/members team))]
      (if (every? :ballot/invalid? ballots)
        (r/err :team/decider-silent {:ballots ballots})
        (r/ok {:ballots ballots
               :tally   (tally/tally {:rule (:team/rule team) :weights (weights team) :ballots ballots})})))))
