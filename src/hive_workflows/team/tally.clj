(ns hive-workflows.team.tally
  "Ballots -> Tally under a Rule. Pure."
  (:require [malli.core :as m]
            [hive-workflows.team.schema :as s]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def positions
  "Votes that count toward an outcome; :abstain and invalid ballots do not."
  [:approve :reject :revise])

(defmulti ballot-weight
  "Weight one ballot carries under `rule`, given its member's persona weight."
  (fn [rule _member-weight _ballot] rule))

(defmethod ballot-weight :weighted [_ member-weight ballot]
  (* (double member-weight) (double (:ballot/confidence ballot))))

(defmethod ballot-weight :default [_ _ _] 1.0)

(defmulti carries?
  "Whether `leading` support out of `total` counted support carries under `rule`."
  (fn [rule _leading _total] rule))

(defmethod carries? :majority [_ leading total] (> (* 2 leading) total))

(defmethod carries? :weighted [_ leading total] (> (* 2 leading) total))

(defmethod carries? :supermajority [_ leading total] (>= (* 3 leading) (* 2 total)))

(defmethod carries? :unanimous [_ leading total] (and (pos? total) (== leading total)))

(defn- counted? [ballot]
  (and (not (:ballot/invalid? ballot))
       (some #{(:ballot/vote ballot)} positions)))

(defn support
  "Summed weight per position over counted ballots, in a TOTAL order over the
   contributions so the sum is independent of ballot order.

   Member alone is not enough: sort-by is stable, so two ballots from the SAME
   member keep their input order, and floating-point addition is not
   associative - reversing the ballot vector could then change the sum in the
   last bits, which `ballot-order-does-not-change-the-tally` caught. A counted
   ballot's contribution is (member weight x confidence), so ordering by
   [member confidence] orders the added doubles themselves and leaves nothing
   for the input order to decide."
  [rule weights ballots]
  (reduce (fn [acc b]
            (update acc (:ballot/vote b) +
                    (ballot-weight rule (get weights (:ballot/member b) 1.0) b)))
          (zipmap positions (repeat 0.0))
          (sort-by (juxt :ballot/member :ballot/confidence)
                   (filter counted? ballots))))

(defn leading
  "The single position with the most support, nil on a tie or when nothing counted."
  [support-map]
  (let [best (apply max (vals support-map))
        tops (filter #(== best (get support-map %)) positions)]
    (when (and (pos? best) (= 1 (count tops)))
      (first tops))))

(defn quorum?
  "Whether more than half of the ballots are valid (an abstention is valid)."
  [ballots]
  (> (* 2 (count (remove :ballot/invalid? ballots))) (count ballots)))

(defn tally
  "Fold `ballots` into a Tally under `rule`; `weights` maps member -> persona weight.
   Without a quorum of valid ballots nothing is decided."
  [{:keys [rule weights ballots]}]
  (let [sup    (support rule weights ballots)
        total  (reduce + (vals sup))
        lead   (leading sup)
        quorum (quorum? ballots)
        share  (if (and lead (pos? total)) (min 1.0 (/ (get sup lead) total)) 0.0)]
    {:tally/rule    rule
     :tally/outcome (if (and quorum lead (carries? rule (get sup lead) total)) lead :no-decision)
     :tally/leading lead
     :tally/share   (double share)
     :tally/support sup
     :tally/quorum? quorum
     :tally/valid   (count (remove :ballot/invalid? ballots))
     :tally/dissent (if lead
                      (->> ballots
                           (filter counted?)
                           (remove #(= lead (:ballot/vote %)))
                           (map :ballot/member)
                           sort
                           vec)
                      [])}))

(def TallyInput
  [:map
   [:rule s/Rule]
   [:weights [:map-of :keyword [:double {:min 0.0 :max 10.0}]]]
   [:ballots [:vector s/Ballot]]])

(m/=> tally [:=> [:cat TallyInput] s/Tally])
