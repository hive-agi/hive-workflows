(ns hive-workflows.team.ballot
  "A member's reply text -> Ballot. The reply ends with `BALLOT {...}` (EDN).
   A reply without a readable ballot becomes an invalid abstention. Pure."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]
            [hive-workflows.team.schema :as s]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def marker "BALLOT")

(def ^:private votes #{:approve :reject :revise :abstain})

(defn- read-map [s]
  (let [form (rescue nil (edn/read-string s))]
    (when (map? form) form)))

(defn ballot-form
  "The first EDN form after the last `BALLOT` marker in `text`, when it is a map.
   A map whose strings were written with escaped quotes (\\\") is read unescaped."
  [text]
  (when (string? text)
    (when-let [i (str/last-index-of text marker)]
      (when-let [j (str/index-of text "{" i)]
        (let [s (subs text j)]
          (or (read-map s)
              (read-map (str/replace s "\\\"" "\""))))))))

(defn- vote-of [v]
  (let [k (cond (keyword? v) (keyword (name v))
                (string? v)  (keyword (str/lower-case (str/replace (str/trim v) ":" "")))
                (symbol? v)  (keyword (str/lower-case (name v))))]
    (votes k)))

(defn- confidence-of [c]
  (when (number? c) (max 0.0 (min 1.0 (double c)))))

(defn- points-of [ps]
  (when (sequential? ps) (mapv str ps)))

(defn- excerpt [text]
  (let [t (str/trim (str text))]
    (if (> (count t) 240) (str (subs t 0 240) "...") t)))

(defn invalid-ballot [member why]
  {:ballot/member     member
   :ballot/vote       :abstain
   :ballot/confidence 0.0
   :ballot/rationale  why
   :ballot/invalid?   true})

(defn parse-ballot
  "Ballot for `member` read from `text`."
  [{:keys [member text]}]
  (let [form (ballot-form text)
        vote (some-> form (get :vote) vote-of)
        conf (some-> form (get :confidence) confidence-of)]
    (cond
      (not (string? text))
      (invalid-ballot member "no reply")

      (nil? form)
      (invalid-ballot member (str "no readable BALLOT in reply: " (excerpt text)))

      (or (nil? vote) (nil? conf))
      (invalid-ballot member (str "BALLOT lacks a valid :vote or :confidence: " (excerpt (pr-str form))))

      :else
      (cond-> {:ballot/member     member
               :ballot/vote       vote
               :ballot/confidence conf
               :ballot/rationale  (str (get form :rationale ""))}
        (points-of (get form :points)) (assoc :ballot/points (points-of (get form :points)))))))

(def ParseInput
  [:map [:member :keyword] [:text [:maybe :string]]])

(m/=> parse-ballot [:=> [:cat ParseInput] s/Ballot])
