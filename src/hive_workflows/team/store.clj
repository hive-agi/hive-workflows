(ns hive-workflows.team.store
  "Personas and teams as EDN files: ~/.config/hive-mcp/{personas,teams}/<id>.edn
   first, then the bundled hive_workflows/{personas,teams}/<id>.edn resources.
   A team member is a Persona map, a persona id keyword, or {:persona/ref id ...overrides}."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [hive-dsl.result :as r :refer [rescue]]
            [malli.core :as m]
            [hive-workflows.team.schema :as s]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:dynamic *user-root*
  (str (System/getProperty "user.home") "/.config/hive-mcp"))

(def bundled
  {:personas ["architect" "product" "security" "skeptic" "editor" "jurist" "operator" "tester"]
   :teams    ["design-council" "doc-review" "constitutional-review" "code-swat"]})

(defn- user-file [kind id] (io/file *user-root* (name kind) (str (name id) ".edn")))

(defn- read-edn [src] (rescue nil (edn/read-string (slurp src))))

(defn- resource [kind id] (io/resource (str "hive_workflows/" (name kind) "/" (name id) ".edn")))

(defn lookup
  "The EDN value stored for `id` under `kind` (:personas | :teams), nil when absent."
  [kind id]
  (let [f (user-file kind id)]
    (or (when (.exists f) (read-edn f))
        (some-> (resource kind id) read-edn))))

(defn expand-member
  "A team member as a full Persona, resolving references through `find-persona`."
  [find-persona member]
  (cond
    (keyword? member)           (find-persona member)
    (:persona/ref member)       (when-let [base (find-persona (:persona/ref member))]
                                  (merge base (dissoc member :persona/ref)))
    :else                       member))

(defn expand-team
  "`team` with every member expanded; err naming the references that did not resolve."
  [find-persona team]
  (let [members (mapv #(expand-member find-persona %) (:team/members team))
        missing (keep-indexed (fn [i p] (when (nil? p) (nth (:team/members team) i))) members)]
    (if (seq missing)
      (r/err :team/unknown-persona {:missing (vec missing)})
      (r/ok (assoc team :team/members members)))))

(defn load-team
  "A runnable team from a stored id or an inline EDN map/string."
  [team]
  (let [raw (cond (map? team)     team
                  (keyword? team) (lookup :teams team)
                  (and (string? team) (str/starts-with? (str/trim team) "{")) (read-edn (java.io.StringReader. team))
                  (string? team)  (lookup :teams (keyword team)))]
    (cond
      (not (map? raw)) (r/err :team/not-found {:team team :known (:teams bundled)})
      :else            (let [res (expand-team #(lookup :personas %) raw)]
                         (if (and (r/ok? res) (not (m/validate s/Team (:ok res))))
                           (r/err :team/invalid-team {:explain (s/explain-team (:ok res))})
                           res)))))

(defn- listing [kind]
  (let [dir  (io/file *user-root* (name kind))
        user (when (.isDirectory dir)
               (for [f (.listFiles dir) :let [n (.getName f)] :when (str/ends-with? n ".edn")]
                 (subs n 0 (- (count n) 4))))]
    (vec (distinct (concat user (get bundled kind))))))

(defn list-personas []
  (mapv (fn [id] (select-keys (lookup :personas id) [:persona/id :persona/title])) (listing :personas)))

(defn list-teams []
  (mapv (fn [id] (let [t (lookup :teams id)]
                   (assoc (select-keys t [:team/id :team/title :team/rule])
                          :members (mapv #(if (keyword? %) % (or (:persona/ref %) (:persona/id %))) (:team/members t)))))
        (listing :teams)))

(defn- save! [kind id value]
  (let [f (user-file kind id)]
    (io/make-parents f)
    (spit f (with-out-str (pp/pprint value)))
    (r/ok {:saved (str f)})))

(defn save-persona!
  "Validate and store `persona` under the user root."
  [persona]
  (if (m/validate s/Persona persona)
    (save! :personas (:persona/id persona) persona)
    (r/err :team/invalid-persona {:explain (m/explain s/Persona persona)})))

(defn save-team!
  "Store `team` (members may be references) once it expands to a valid Team."
  [team]
  (let [res (expand-team #(lookup :personas %) team)]
    (cond
      (r/err? res)                          res
      (not (m/validate s/Team (:ok res)))   (r/err :team/invalid-team {:explain (s/explain-team (:ok res))})
      :else                                 (save! :teams (:team/id team) team))))
