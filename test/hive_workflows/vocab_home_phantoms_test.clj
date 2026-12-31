(ns hive-workflows.vocab-home-phantoms-test
  "The federation lists only verbs a home really holds: SaaPortHome reads the
   :by-id keys BELOW each child snapshot's :data (not the child's own :data /
   :version keys), and ForgeExtHome answers what it ADMITTED, not everything
   the shared extension registry holds."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-workflows.vocab.home :as home]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- child [& ids]
  {:version 1 :data {:by-id (zipmap ids (repeat {:owner :o})) :by-owner {:o (set ids)}}})

(def ^:private saa-cases
  {:empty     nil
   :one-child {:scorers (child :saa/default) :version 7}
   :two-kids  {:scorers (child :saa/default) :planners (child :p/a :p/b) :version 9}
   :no-ids    {:stores (child) :version 3}})

(defn mutant-one-level-shallow
  "The pre-fix fold: keys of each child map, i.e. :data and :version."
  [snapshot]
  (into #{} (mapcat keys) (filter map? (vals (or (:data snapshot) snapshot {})))))

(deftrifecta saa-port-live-ids
  hive-workflows.vocab.home/saa-live-ids
  {:golden-path "test/hive_workflows/golden/vocab_home_saa_live_ids.edn"
   :cases saa-cases
   :gen (gen/elements (vals saa-cases))
   :pred (fn [ids] (and (set? ids) (not-any? #{:data :version :by-id :by-owner} ids)))
   :num-tests 50
   :mutations [["one-level-shallow" mutant-one-level-shallow]]})

(def ^:private admitted-cases
  {:none-admitted  [#{} #{:bx/a :cb/b :wf/x}]
   :admitted-live  [#{:wf/x} #{:bx/a :cb/b :wf/x}]
   :admitted-gone  [#{:wf/x :wf/y} #{:wf/x}]
   :registry-empty [#{:wf/x} #{}]})

(defn mutant-whole-registry
  "The pre-fix answer: the backing registry, regardless of admission."
  [_admitted registered]
  (set registered))

(deftrifecta forge-ext-admitted-live-ids
  hive-workflows.vocab.home/admitted-live-ids
  {:golden-path "test/hive_workflows/golden/vocab_home_admitted_live_ids.edn"
   :apply? true
   :cases admitted-cases
   :gen (gen/tuple (gen/set (gen/elements [:wf/x :wf/y :wf/z]))
                   (gen/set (gen/elements [:wf/x :bx/a :cb/b])))
   :pred set?
   :num-tests 50
   :mutations [["whole-registry" mutant-whole-registry]]})

(deftest forge-ext-home-records-admission-on-its-own-atom
  (let [h (home/->ForgeExtHome (atom #{}))]
    (is (= #{} @(:admitted h)))
    (is (= #{} (home/admitted-live-ids @(:admitted h) #{:bx/a :cb/b})))
    (swap! (:admitted h) conj :wf/x)
    (is (= #{:wf/x} (home/admitted-live-ids @(:admitted h) #{:bx/a :wf/x})))))

(deftest the-wired-forge-ext-home-starts-with-an-empty-admission-set
  (is (instance? clojure.lang.IDeref (:admitted (:forge-ext home/homes)))))
