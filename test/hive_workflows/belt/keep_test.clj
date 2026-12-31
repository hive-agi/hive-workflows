(ns hive-workflows.belt.keep-test
  "A belt branch carries branch.<name>.hive-keep so the unfinished-branches Stop
   guard skips it; a branch the belt did not make carries nothing and stays
   enforced. The prepare! half runs against real repositories, nothing stubbed."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as result]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-workflows.belt.fixture :as fx]
            [hive-workflows.belt.keep :as keep]
            [hive-workflows.belt.workspace :as ws]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn keep-args
  "Subject: the git config argv that marks `branch` for `job`."
  [{:keys [branch job]}]
  (keep/config-args branch job))

(defn- marks-the-branch? [{:keys [branch job]} out]
  (and (vector? out)
       (= 3 (count out))
       (= "config" (first out))
       (= (str "branch." branch ".hive-keep") (second out))
       (not (str/blank? (nth out 2)))
       (or (nil? (:job/id job)) (str/includes? (nth out 2) (str (:job/id job))))))

(def ^:private gen-input
  (gen/let [id     (gen/fmap #(str "card-" %) gen/nat)
            branch (gen/elements ["belt/a" "belt/card-1" "belt/x-y"])]
    {:branch branch :job {:job/id id}}))

(deftrifecta keep-mark-contract
  hive-workflows.belt.keep-test/keep-args
  {:golden-path "test/hive_workflows/belt/golden/keep_mark.edn"
   :cases       {:simple   {:branch "belt/card-1" :job {:job/id "card-1"}}
                 :dashed   {:branch "belt/x-y-z" :job {:job/id "x-y-z"}}
                 :no-id    {:branch "belt/q" :job {}}}
   :gen         gen-input
   :pred        (fn [out] (and (vector? out) (= 3 (count out))
                               (str/ends-with? (second out) ".hive-keep")
                               (not (str/blank? (nth out 2)))))
   :num-tests   100
   :mutations   [["blank-value" (fn [{:keys [branch]}] ["config" (str "branch." branch ".hive-keep") ""])]
                 ["wrong-key"   (fn [{:keys [branch]}] ["config" (str "branch." branch ".keep") "belt job x"])]
                 ["no-config"   (fn [_] nil)]]})

(deftest config-args-name-the-branch-and-the-job
  (doseq [input (gen/sample gen-input 50)]
    (is (marks-the-branch? input (keep-args input)) (pr-str input))))

(defn- keep-value
  "branch.<branch>.hive-keep in `repo`, or nil when unset."
  [repo branch]
  (let [r (ws/run {:dir repo :timeout-ms 30000}
                  ["git" "config" "--get" (str "branch." branch ".hive-keep")])]
    (when (zero? (:exit r)) (str/trim (:out r)))))

(deftest prepare-marks-only-the-belt-branch
  (let [root (fx/temp-dir "belt-keep")
        repo (fx/git-repo! root "lib" {"a.txt" "a\n"})
        w    (ws/git-workspace {:root (str root "/wt")})
        r    (ws/prepare! w (fx/job repo "card-7") {})
        wsp  (:ok r)]
    (is (result/ok? r))
    (testing "the belt branch is exempt from the Stop guard"
      (is (= (keep/mark {:job/id "card-7"}) (keep-value repo (:branch wsp))))
      (is (not (str/blank? (keep-value repo (:branch wsp))))))
    (testing "a branch the belt did not make carries no mark, so the guard still enforces it"
      (fx/sh! repo "git" "branch" "feature/human")
      (is (nil? (keep-value repo "feature/human"))))
    (testing "discarding the job removes the branch and its mark with it"
      (is (result/ok? (ws/discard! w wsp)))
      (is (nil? (keep-value repo (:branch wsp)))))))
