(ns hive-workflows.belt.run-crash-test
  "What the belt leaves behind when a run throws.

   A job that settles keeps its worktree and branch on purpose: that is what
   tier 1 reviews. A job that never settles, because the run threw somewhere
   after prepare!, used to keep them forever, and every such leak also BLOCKS
   the job from ever running again, because prepare! refuses
   `:belt/branch-exists`.

   Measured 2026-09-20: 8 leaked worktrees across 7 repos, 4 to 7 days old.
   The two tests below are a discriminating pair. Cleanup must happen on the
   crash path and must NOT happen on the normal one; asserting only the first
   would be satisfied by a belt that discards everything always."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-workflows.belt.fixture :as fx]
            [hive-workflows.belt.run :as run]
            [hive-workflows.belt.workspace :as ws]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- branches [repo]
  (set (remove clojure.string/blank?
               (clojure.string/split-lines
                (fx/sh! repo "git" "for-each-ref" "--format=%(refname:short)" "refs/heads/")))))

(defn- setup []
  (let [root (fx/temp-dir "belt-crash")
        repo (fx/git-repo! root "lib" {"a.txt" "a\n"})]
    {:root root
     :repo repo
     :wt   (str root "/wt")
     :ws   (ws/git-workspace {:root (str root "/wt")})}))

(deftest a-run-that-throws-discards-the-worktrees-it-had-prepared
  (let [{:keys [repo ws wt]} (setup)
        boom (fn [_step _run-id] (throw (ex-info "the wave exploded" {})))]

    (is (thrown? Throwable
                 (run/run-belt! {:jobs [(fx/job repo "job-1")]}
                                {:workspace ws :wave-fn boom :run-id "crash-run"}))
        "the throw still propagates; cleanup does not swallow the failure")

    (testing "the branch is gone, so prepare! will not refuse the job next time"
      (is (not (contains? (branches repo) "belt/job-1"))))

    (testing "the worktree directory is gone from disk, not merely deregistered"
      (is (not (.isDirectory (io/file wt "lib/job-1")))))

    (testing "git no longer lists it either"
      (is (not-any? #(re-find #"job-1" (:worktree/path % ""))
                    (for [line (clojure.string/split-lines
                                (fx/sh! repo "git" "worktree" "list" "--porcelain"))
                          :when (clojure.string/starts-with? line "worktree ")]
                      {:worktree/path line}))))

    (testing "what was swept is reported, not silently dropped"
      (let [swept (:swept-on-crash (run/run-status "crash-run"))]
        (is (= 1 (count swept)))
        (is (= "job-1" (:job-id (first swept))))
        (is (= "belt/job-1" (:branch (first swept))))))))

(deftest a-run-that-completes-keeps-its-branches-for-review
  (testing "the control: cleanup is scoped to the crash path"
    (let [{:keys [repo ws wt]} (setup)
          res (run/run-belt! {:jobs [(fx/job repo "job-1")]}
                             {:workspace ws :wave-fn (fx/scripted-wave {})})]
      (is (result/ok? res))
      (is (= {"job-1" :belt/ready-for-review}
             (update-vals (get-in res [:ok :records]) :verdict)))

      (testing "the branch and worktree survive, because tier 1 has not reviewed yet"
        (is (contains? (branches repo) "belt/job-1"))
        (is (.isDirectory (io/file wt "lib/job-1"))))

      (testing "and nothing was reported as swept"
        (is (nil? (:swept-on-crash (run/run-status (get-in res [:ok :run-id])))))))))

(deftest a-job-that-settled-before-the-crash-keeps-its-branch
  (testing "a later wave throwing must not destroy an earlier wave's reviewable work"
    (let [{:keys [repo ws wt]} (setup)
          calls (atom 0)
          wave  (fx/scripted-wave {})
          flaky (fn [step run-id]
                  (if (zero? (first (swap-vals! calls inc)))
                    (wave step run-id)
                    (throw (ex-info "second wave exploded" {}))))]

      (is (thrown? Throwable
                   (run/run-belt!
                    {:jobs [(fx/job repo "first")
                            (fx/job repo "second" :job/depends-on ["first"])]}
                    {:workspace ws :wave-fn flaky :run-id "partial-run"})))

      (testing "wave 1 settled, so its branch is still there to review"
        (is (contains? (branches repo) "belt/first"))
        (is (.isDirectory (io/file wt "lib/first"))))

      (testing "wave 2 never settled, so its worktree was swept"
        (is (not (contains? (branches repo) "belt/second")))
        (is (not (.isDirectory (io/file wt "lib/second"))))))))
