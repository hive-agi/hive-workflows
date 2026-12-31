(ns hive-workflows.belt.run-review-test
  "The belt pipeline end to end over real git, a scripted wave, the in-memory
   board and ledger: every verdict, dependency blocking, the board trail, the
   ledger round trip, and tier 1's review decisions."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-workflows.belt.board :as board]
            [hive-workflows.belt.fixture :as fx]
            [hive-workflows.belt.review :as review]
            [hive-workflows.belt.run :as run]
            [hive-workflows.belt.workspace :as ws]))

(defn- setup [script]
  (let [root  (fx/temp-dir "belt-run")
        repo  (fx/git-repo! root "lib" {"a.txt" "a\n"})
        calls (atom [])]
    {:root root :repo repo :calls calls
     :ctx {:workspace (ws/git-workspace {:root (str root "/wt")})
           :board     (board/memory-board {})
           :ledger    (run/memory-ledger)
           :wave-fn   (fx/scripted-wave script calls)}}))

(defn- with-cards [ctx ids]
  (assoc ctx :board (board/memory-board (into {} (for [id ids] [id {:id id :status "todo"}])))))

(defn- verdicts [res] (update-vals (get-in res [:ok :records]) :verdict))

(deftest every-verdict-from-one-run
  (let [{:keys [repo ctx calls]} (setup {"fails" :fail "lazy" :no-commit "liar" :bad-commit "slow" :pending})
        ids ["good" "fails" "lazy" "liar" "slow"]
        ctx (with-cards ctx ids)
        res (run/run-belt! {:jobs (mapv #(fx/job repo %) ids)} ctx)]
    (is (result/ok? res))
    (is (= {"good"  :belt/ready-for-review
            "fails" :belt/worker-failed
            "lazy"  :belt/no-commit
            "liar"  :belt/verify-failed
            "slow"  :belt/worker-failed}
           (verdicts res)))
    (testing "one wave, one dispatch, every member in parallel"
      (is (= 1 (count @calls)))
      (is (= 5 (count (:tasks (:step (first @calls))))))
      (is (= "zip" (:strategy (:step (first @calls))))))
    (testing "the liar's claim is recorded but the verdict comes from tier 1's own verification"
      (is (= "all tests pass" (get-in res [:ok :records "liar" :outcome :result :result])))
      (is (= 1 (get-in res [:ok :records "liar" :verification :exit]))))
    (testing "verification is not run when it cannot change the verdict"
      (is (:skipped? (get-in res [:ok :records "fails" :verification])))
      (is (:skipped? (get-in res [:ok :records "lazy" :verification]))))
    (testing "every card went inprogress, then to its verdict's status, with a report"
      (let [st @(:state (:board ctx))]
        (is (= {"good" "inreview" "fails" "todo" "lazy" "todo" "liar" "todo" "slow" "todo"}
               (update-vals (:cards st) :status)))
        (is (every? (set (:moves st)) (for [id ids] [id "inprogress"])))
        (is (= (set ids) (set (map :card-id (:reports st)))))
        (is (every? #(some #{"belt"} (:tags %)) (:reports st)))))
    (testing "counts"
      (is (= {:belt/ready-for-review 1 :belt/worker-failed 2 :belt/no-commit 1 :belt/verify-failed 1}
             (get-in res [:ok :counts]))))))

(deftest a-clean-worker-that-changed-nothing-is-not-verified
  (let [{:keys [repo ctx]} (setup {"idle" :nothing})
        res (run/run-belt! {:jobs [(fx/job repo "idle")]} ctx)
        rec (get-in res [:ok :records "idle"])]
    (is (= :belt/no-commit (:verdict rec)))
    (is (false? (get-in rec [:inspection :dirty?])))
    (is (:skipped? (:verification rec)) "zero commits cannot pass review, so tier 1 spends nothing verifying")))

(deftest a-worker-that-writes-into-the-main-checkout-is-flagged
  (let [{:keys [repo ctx]} (setup {})
        ctx (assoc ctx :wave-fn (fx/scripted-wave {"sneaky" [:escape repo]}))
        res (run/run-belt! {:jobs [(fx/job repo "sneaky") (assoc (fx/job repo "honest") :job/repo repo)]} ctx)
        recs (get-in res [:ok :records])]
    (is (true? (get-in recs ["sneaky" :repo-changed?])))
    (is (str/includes? (get-in recs ["sneaky" :note]) "WARNING: the main checkout"))
    (testing "the verdict itself is still computed from the worktree; the warning is for the reviewer"
      (is (= :belt/ready-for-review (get-in recs ["sneaky" :verdict]))))))

(deftest a-quiet-wave-raises-no-warning
  (let [{:keys [repo ctx]} (setup {})
        res (run/run-belt! {:jobs [(fx/job repo "a")]} ctx)]
    (is (nil? (get-in res [:ok :records "a" :repo-changed?])))
    (is (not (str/includes? (get-in res [:ok :records "a" :note]) "WARNING")))))

(deftest a-failed-dependency-blocks-its-whole-subtree-but-not-its-siblings
  (let [{:keys [repo ctx calls]} (setup {"root-bad" :fail})
        jobs [(fx/job repo "root-ok") (fx/job repo "root-bad")
              (fx/job repo "child-ok" :job/depends-on ["root-ok"]
                      :job/verify "test -f child-ok.txt && test -f root-ok.txt")
              (fx/job repo "child-bad" :job/depends-on ["root-bad"])
              (fx/job repo "grandchild" :job/depends-on ["child-bad" "child-ok"])]
        res (run/run-belt! {:jobs jobs} ctx)
        recs (get-in res [:ok :records])]
    (is (= {"root-ok" :belt/ready-for-review "root-bad" :belt/worker-failed
            "child-ok" :belt/ready-for-review "child-bad" :belt/blocked "grandchild" :belt/blocked}
           (verdicts res)))
    (is (= ["root-bad"] (get-in recs ["child-bad" :blocked-by])))
    (is (= ["child-bad"] (get-in recs ["grandchild" :blocked-by])))
    (testing "the child built on its dependency's branch, so its verification saw the parent's file"
      (is (= 0 (get-in recs ["child-ok" :verification :exit]))))
    (testing "blocked jobs are never dispatched and waves with nothing runnable dispatch nothing"
      (is (= [["root-ok" "root-bad"] ["child-ok"]]
             (mapv (fn [c] (mapv #(second (re-find #"(?m)^id: (.+)$" %)) (:tasks (:step c)))) @calls))))))

(deftest a-refused-dispatch-fails-every-member-of-the-wave
  (let [{:keys [repo ctx]} (setup {})
        ctx (assoc ctx :wave-fn (fn [_ _] {:error :wave/unknown-provider :details {:unknown [:nope]}}))
        res (run/run-belt! {:jobs [(fx/job repo "a") (fx/job repo "b")]} ctx)]
    (is (= {"a" :belt/worker-failed "b" :belt/worker-failed} (verdicts res)))
    (is (str/includes? (get-in res [:ok :records "a" :outcome :error-message]) "unknown-provider"))))

(deftest a-workspace-that-cannot-be-prepared-is-its-own-verdict
  (let [{:keys [root repo ctx]} (setup {})
        _   (.mkdirs (io/file root "wt/lib/taken"))
        res (run/run-belt! {:jobs [(fx/job repo "taken") (fx/job repo "free")]} ctx)]
    (is (= {"taken" :belt/workspace-failed "free" :belt/ready-for-review} (verdicts res)))
    (is (= :belt/worktree-exists (get-in res [:ok :records "taken" :workspace-error :error])))))

(deftest an-invalid-manifest-runs-nothing
  (let [{:keys [repo ctx calls]} (setup {})]
    (is (= :belt/dependency-cycle
           (:error (run/run-belt! {:jobs [(fx/job repo "a" :job/depends-on ["b"])
                                          (fx/job repo "b" :job/depends-on ["a"])]} ctx))))
    (is (empty? @calls))))

(deftest the-ledger-holds-the-run-and-a-file-ledger-round-trips-it
  (let [{:keys [root repo ctx]} (setup {})
        ledger (run/file-ledger (str root "/ledger"))
        res    (run/run-belt! {:jobs [(fx/job repo "a")]} (assoc ctx :ledger ledger :run-id "belt-test-1"))
        loaded (run/load-run ledger "belt-test-1")]
    (is (result/ok? res))
    (is (= ["belt-test-1"] (run/list-runs ledger)))
    (is (= :done (:status loaded)))
    (is (= :belt/ready-for-review (get-in loaded [:records "a" :verdict])))
    (is (= (get-in res [:ok :records "a" :workspace :branch]) (get-in loaded [:records "a" :workspace :branch])))
    (is (= {:belt/ready-for-review 1} (:counts loaded)))
    (is (= :done (:status (run/run-status "belt-test-1"))))))

(deftest start-belt-runs-in-the-background
  (let [{:keys [repo ctx]} (setup {})
        {:keys [run-id future]} (run/start-belt! {:jobs [(fx/job repo "bg")]} ctx)]
    (is (result/ok? (deref future 60000 nil)))
    (is (= :done (:status (run/run-status run-id))))))

;; =============================================================================
;; Review
;; =============================================================================

(defn- ran [script ids]
  (let [{:keys [repo ctx] :as s} (setup script)
        ctx (with-cards ctx ids)
        res (run/run-belt! {:jobs (mapv #(fx/job repo %) ids)} (assoc ctx :run-id "belt-rv"))]
    (assoc s :ctx ctx :res res)))

(deftest the-queue-holds-only-undecided-ready-jobs
  (let [{:keys [ctx]} (ran {"bad" :fail} ["ok1" "ok2" "bad"])]
    (is (= ["ok1" "ok2"] (mapv :job-id (review/queue (:ledger ctx) "belt-rv"))))
    (review/reject! ctx "belt-rv" "ok1" "not what the card asked for")
    (is (= ["ok2"] (mapv :job-id (review/queue (:ledger ctx) "belt-rv"))))))

(deftest approve-merges-cleans-up-and-closes-the-card
  (let [{:keys [repo ctx res]} (ran {} ["ok"])
        wt  (get-in res [:ok :records "ok" :workspace :path])
        r   (review/approve! ctx "belt-rv" "ok")]
    (is (result/ok? r))
    (is (.isFile (io/file repo "ok.txt")))
    (is (= (get-in r [:ok :merge-sha]) (str/trim (fx/sh! repo "git" "rev-parse" "HEAD"))))
    (is (not (.exists (io/file wt))))
    (is (= "done" (get-in @(:state (:board ctx)) [:cards "ok" :status])))
    (is (= :approved (get-in (run/load-run (:ledger ctx) "belt-rv") [:records "ok" :review :decision])))
    (testing "a decision is final"
      (is (= :belt/already-decided (:error (review/approve! ctx "belt-rv" "ok"))))
      (is (= :belt/already-decided (:error (review/reject! ctx "belt-rv" "ok" "late")))))))

(deftest approve-refuses-what-is-not-ready-and-what-no-longer-verifies
  (let [{:keys [repo ctx res]} (ran {"bad" :fail} ["ok" "bad"])
        head (str/trim (fx/sh! repo "git" "rev-parse" "HEAD"))]
    (is (= :belt/not-reviewable (:error (review/approve! ctx "belt-rv" "bad"))))
    (is (= :belt/no-such-job (:error (review/approve! ctx "belt-rv" "ghost"))))
    (testing "the branch was changed after the run so it no longer verifies: verification on the tip catches it, nothing lands"
      (let [wt (get-in res [:ok :records "ok" :workspace :path])]
        (fx/sh! wt "git" "rm" "-q" "ok.txt")
        (fx/sh! wt "git" "-c" "user.email=w@w" "-c" "user.name=w" "commit" "-qm" "oops")
        (is (= :belt/verify-failed-on-tip (:error (review/approve! ctx "belt-rv" "ok"))))
        (is (= head (str/trim (fx/sh! repo "git" "rev-parse" "HEAD"))))
        (let [rec (get-in (run/load-run (:ledger ctx) "belt-rv") [:records "ok"])]
          (is (nil? (:review rec)))
          (is (= :belt/verify-failed-on-tip (get-in rec [:land-failure :error]))))
        (testing "a held job goes back through the rerun manifest with the reason"
          (is (str/includes? (->> (review/rerun-manifest (:ledger ctx) "belt-rv") :jobs
                                  (filter #(= "ok" (:job/id %))) first :job/brief)
                             "once merged onto the current tip of main")))))))

(deftest reobserve-judges-a-worker-that-outlived-its-wave
  (let [{:keys [ctx res]} (ran {"late" :pending} ["late"])
        wt (get-in res [:ok :records "late" :workspace :path])]
    (is (= :belt/worker-failed (get-in res [:ok :records "late" :verdict])))
    (testing "the worker finishes after the verdict: it commits into its worktree"
      (spit (io/file wt "late.txt") "done\n")
      (fx/sh! wt "git" "add" "late.txt")
      (fx/sh! wt "git" "-c" "user.email=w@w" "-c" "user.name=w" "commit" "-qm" "late work"))
    (let [r (review/reobserve! ctx "belt-rv" "late")]
      (is (= {:verdict :belt/ready-for-review :commits 1 :exit 0} (:ok r)))
      (is (= "inreview" (get-in @(:state (:board ctx)) [:cards "late" :status])))
      (is (= :belt/ready-for-review (get-in (run/load-run (:ledger ctx) "belt-rv") [:records "late" :verdict])))
      (is (= ["late"] (mapv :job-id (review/queue (:ledger ctx) "belt-rv"))) "it now waits for review")
      (is (some #(some #{"belt-reobserved"} (:tags %)) (:reports @(:state (:board ctx))))))
    (testing "a worker that still delivered nothing stays a failure"
      (let [{:keys [ctx]} (ran {"idle" :nothing} ["idle"])]
        (is (= :belt/no-commit (get-in (review/reobserve! ctx "belt-rv" "idle") [:ok :verdict])))))
    (testing "refusals"
      (review/approve! ctx "belt-rv" "late")
      (is (= :belt/already-decided (:error (review/reobserve! ctx "belt-rv" "late"))))
      (is (= :belt/no-such-job (:error (review/reobserve! ctx "belt-rv" "ghost")))))))

(deftest reject-discards-and-feeds-the-rerun
  (let [{:keys [repo ctx res]} (ran {"liar" :bad-commit "crash" :fail} ["ok" "liar" "crash"])
        wt (get-in res [:ok :records "ok" :workspace :path])]
    (is (result/ok? (review/reject! ctx "belt-rv" "ok" "Use the existing helper instead of a new file.")))
    (is (not (.exists (io/file wt))))
    (is (not (str/includes? (fx/sh! repo "git" "branch") "belt/ok")))
    (is (= "todo" (get-in @(:state (:board ctx)) [:cards "ok" :status])))
    (let [m      (review/rerun-manifest (:ledger ctx) "belt-rv")
          briefs (into {} (map (juxt :job/id :job/brief)) (:jobs m))]
      (is (= #{"ok" "liar" "crash"} (set (keys briefs))))
      (is (str/includes? (briefs "ok") "Use the existing helper instead of a new file."))
      (is (str/includes? (briefs "liar") "verification command failed (exit 1)"))
      (is (str/includes? (briefs "crash") "venice API error: 500"))
      (is (str/starts-with? (briefs "ok") "Do ok") "the original brief is kept, the history appended"))))
