(ns hive-workflows.belt.review
  "Tier-1 review of a belt run.
     queue           undecided :belt/ready-for-review records
     approve!        integrate the branch on the tip of the target (merge in a
                     temporary worktree, resolve Clojure conflicts form by form,
                     verify there, advance the ref only on green), remove the
                     job worktree, card -> done
     land-queue!     approve! every undecided ready job of a run in dependency
                     order; a job that does not land is held, the queue goes on
     reject!         remove worktree and branch, card -> todo, feedback attached
     rerun-manifest  undelivered jobs with briefs extended by what went wrong
   Never pushes."
  (:require [clojure.string :as str]
            [hive-dsl.result :as result :refer [rescue]]
            [hive-workflows.belt.board :as board]
            [hive-workflows.belt.core :as core]
            [hive-workflows.belt.run :as run]
            [hive-workflows.belt.workspace :as ws]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn queue
  "Undecided :belt/ready-for-review records of run `run-id` in `ledger`, as
   review rows."
  [ledger run-id]
  (let [r (run/load-run ledger run-id)]
    (vec (for [[id rec] (sort-by key (:records r))
               :when (and (= :belt/ready-for-review (:verdict rec))
                          (nil? (:review rec)))]
           {:job-id   id
            :title    (get-in rec [:job :job/title])
            :repo     (get-in rec [:job :job/repo])
            :branch   (get-in rec [:workspace :branch])
            :worktree (get-in rec [:workspace :path])
            :commits  (get-in rec [:inspection :commits])
            :diffstat (get-in rec [:inspection :diffstat])
            :verify   (get-in rec [:job :job/verify])
            :exit     (get-in rec [:verification :exit])}))))

(defn- decide!
  "Persist `review` onto the record atomically and return the updated run."
  [ledger run-id job-id review]
  (run/update-run! ledger run-id
                   #(assoc-in % [:records job-id :review]
                              (assoc review :at (str (java.time.Instant/now))))))

(defn- note! [board job-id content tags]
  (when board
    (rescue nil
      (when (board/card board job-id)
        (board/attach-report! board job-id {:content content :tags tags})))))

(defn- move! [board job-id status]
  (when board
    (rescue nil
      (when (board/card board job-id)
        (board/move! board job-id status)))))

(defn- held!
  "Record why a job did not land (it stays undecided: a rerun can fix it) and
   tell the card."
  [ledger board run-id job-id failure]
  (let [f (-> (select-keys failure [:error :target :conflicts :files :unresolved :exit :tip :out])
              (update :out #(some->> % str (take-last 4000) (apply str)))
              (assoc :at (str (java.time.Instant/now))))]
    (run/update-run! ledger run-id #(assoc-in % [:records job-id :land-failure] f))
    (note! board job-id
           (str "# Belt landing: held\n\n- card: " job-id "\n- run: " run-id
                "\n- reason: " (:error failure)
                (when-let [t (:target failure)] (str "\n- target: " t))
                (when (seq (:conflicts failure))
                  (str "\n- conflicting forms: " (str/join ", " (:conflicts failure))))
                "\n")
           ["belt" "belt-held" (str "belt-run:" run-id)])))

(defn approve!
  "Land an undecided ready-for-review job through the workspace's integrate!:
   merged onto the tip of the target in a temporary worktree, verified THERE
   (the job worktree is stale by the time it is reviewed), the target advanced
   only on green. ctx {:ledger :workspace :board}.
   opts {:reverify? true :target branch?}; :target defaults to the branch the
   repository's main checkout has checked out.
   ok {:merge-sha :target :resolved} or err:
     :belt/no-such-job, :belt/not-reviewable, :belt/already-decided, and the
     integrate! errors (:belt/merge-conflict {:conflicts [qn]},
     :belt/verify-failed-on-tip, ...), which are also recorded on the job as
     :land-failure so a rerun brief can name them."
  ([ctx run-id job-id] (approve! ctx run-id job-id {}))
  ([{:keys [ledger workspace board]} run-id job-id {:keys [reverify? target] :or {reverify? true}}]
   (let [rec (get-in (run/load-run ledger run-id) [:records job-id])
         {:keys [job] wsp :workspace} rec]
     (cond
       (nil? rec)                                   (result/err :belt/no-such-job {:run-id run-id :job-id job-id})
       (:review rec)                                (result/err :belt/already-decided {:review (:review rec)})
       (not= :belt/ready-for-review (:verdict rec)) (result/err :belt/not-reviewable {:verdict (:verdict rec)})
       :else
       (let [m (ws/integrate! workspace job wsp {:target target :verify? reverify?})]
         (if (result/err? m)
           (do (held! ledger board run-id job-id m) m)
           (let [{sha :merge-sha tgt :target resolved :resolved} (:ok m)]
             (rescue nil (ws/discard! workspace wsp))
             (move! board job-id "done")
             (note! board job-id
                    (str "# Belt review: approved\n\n- card: " job-id "\n- run: " run-id
                         "\n- merged: " (:branch wsp) " -> " (:repo wsp) " " tgt " @ " sha
                         (when (seq resolved)
                           (str "\n- conflicts resolved form by form in: " (str/join ", " resolved)))
                         "\n")
                    ["belt" "belt-approved" (str "belt-run:" run-id)])
             (decide! ledger run-id job-id {:decision :approved :merge-sha sha :target tgt})
             (result/ok {:merge-sha sha :target tgt :resolved resolved}))))))))

;; -----------------------------------------------------------------------------
;; Auto-land policy
;; -----------------------------------------------------------------------------

(defn- soft [sym] (rescue nil (requiring-resolve sym)))

(defn- repo-scope [repo]
  (last (remove str/blank? (str/split (str repo) #"/"))))

(defn host-impact
  "The :impact port over hive-git.carto/branch-impact (fn [job workspace] ->
   {:dependents n} or {:carto/unavailable true}), soft resolved with hive-git's
   CLI adapter; nil when hive-git is absent. The carto scope is the repository
   directory name."
  []
  (let [impact (soft 'hive-git.carto/branch-impact)
        cli    (soft 'hive-git.adapter.cli/->cli)]
    (when (and impact cli)
      (fn [_job {:keys [repo branch start-sha base-sha]}]
        (rescue {:carto/unavailable true}
          (impact (cli) repo branch (or start-sha base-sha) (repo-scope repo)))))))

(defn- diffstat-files
  "The file count of a `git diff --stat` summary line, or nil."
  [diffstat]
  (some->> (re-find #"(\d+) files? changed" (str diffstat)) second parse-long))

(defn- touched-files
  "How many files the job's own commits touch: the workspace port when it
   answers, else the recorded diffstat."
  [workspace rec]
  (or (when (satisfies? ws/IChangedFiles workspace)
        (some-> (rescue nil (ws/changed-files workspace (:workspace rec))) count))
      (diffstat-files (get-in rec [:inspection :diffstat]))))

(defn auto-gate
  "The pre-landing gates of the auto policy over measured facts, pure.
   policy {:max-files n? :max-dependents n?}; facts {:verdict :files n-or-nil
   :impact answer-or-nil} where :impact nil means no impact port is present.
   nil when the job may be integrated, else {:gate kw ...}:
     :verdict               not ready for review
     :files-unmeasured      :max-files set but the file count is unknown
     :max-files             {:files :max-files}
     :dependents-unmeasured :max-dependents set, a port exists, carto did not answer
     :max-dependents        {:dependents :max-dependents}"
  [{:keys [max-files max-dependents]} {:keys [verdict files impact]}]
  (cond
    (not= :belt/ready-for-review verdict)
    {:gate :verdict :verdict verdict}

    (and max-files (nil? files))
    {:gate :files-unmeasured :max-files max-files}

    (and max-files (> files max-files))
    {:gate :max-files :files files :max-files max-files}

    (and max-dependents impact (not (number? (:dependents impact))))
    {:gate :dependents-unmeasured :max-dependents max-dependents}

    (and max-dependents impact (> (:dependents impact) max-dependents))
    {:gate :max-dependents :dependents (:dependents impact) :max-dependents max-dependents}))

(defn- held-for-review!
  "Leave a job for a human: record why on the job (not a landing failure, so a
   rerun does not pick it up) and tell the card."
  [ledger board run-id job-id reason]
  (run/update-run! ledger run-id
                   #(assoc-in % [:records job-id :auto-held]
                              (assoc reason :at (str (java.time.Instant/now)))))
  (note! board job-id
         (str "# Belt auto-land: held for review\n\n- card: " job-id "\n- run: " run-id
              "\n- gate: " (name (:gate reason))
              (when-let [c (:cause reason)] (str "\n- cause: " c))
              "\n")
         ["belt" "belt-held-for-review" (str "belt-run:" run-id)])
  (assoc reason :job-id job-id :error :belt/held-for-review))

(defn- auto-land-one!
  "One job under the auto policy: the pre-landing gates, then approve! with
   verification on the tip forced on. ok as approve!, or the held-for-review
   row."
  [{:keys [ledger workspace board] :as ctx} impact run-id rec opts policy]
  (let [id     (get-in rec [:job :job/id])
        facts  {:verdict (:verdict rec)
                :files   (touched-files workspace rec)
                :impact  (when (and impact (:max-dependents policy))
                           (impact (:job rec) (:workspace rec)))}
        gate   (auto-gate policy facts)]
    (if gate
      (held-for-review! ledger board run-id id (assoc gate :files-touched (:files facts)))
      (let [r (approve! ctx run-id id (assoc opts :reverify? true))]
        (if (result/ok? r)
          r
          (held-for-review! ledger board run-id id
                            (merge {:gate  (if (= :belt/verify-failed-on-tip (:error r)) :verify-on-tip :integrate)
                                    :cause (:error r)}
                                   (select-keys r [:conflicts :files :target :exit]))))))))

(defn land-queue!
  "Land every undecided ready-for-review job of run `run-id` through approve!,
   in dependency order (core/layer over :job/depends-on; job id order within a
   layer, since each landing moves the tip the next one merges onto). A job that does not
   land is held and the queue goes on; a job whose dependency did not land is
   skipped as :belt/dependency-not-landed, since its branch carries that
   dependency's commits. opts as approve! (:target, :reverify?), plus
   :auto {:max-files n :max-dependents n}: opt-in policy under which a job lands
   only when its verdict is ready-for-review, its own commits touch at most
   :max-files files, its carto dependents (ctx :impact port, default
   host-impact; skipped when absent) are at most :max-dependents, and the merge
   verifies green on the tip. A job failing a gate is left undecided as
   {:error :belt/held-for-review :gate kw ...}.
   ok {:landed [{:job-id :merge-sha}] :held [{:job-id :error ...}]}."
  ([ctx run-id] (land-queue! ctx run-id {}))
  ([{:keys [ledger] :as ctx} run-id {:keys [auto] :as opts}]
   (let [run     (run/load-run ledger run-id)
         records (:records run)
         impact  (when auto (if (contains? ctx :impact) (:impact ctx) (host-impact)))
         opts    (dissoc opts :auto)
         ready   (keep (fn [{:keys [job-id]}]
                         ;; an auto-held job is a human's now: auto passes skip it
                         (when-not (and auto (get-in records [job-id :auto-held]))
                           (get-in records [job-id :job])))
                       (queue ledger run-id))
         order   (let [{:keys [waves unplaced]} (core/layer ready)] (concat (apply concat waves) unplaced))
         landed? (fn [id acc] (or (some #(= id (:job-id %)) (:landed acc))
                                  (= :approved (get-in records [id :review :decision]))))]
     (result/ok
      (reduce (fn [acc job]
                (let [id      (:job/id job)
                      missing (remove #(landed? % acc) (:job/depends-on job))]
                  (if (seq missing)
                    (update acc :held conj {:job-id id :error :belt/dependency-not-landed :missing (vec missing)})
                    (let [r (if auto
                              (auto-land-one! ctx impact run-id (get records id) opts auto)
                              (approve! ctx run-id id opts))]
                      (cond
                        (result/ok? r)
                        (update acc :landed conj (assoc (:ok r) :job-id id))

                        (= :belt/held-for-review (:error r))
                        (update acc :held conj r)

                        :else
                        (update acc :held conj (assoc (select-keys r [:error :conflicts :files :target :exit])
                                                      :job-id id)))))))
              {:landed [] :held []}
              order)))))

(defn reject!
  "Send a job back: remove its worktree and branch, card -> todo, feedback
   attached. Works for any undecided record, whatever its verdict.
   ok {:rejected job-id} or err :belt/no-such-job / :belt/already-decided."
  [{:keys [ledger workspace board]} run-id job-id feedback]
  (let [rec (get-in (run/load-run ledger run-id) [:records job-id])]
    (cond
      (nil? rec)     (result/err :belt/no-such-job {:run-id run-id :job-id job-id})
      (:review rec)  (result/err :belt/already-decided {:review (:review rec)})
      :else
      (do (when-let [wsp (:workspace rec)]
            (rescue nil (ws/discard! workspace wsp)))
          (move! board job-id "todo")
          (note! board job-id
                 (str "# Belt review: rejected\n\n- card: " job-id "\n- run: " run-id
                      "\n\n## Feedback\n" (str/trim (str feedback)) "\n")
                 ["belt" "belt-rejected" (str "belt-run:" run-id)])
          (decide! ledger run-id job-id {:decision :rejected :feedback (str feedback)})
          (result/ok {:rejected job-id})))))

(defn reobserve!
  "Judge an undecided job again from its worktree as it is NOW, treating the
   worker as finished: inspect, re-verify, recompute the verdict, attach a fresh
   report, move the card. For a worker that outlived the wave that dispatched it.
   ok {:verdict :commits :exit} or err :belt/no-such-job, :belt/already-decided,
   :belt/no-workspace."
  [{:keys [ledger workspace board]} run-id job-id]
  (let [run (run/load-run ledger run-id)
        rec (get-in run [:records job-id])
        wsp (:workspace rec)]
    (cond
      (nil? rec)    (result/err :belt/no-such-job {:run-id run-id :job-id job-id})
      (:review rec) (result/err :belt/already-decided {:review (:review rec)})
      (nil? wsp)    (result/err :belt/no-workspace {:verdict (:verdict rec)})
      :else
      (let [outcome (assoc (:outcome rec) :status :completed :reobserved? true)
            obs     (run/observe workspace (:job rec) wsp outcome)
            rec'    (merge rec {:outcome outcome :reobserved-at (str (java.time.Instant/now))} obs)
            v       (core/verdict rec')
            rec'    (assoc rec' :verdict v)]
        (note! board job-id (core/report-note (assoc rec' :run-id run-id))
               ["belt" "belt-reobserved" (str "belt-run:" run-id) (str "belt-verdict:" (name v))])
        (move! board job-id (core/card-status v))
        (run/update-run! ledger run-id
                         (fn [current]
                           (let [records (assoc (:records current) job-id rec')]
                             (assoc current :records records
                                    :counts (frequencies (map :verdict (vals records)))))))
        (result/ok {:verdict v
                    :commits (get-in obs [:inspection :commits])
                    :exit    (get-in obs [:verification :exit])})))))

(defn- land-summary
  "What a next attempt should know about a job that was ready but did not land."
  [{:keys [error target conflicts files exit out]}]
  (case error
    :belt/merge-conflict
    (str "Your branch was ready but did not merge onto the current tip of " target
         ": it conflicts with work that landed after you started"
         (when (seq files) (str ", in " (str/join ", " files)))
         "."
         (when (seq conflicts)
           (str " These forms were changed differently on both sides: " (str/join ", " conflicts) "."))
         " Start from the current " target ", keep what landed, and redo your change on top of it.")
    :belt/verify-failed-on-tip
    (str "Your branch verified on its own but the verification failed (exit " exit ") once merged onto the current tip of "
         target ": it does not compose with work that landed after you started. The output ended with:\n"
         (->> (str/split-lines (str out)) (take-last 25) (str/join "\n")))
    (str "Your branch was ready but did not land (" error ")."
         (when out (str " git said:\n" (->> (str/split-lines (str out)) (take-last 10) (str/join "\n")))))))

(defn- failure-summary
  "What a next attempt should know about `rec`."
  [rec]
  (let [review (:review rec)]
    (if (and (nil? review) (:land-failure rec))
      (land-summary (:land-failure rec))
      (case (:verdict rec)
        :belt/verify-failed (str "The verification command failed (exit " (get-in rec [:verification :exit]) "). Its output ended with:\n"
                                 (->> (str/split-lines (str (get-in rec [:verification :out]))) (take-last 25) (str/join "\n")))
        :belt/no-commit     "You did not commit. Leaving changes uncommitted means nothing is delivered."
        :belt/dirty-worktree (str "You left uncommitted changes: " (str/join ", " (get-in rec [:inspection :dirty])))
        :belt/worker-failed (str "The run ended without completing: " (or (get-in rec [:outcome :error-message]) "unknown error"))
        :belt/truncated     (let [b (core/budget-of (:outcome rec))]
                              (str "The previous run RAN OUT OF TURNS before delivering"
                                   (when b (str " (" (:used b) " turns used of " (:granted b) " granted"
                                                (when (seq (:extensions b))
                                                  (str ", " (count (:extensions b)) " extension requests"))
                                                ")"))
                                   ". The branch may already hold partial work: read it first and continue from it "
                                   "instead of starting over. Commit in small steps so progress survives. If you can see "
                                   "you will need more turns than you have, call request_turns EARLY with what you have "
                                   "completed and why the rest needs them."))
        (when (= :rejected (:decision review))
          (str "A reviewer rejected the change with this feedback:\n" (:feedback review)))))))

(defn rerun-manifest
  "A manifest of the jobs of run `run-id` that did not deliver (rejected, held
   at landing, or a failing verdict other than :belt/blocked), each brief
   extended with what went wrong. Blocked jobs are included when
   `include-blocked?`."
  ([ledger run-id] (rerun-manifest ledger run-id {}))
  ([ledger run-id {:keys [include-blocked?]}]
   (let [r (run/load-run ledger run-id)]
     {:jobs (vec (for [[_ rec] (sort-by key (:records r))
                       :let [v (:verdict rec) review (:review rec)]
                       :when (or (= :rejected (:decision review))
                                 (and (nil? review) (:land-failure rec))
                                 (and (nil? review) (not (core/success? v))
                                      (or include-blocked? (not= :belt/blocked v))))]
                   (let [why (failure-summary rec)]
                     (cond-> (:job rec)
                       why (update :job/brief #(str (str/trim %) "\n\n## Previous attempt\n" why))))))})))
