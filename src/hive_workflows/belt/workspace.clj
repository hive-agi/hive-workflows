(ns hive-workflows.belt.workspace
  "Belt git boundary: IWorkspace port, GitWorkspace over the git CLI with a
   timeout-bounded process runner. One worktree per job on branch belt/<id>,
   under a root outside the repository (default ~/.cache/hive-belt/worktrees).
   Untracked local.deps.edn is copied in with relative :local/root made absolute.
   integrate! lands a branch on an explicit target through a temporary
   integration worktree, never through the main checkout."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as result :refer [rescue]]
            [hive-workflows.belt.core :as core]
            [hive-workflows.belt.resolve :as resolve]
            [hive-workflows.belt.keep :as keep]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defprotocol IWorkspace
  (prepare! [this job opts]
    "Create the job's worktree. opts {:base-ref ref?}; the ref defaults to
     :job/base. ok {:path :branch :base-sha :repo} or err.")
  (inspect [this workspace]
    "{:head-sha :commits :dirty? :diffstat} of the worktree against its base.")
  (verify! [this job workspace]
    "Re-run :job/verify in the worktree: {:exit :out :timed-out?}.")
  (repo-state [this repo]
    "{:head :status} of the repository's MAIN checkout, compared before and after
     a wave to catch a worker that wrote outside its worktree.")
  (discard! [this workspace]
    "Remove the worktree and delete its branch. ok {:removed path} or err.")
  (merge! [this job workspace]
    "Merge the job branch into the repository's checked-out branch with a merge
     commit, signed under the :required signing policy. ok {:merge-sha} or err:
     :belt/unsigned-commits {:commits} (nothing merged), :belt/signature-check-failed,
     :belt/merge-failed (a conflicting or unsignable merge is aborted).")
  (integrate! [this job workspace opts]
    "Land the job branch on the tip of an EXPLICIT target branch without touching
     any checkout mid-merge. A temporary detached worktree is created at the
     target tip, the branch is merged there (signed as merge! signs), a git
     conflict in Clojure sources is resolved form by form when every conflicted
     file resolves cleanly, :job/verify runs on the merged tree, and only on green
     the target ref advances: `git update-ref` with the old value as a CAS, or
     `merge --ff-only` inside the worktree that has the target checked out. The
     temporary worktree is always removed.
     opts {:target branch? :verify? true}; :target defaults to the branch the
     repository's main checkout has checked out, resolved once, up front.
     ok {:verdict :belt/landed :merge-sha :target :previous :resolved [path]} or err:
       :belt/merge-conflict {:target :files [path] :conflicts [qn] :unresolved [..]}
       :belt/verify-failed-on-tip {:target :tip :exit :out}
       :belt/unsigned-commits, :belt/signature-check-failed, :belt/no-target,
       :belt/unknown-target, :belt/unknown-branch, :belt/integration-failed,
       :belt/merge-failed, :belt/land-failed (the target moved or the checkout
       holding it refused the fast-forward; nothing landed)."))

;; =============================================================================
;; Process runner
;; =============================================================================

(def ^:private max-output-chars 20000)

(defn- clip-tail [^String s]
  (if (> (count s) max-output-chars)
    (subs s (- (count s) max-output-chars))
    s))

(defn run
  "Run `argv` in `dir` with stderr merged into stdout. Kills the process tree
   after `timeout-ms`. {:exit int :out string :timed-out? bool}; exit is -1 on
   timeout, -2 when the process could not start, -3 (:interrupted? true) when the
   calling thread was interrupted (the process is left to finish). Output is awaited at most
   10 s after exit (a grandchild can hold the pipe open).
   :raw? true keeps stdout byte for byte (no clipping, stderr discarded), for
   file contents."
  [{:keys [dir timeout-ms env raw?] :or {timeout-ms 120000}} argv]
  (try
    (let [pb (doto (ProcessBuilder. ^java.util.List (mapv str argv))
               (.redirectErrorStream (not raw?)))
          _  (when dir (.directory pb (io/file dir)))
          _  (when env (let [m (.environment pb)] (doseq [[k v] env] (.put m (str k) (str v)))))
          _  (when raw? (.redirectError pb java.lang.ProcessBuilder$Redirect/DISCARD))
          p  (.start pb)
          out (future (slurp (.getInputStream p)))
          clip (if raw? identity clip-tail)
          done? (.waitFor p timeout-ms java.util.concurrent.TimeUnit/MILLISECONDS)]
      (if done?
        {:exit (.exitValue p) :out (clip (deref out 10000 "")) :timed-out? false}
        (do (doseq [h (iterator-seq (.iterator (.descendants (.toHandle p))))]
              (.destroyForcibly ^java.lang.ProcessHandle h))
            (.destroyForcibly p)
            {:exit -1 :out (clip (deref out 2000 "")) :timed-out? true})))
    (catch InterruptedException _
      (.interrupt (Thread/currentThread))
      {:exit -3 :out "interrupted before the command finished" :timed-out? false :interrupted? true})
    (catch Exception e
      {:exit -2 :out (str (.getMessage e)) :timed-out? false})))

(defn- git [repo timeout-ms & args]
  (run {:dir repo :timeout-ms timeout-ms} (into ["git"] args)))

(defn- ok-out [r] (when (zero? (:exit r)) (str/trim (:out r))))

;; =============================================================================
;; Local config carried into a worktree
;; =============================================================================

(def default-carry-files
  "Untracked files copied from the repository root into each worktree when present."
  ["local.deps.edn"])

(defn absolutize-local-roots
  "Rewrite every relative `:local/root \"path\"` in `text` to an absolute path
   resolved against `base-dir`. Absolute paths are left alone."
  [text base-dir]
  (str/replace text #":local/root\s+\"([^\"]+)\""
               (fn [[whole path]]
                 (if (str/starts-with? path "/")
                   whole
                   (str ":local/root \""
                        (.getCanonicalPath (io/file base-dir path))
                        "\"")))))

(defn- carry-files! [repo path files]
  (vec (for [f files
             :let [src (io/file repo f)]
             :when (.isFile src)]
         (do (spit (io/file path f) (absolutize-local-roots (slurp src) repo))
             f))))

;; =============================================================================
;; Git workspace
;; =============================================================================

(defn merge-args
  "git arguments (after `git`) for a merge that creates a commit. `signing`
   :config leaves signing to commit.gpgsign; any other value (:required is the
   default) passes -S, so the commit is signed whatever the ambient config says."
  [signing & args]
  (into (if (= :config signing) ["merge"] ["merge" "-S"]) args))

(defn commit-args
  "git arguments that conclude a merge whose conflicts were resolved, signed
   under the same policy as merge-args."
  [signing]
  (if (= :config signing) ["commit" "--no-edit"] ["commit" "-S" "--no-edit"]))

(defn dependency-merge-args
  "git arguments for merging dependency `mref` into a fresh job worktree.
   :config attributes the commit to hive-belt; otherwise it is signed and keeps
   the configured committer identity, which the signature has to match."
  [signing mref]
  (let [args (merge-args signing "--no-edit" "--no-ff" mref)]
    (if (= :config signing)
      (into ["-c" "user.name=hive-belt" "-c" "user.email=belt@hive.local"] args)
      args)))

(defn unsigned-shas
  "Shas, in input order, of the commits in `raw` (the output of
   `git rev-list --format=raw`) whose header has no gpgsig or gpgsig-sha256 field."
  [raw]
  (->> (str/split (str "\n" raw) #"\ncommit ")
       (remove str/blank?)
       (keep (fn [block]
               (let [[sha & lines] (str/split-lines block)
                     headers       (take-while (complement str/blank?) lines)]
                 (when-not (some #(re-find #"^gpgsig(-sha256)? " %) headers)
                   (str/trim sha)))))
       vec))

(defn- unsigned-commits
  "ok [sha ...] of the unsigned commits `branch` would bring onto `from`, or err
   :belt/signature-check-failed when git cannot list them."
  [repo from branch]
  (let [r (git repo 30000 "rev-list" "--format=raw" (str from ".." branch))]
    (if (zero? (:exit r))
      (result/ok (unsigned-shas (:out r)))
      (result/err :belt/signature-check-failed {:repo repo :branch branch :out (:out r)}))))

(defn- signature-gate
  "nil when every commit `branch` brings onto `from` is signed (or signing is
   left to config), else the err to return."
  [signing repo from branch]
  (let [unsigned (if (= :config signing) (result/ok []) (unsigned-commits repo from branch))]
    (cond
      (result/err? unsigned) unsigned
      (seq (:ok unsigned))
      (result/err :belt/unsigned-commits
                  {:repo repo :branch branch :commits (:ok unsigned)
                   :hint "every commit the belt merges must be signed; re-sign the branch or discard it"}))))

(defn checkout-of
  "The worktree path that has `ref` (refs/heads/...) checked out, read from
   `git worktree list --porcelain`, or nil."
  [porcelain ref]
  (some (fn [block]
          (let [lines (str/split-lines block)]
            (when (some #{(str "branch " ref)} lines)
              (some #(when (str/starts-with? % "worktree ") (subs % 9)) lines))))
        (str/split (str porcelain) #"\n\s*\n")))

(defn- merge-message [job]
  (str "belt: " (:job/title job) " (" (:job/id job) ")"))

;; -----------------------------------------------------------------------------
;; integrate! stages
;; -----------------------------------------------------------------------------

(defn- stage-blob
  "Content of `path` at merge stage `n` (1 base, 2 ours, 3 theirs), or nil when
   that side has no such file."
  [dir n path]
  (let [r (run {:dir dir :timeout-ms 30000 :raw? true} ["git" "show" (str ":" n ":" path)])]
    (when (zero? (:exit r)) (:out r))))

(defn- resolve-conflicts!
  "Try the form-level resolver on the conflicted `files` of the merge in `dir`.
   When every file resolves cleanly the results are written and staged and the
   answer is ok {:resolved [path]}; otherwise nothing is written and the answer
   is err :belt/merge-conflict."
  [dir files merge-forms]
  (let [sides (into {} (for [f files]
                         [f {:base   (stage-blob dir 1 f)
                             :ours   (stage-blob dir 2 f)
                             :theirs (stage-blob dir 3 f)}]))
        r     (resolve/resolve-files merge-forms sides)]
    (if-not (:clean? r)
      (result/err :belt/merge-conflict (assoc (select-keys r [:conflicts :unresolved])
                                              :files (vec (sort files))))
      (do (doseq [[f text] (:files r)]
            (spit (io/file dir f) text))
          (let [add (apply git dir 30000 "add" "--" files)]
            (if (zero? (:exit add))
              (result/ok {:resolved (vec (sort files))})
              (result/err :belt/merge-failed {:out (:out add)})))))))

(defn- merge-on-tip!
  "Merge `branch` in the integration worktree `dir`. ok {:resolved [path]} or err."
  [{:keys [signing merge-forms]} dir job branch]
  (let [r (apply git dir 120000 (merge-args signing "--no-ff" "-m" (merge-message job) branch))]
    (if (zero? (:exit r))
      (result/ok {:resolved []})
      (let [conflicted (->> (str/split-lines (or (ok-out (git dir 30000 "diff" "--name-only" "--diff-filter=U")) ""))
                            (remove str/blank?)
                            vec)]
        (if (empty? conflicted)
          (do (git dir 30000 "merge" "--abort")
              (result/err :belt/merge-failed {:branch branch :out (:out r)}))
          (let [res (resolve-conflicts! dir conflicted (resolve/merge-port merge-forms))]
            (if (result/err? res)
              (do (git dir 30000 "merge" "--abort") res)
              (let [c (apply git dir 120000 (commit-args signing))]
                (if (zero? (:exit c))
                  res
                  (do (git dir 30000 "merge" "--abort")
                      (result/err :belt/merge-failed {:branch branch :out (:out c)})))))))))))

(defn- land!
  "Advance `target-ref` from `old` to `new`. The worktree that has the target
   checked out, when there is one, is fast-forwarded (git refuses when that
   would clobber its local changes, or when the target moved); otherwise the ref
   is moved with `update-ref new old`, which refuses when it no longer points at
   `old`."
  [repo target-ref old new]
  (let [holder (checkout-of (ok-out (git repo 30000 "worktree" "list" "--porcelain")) target-ref)
        r      (if holder
                 (git holder 120000 "merge" "--ff-only" "--quiet" new)
                 (git repo 30000 "update-ref" "-m" "belt: integrate" target-ref new old))]
    (if (zero? (:exit r))
      (result/ok {:checkout holder})
      (result/err :belt/land-failed {:target-ref target-ref :expected old :out (:out r)
                                     :hint "the target moved or its checkout refused the fast-forward; land again"}))))

(defn- current-branch [repo]
  (ok-out (git repo 30000 "symbolic-ref" "--short" "-q" "HEAD")))

(defn- remove-integration-worktree! [repo dir]
  (git repo 60000 "worktree" "remove" "--force" dir)
  (when (.exists (io/file dir))
    (rescue nil (run {:timeout-ms 30000} ["rm" "-rf" dir])))
  (git repo 30000 "worktree" "prune"))

(defn- integrate-in!
  "Merge, verify and land inside the integration worktree `dir` (already at `old`)."
  [ws job {:keys [repo branch]} {:keys [target target-ref old verify?]} dir]
  (carry-files! repo dir (:carry ws))
  (let [m (merge-on-tip! ws dir job branch)]
    (if (result/err? m)
      (assoc m :target target :branch branch)
      (let [new (ok-out (git dir 30000 "rev-parse" "HEAD"))
            v   (when verify? (verify! ws job {:path dir}))]
        (if (and verify? (not= 0 (:exit v)))
          (result/err :belt/verify-failed-on-tip
                      {:target target :tip old :branch branch :exit (:exit v) :out (:out v)})
          (let [l (if (= new old) (result/ok {}) (land! repo target-ref old new))]
            (if (result/err? l)
              (assoc l :target target)
              (result/ok {:verdict   :belt/landed
                          :merge-sha new
                          :target    target
                          :previous  old
                          :resolved  (get-in m [:ok :resolved])}))))))))

(defrecord GitWorkspace [root carry verify-timeout-ms signing merge-forms]
  IWorkspace
  (prepare! [this job {:keys [base-ref merge-refs]}]
    (let [repo   (:job/repo job)
          branch (core/branch-name job)
          path   (core/worktree-path root job)
          top    (ok-out (git repo 30000 "rev-parse" "--show-toplevel"))
          ref    (or base-ref (:job/base job) "HEAD")
          base   (when top (ok-out (git repo 30000 "rev-parse" "--verify" (str ref "^{commit}"))))]
      (cond
        (nil? top)
        (result/err :belt/not-a-repository {:repo repo})

        (nil? base)
        (result/err :belt/unknown-base {:repo repo :base ref})

        (ok-out (git repo 30000 "rev-parse" "--verify" "--quiet" (str "refs/heads/" branch)))
        (result/err :belt/branch-exists {:repo repo :branch branch
                                         :hint "review, approve or discard the previous run of this job first"})

        (.exists (io/file path))
        (result/err :belt/worktree-exists {:path path})

        :else
        (do (.mkdirs (.getParentFile (io/file path)))
            (let [r (git repo 120000 "worktree" "add" "-b" branch path base)]
              (if-not (zero? (:exit r))
                (result/err :belt/worktree-add-failed {:repo repo :out (:out r)})
                (let [ws      {:path path :branch branch :base-sha base :repo repo}
                      kept    (apply git repo 30000 (keep/config-args branch job))
                      failed  (when (zero? (:exit kept))
                                (some (fn [mref]
                                        (let [m (apply git path 120000 (dependency-merge-args signing mref))]
                                          (when-not (zero? (:exit m)) [mref (:out m)])))
                                      merge-refs))]
                  (cond
                    (not (zero? (:exit kept)))
                    (do (discard! this ws)
                        (result/err :belt/keep-mark-failed {:repo repo :branch branch :out (:out kept)}))

                    failed
                    (do (discard! this ws)
                        (result/err :belt/dependency-merge-conflict
                                    {:repo repo :ref (first failed) :out (second failed)}))

                    :else
                    (let [carried (carry-files! repo path carry)
                          start   (ok-out (git path 30000 "rev-parse" "HEAD"))]
                      (result/ok (assoc ws :start-sha start :carried carried
                                        :merged (vec merge-refs))))))))))))

  (inspect [_ {:keys [path base-sha start-sha carried]}]
    (let [from      (or start-sha base-sha)
          head      (ok-out (git path 30000 "rev-parse" "HEAD"))
          commits   (some-> (ok-out (git path 30000 "rev-list" "--count" (str from "..HEAD")))
                            parse-long)
          porcelain (or (ok-out (git path 30000 "status" "--porcelain" "--untracked-files=all")) "")
          carried?  (set (map #(str "?? " %) carried))
          dirty     (remove carried? (remove str/blank? (str/split-lines porcelain)))]
      {:head-sha head
       :commits  (or commits 0)
       :dirty?   (boolean (seq dirty))
       :dirty    (vec dirty)
       :diffstat (or (ok-out (git path 30000 "diff" "--stat" (str from "..HEAD"))) "")}))

  (verify! [_ job {:keys [path]}]
    (run {:dir path :timeout-ms (or verify-timeout-ms 900000)}
         ["bash" "-lc" (:job/verify job)]))

  (repo-state [_ repo]
    {:head   (ok-out (git repo 30000 "rev-parse" "HEAD"))
     :status (ok-out (git repo 30000 "status" "--porcelain" "--untracked-files=normal"))})

  (discard! [_ {:keys [repo path branch]}]
    (let [rm (git repo 60000 "worktree" "remove" "--force" path)
          br (git repo 30000 "branch" "-D" branch)]
      (if (or (zero? (:exit rm)) (not (.exists (io/file path))))
        (result/ok {:removed path :branch-deleted? (zero? (:exit br))})
        (result/err :belt/discard-failed {:path path :out (:out rm)}))))

  (merge! [_ job {:keys [repo branch]}]
    (or (signature-gate signing repo "HEAD" branch)
        (let [r (apply git repo 120000 (merge-args signing "--no-ff" "-m" (merge-message job) branch))]
          (if (zero? (:exit r))
            (result/ok {:merge-sha (ok-out (git repo 30000 "rev-parse" "HEAD"))})
            (do (git repo 30000 "merge" "--abort")
                (result/err :belt/merge-failed {:repo repo :branch branch :out (:out r)}))))))

  (integrate! [this job {:keys [repo branch] :as wsp} {:keys [target verify?] :or {verify? true}}]
    (let [target     (or target (current-branch repo))
          target-ref (str "refs/heads/" target)
          old        (when target
                       (ok-out (git repo 30000 "rev-parse" "--verify" "--quiet" (str target-ref "^{commit}"))))
          tip        (ok-out (git repo 30000 "rev-parse" "--verify" "--quiet" (str branch "^{commit}")))]
      (cond
        (nil? target) (result/err :belt/no-target {:repo repo :hint "the checkout is detached; name :target"})
        (nil? old)    (result/err :belt/unknown-target {:repo repo :target target})
        (nil? tip)    (result/err :belt/unknown-branch {:repo repo :branch branch})
        :else
        (or (signature-gate signing repo old branch)
            (let [dir (str (core/worktree-path root job) ".integrate-" (System/nanoTime))
                  _   (.mkdirs (.getParentFile (io/file dir)))
                  add (git repo 120000 "worktree" "add" "--detach" dir old)]
              (if-not (zero? (:exit add))
                (result/err :belt/integration-failed {:repo repo :out (:out add)})
                (try
                  (integrate-in! this job wsp {:target target :target-ref target-ref
                                               :old old :verify? verify?} dir)
                  (finally
                    (remove-integration-worktree! repo dir))))))))))

(def default-root
  "Where worktrees live unless the caller names a root."
  (str (System/getProperty "user.home") "/.cache/hive-belt/worktrees"))

(defn git-workspace
  "A GitWorkspace. opts {:root :carry :verify-timeout-ms :signing :merge-forms}.
   :signing is :required (default: merges pass -S and merge! refuses a branch
   holding an unsigned commit) or :config (git's own commit.gpgsign decides, no
   check). :merge-forms is the form-level three-way merge integrate! resolves
   Clojure conflicts with (the hive-carto.merge/merge-forms contract); nil
   soft-resolves hive-carto's, :none disables resolution."
  ([] (git-workspace {}))
  ([{:keys [root carry verify-timeout-ms signing merge-forms]}]
   (->GitWorkspace (or root default-root) (or carry default-carry-files) verify-timeout-ms
                   (or signing :required) merge-forms)))

(defprotocol IChangedFiles
  (changed-files [this workspace]
    "Paths the job's own commits change: its start (after dependency merges)
     or base, to HEAD. A vector of repo-relative paths."))

(extend-protocol IChangedFiles
  GitWorkspace
  (changed-files [_ {:keys [path base-sha start-sha]}]
    (->> (str/split-lines (or (ok-out (git path 30000 "diff" "--name-only" (str (or start-sha base-sha) "..HEAD"))) ""))
         (remove str/blank?)
         vec)))
