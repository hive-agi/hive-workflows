(ns hive-workflows.belt.core
  "Two-tier belt, pure layer: kanban cards as jobs worked by agentic lings in
   per-job git worktrees, reviewed by tier 1.
     validate-manifest  manifest shape, branch collisions, dependencies acyclic,
                        unscoped verify gates
     waves / layer      dependency layering (Kahn), manifest order within a wave,
                        no two jobs of a wave declaring the same file
     held-files         a job's files the claims port says are held elsewhere
     worker-prompt      the task text a worker receives
     dispatch-params    one wave as ling-wave dispatch params (zip, one cwd per member)
     verdict            outcome + tier-1 inspection + tier-1 verification -> verdict
     report-note        the review note for one job"
  (:require [clojure.string :as str]
            [hive-dsl.result :as result]
            [hive-workflows.belt.gate-lint :as gate-lint]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; =============================================================================
;; Manifest
;; =============================================================================

(defn- slug
  "Lower-case [a-z0-9-] projection of `s`: non-empty (`x` + hash when `s` has no
   such characters), at most 48 characters, no leading or trailing `-`."
  [s]
  (let [trim-dashes #(str/replace % #"^-+|-+$" "")
        x (-> (str s) str/lower-case (str/replace #"[^a-z0-9]+" "-") trim-dashes)
        x (if (str/blank? x) (str "x" (Integer/toHexString (hash (str s)))) x)]
    (trim-dashes (if (> (count x) 48) (subs x 0 48) x))))

(defn branch-name
  "The branch a job's worker commits on: belt/<job-id slug>."
  [job]
  (str "belt/" (slug (:job/id job))))

(defn worktree-path
  "Absolute worktree directory for `job` under `root`: <root>/<repo dir name>/<job-id slug>."
  [root job]
  (let [repo-name (last (remove str/blank? (str/split (:job/repo job) #"/")))]
    (str (str/replace root #"/+$" "") "/" (slug repo-name) "/" (slug (:job/id job)))))

(def required-job-keys
  "Keys a job must carry, each a non-blank string."
  [:job/id :job/title :job/brief :job/repo :job/verify :job/provider])

(defn- blank? [x] (or (nil? x) (and (string? x) (str/blank? x))))

(defn normalize-job
  "Fill a job's defaults: :job/base \"HEAD\", :job/depends-on [], :job/files []."
  [job]
  (-> job
      (update :job/base #(if (blank? %) "HEAD" %))
      (update :job/depends-on (fnil vec []))
      (update :job/files (fnil vec []))))

(defn- missing-keys [job]
  (vec (filter #(let [v (get job %)] (or (not (string? v)) (str/blank? v)))
               required-job-keys)))

(defn normalize-path
  "The absolute, lexically normalized spelling of `path` against `repo`: a
   relative path is resolved under `repo`, `.` segments and repeated `/` are
   dropped, `..` pops a segment. Pure: no filesystem access, symlinks are not
   followed."
  [repo path]
  (let [p    (str path)
        full (if (str/starts-with? p "/") p (str (str/replace (str repo) #"/+$" "") "/" p))
        segs (reduce (fn [acc s]
                       (case s
                         ("" ".") acc
                         ".."     (if (seq acc) (pop acc) acc)
                         (conj acc s)))
                     []
                     (str/split full #"/"))]
    (str "/" (str/join "/" segs))))

(defn job-files
  "The normalized file set a job declares: :job/files and the :file of every
   :job/spans entry, against :job/repo."
  [job]
  (into #{}
        (map #(normalize-path (:job/repo job) %))
        (concat (:job/files job) (keep :file (:job/spans job)))))

(defn- job-span
  "A :job/spans entry {:file :qn :mode} as a claim span. An entry with no :qn
   is the whole file; :mode is :body unless it names :signature."
  [repo {:keys [file qn mode]}]
  (let [qn (when-not (blank? qn) (str qn))]
    {:span/file (normalize-path repo file)
     :span/qn   qn
     :span/mode (cond
                  (nil? qn)                             :file
                  (= "signature" (some-> mode name))    :signature
                  :else                                 :body)}))

(defn schedule-job
  "`job` as a span planner reads it: {:job/id :job/depends-on :job/spans}. The
   spans are the declared :job/spans followed by every :job/files entry as a
   whole-file span."
  [job]
  (let [repo (:job/repo job)]
    {:job/id         (:job/id job)
     :job/depends-on (vec (:job/depends-on job))
     :job/spans      (into (mapv #(job-span repo %) (:job/spans job))
                           (map (fn [f] {:span/file (normalize-path repo f)
                                         :span/qn   nil
                                         :span/mode :file}))
                           (:job/files job))}))

(defn layer
  "Layer `jobs` by :job/depends-on (ids inside `jobs`) with Kahn's algorithm.
   {:waves [[job]] :unplaced [job]}: each wave keeps manifest order and a job
   lands in the first wave after all of its dependencies in which no earlier
   job (manifest order) of that wave declares one of its files (see
   job-files); a job that overlaps is pushed to a later wave. Jobs that declare
   no files never overlap. :unplaced is empty unless the dependencies contain a
   cycle, in which case it holds every job on or behind one. Dependencies on
   ids outside `jobs` count as satisfied; validate-manifest refuses them before
   layering.

   With a `planner` and at least one job that declares :job/spans, the waves
   are the planner's: it receives (mapv schedule-job jobs) and answers
   {:waves [[id]] :unplaced [id]}. An answer that is nil, or that does not
   place every job exactly once, is ignored and the file layering is used."
  ([jobs]
   (let [ids (set (map :job/id jobs))]
     (loop [placed #{} remaining (vec jobs) acc []]
       (let [ready?  (fn [j] (every? #(or (placed %) (not (ids %))) (:job/depends-on j)))
             wave    (:wave (reduce (fn [{:keys [taken] :as st} j]
                                      (let [fs (job-files j)]
                                        (if (and (ready? j) (not-any? taken fs))
                                          (-> st (update :wave conj j) (update :taken into fs))
                                          st)))
                                    {:wave [] :taken #{}}
                                    remaining))
             in-wave (set (map :job/id wave))]
         (if (or (empty? remaining) (empty? wave))
           {:waves acc :unplaced remaining}
           (recur (into placed in-wave)
                  (filterv #(not (in-wave (:job/id %))) remaining)
                  (conj acc wave)))))))
  ([jobs planner]
   (let [by-id   (into {} (map (juxt :job/id identity)) jobs)
         planned (when (and planner (some #(seq (:job/spans %)) jobs))
                   (planner (mapv schedule-job jobs)))
         placed  (concat (mapcat identity (:waves planned)) (:unplaced planned))]
     (if (and planned
              (= (count placed) (count jobs))
              (= (set placed) (set (keys by-id))))
       {:waves    (mapv #(mapv by-id %) (:waves planned))
        :unplaced (mapv by-id (:unplaced planned))}
       (layer jobs)))))

(defn held-files
  "The files of `job` (see job-files) that the `claims` port says are held
   outside the belt: [{:file path :holder h}], sorted by path. `claims` is a fn
   file -> holder or nil; nil claims holds nothing."
  [claims job]
  (if-not claims
    []
    (vec (for [f (sort (job-files job))
               :let [h (claims f)]
               :when (some? h)]
           {:file f :holder h}))))

(defn waves
  "The waves of `jobs` (see layer), or nil when their dependencies contain a cycle."
  [jobs]
  (let [{:keys [waves unplaced]} (layer jobs)]
    (when (empty? unplaced) waves)))

(defn validate-manifest
  "ok {:jobs [normalized] :waves [[job]]} or err:
     :belt/empty-manifest       no jobs
     :belt/missing-fields       {:job-id :missing [keys]} for the first offender
     :belt/duplicate-job        {:job-ids [ids]}
     :belt/branch-collision     {:branch :job-ids} distinct ids that share a branch
     :belt/unknown-dependency   {:job-id :unknown [ids]} for the first offender
     :belt/dependency-cycle     {:job-ids [ids on or behind a cycle]}
     :belt/unscoped-gate        {:job-id :findings} verify aimed wider than the job
   opts: {:planner f}, the span planner `layer` takes."
  ([manifest] (validate-manifest manifest nil))
  ([{:keys [jobs]} {:keys [planner]}]
   (let [jobs    (mapv normalize-job jobs)
         ids     (map :job/id jobs)
         idset   (set ids)
         unknown (fn [j] (vec (remove idset (:job/depends-on j))))
         by-branch (when (every? #(empty? (missing-keys %)) jobs)
                     (group-by #(vector (:job/repo %) (branch-name %)) jobs))
         collision (first (filter #(> (count (distinct (map :job/id (val %)))) 1) by-branch))]
     (cond
       (empty? jobs)
       (result/err :belt/empty-manifest {})

       (some #(seq (missing-keys %)) jobs)
       (let [j (first (filter #(seq (missing-keys %)) jobs))]
         (result/err :belt/missing-fields {:job-id (:job/id j) :missing (missing-keys j)}))

       (not= (count ids) (count idset))
       (result/err :belt/duplicate-job
                   {:job-ids (vec (for [[id n] (frequencies ids) :when (> n 1)] id))})

       collision
       (result/err :belt/branch-collision {:branch (second (key collision))
                                           :job-ids (vec (distinct (map :job/id (val collision))))})

       (some #(seq (unknown %)) jobs)
       (let [j (first (filter #(seq (unknown %)) jobs))]
         (result/err :belt/unknown-dependency {:job-id (:job/id j) :unknown (unknown j)}))

       (some #(seq (gate-lint/findings (:job/verify %))) jobs)
       (let [j (first (filter #(seq (gate-lint/findings (:job/verify %))) jobs))]
         (result/err :belt/unscoped-gate {:job-id (:job/id j) :findings (gate-lint/findings (:job/verify j))}))

       :else
       (let [{:keys [waves unplaced]} (layer jobs planner)]
         (if (seq unplaced)
           (result/err :belt/dependency-cycle {:job-ids (mapv :job/id unplaced)})
           (result/ok {:jobs jobs :waves waves})))))))

;; =============================================================================
;; Workspace naming
;; =============================================================================

;; =============================================================================
;; Worker prompt
;; =============================================================================

(defn worker-prompt
  "The complete task text a tier-2 worker receives for `job` in `workspace`
   {:path :branch}. Deterministic in its inputs (pinned by a golden test)."
  [job {:keys [path branch]}]
  (let [files (:job/files job)]
    (str
     ;; First line = the shout label (hive-agent bb-agentic/task-label).
     "# " (:job/title job) " (card " (:job/id job) ")\n"
     "\n"
     "You are a software engineer finishing ONE kanban card, alone, inside an isolated git worktree.\n"
     "\n"
     "## Card\n"
     (:job/title job) "\n"
     "id: " (:job/id job) "\n"
     "\n"
     "## Workspace\n"
     "- Working directory: " path "\n"
     "- It is a git worktree on branch `" branch "`. Commit there.\n"
     "- Start EVERY shell command with `cd " path " && `.\n"
     "- Read and write files only under " path " (use absolute paths).\n"
     "- Never run: git push, git checkout/switch to another branch, git reset --hard, git rebase, git branch -D, rm -rf outside the worktree.\n"
     "\n"
     "## Task\n"
     (str/trim (:job/brief job)) "\n"
     (when (seq files)
       (str "\n## Files likely involved\n"
            (str/join "" (map #(str "- " % "\n") files))))
     "\n"
     "## Definition of done\n"
     "1. Implement the task with the smallest change that satisfies it. Follow the code style around you.\n"
     "2. Run the verification command and make it pass:\n"
     "   cd " path " && " (:job/verify job) "\n"
     "3. Commit everything on the current branch, leaving no uncommitted changes:\n"
     "   cd " path " && git add -A && git commit -m \"<type>: <summary>\"\n"
     "4. Reply with a short report: the files you changed, the last lines of the verification output, and the commit sha.\n"
     "   If you could not finish, say exactly what blocked you. Never claim a success you did not observe.\n")))

;; =============================================================================
;; Dispatch
;; =============================================================================

(defn- provider-spec
  "One member's provider descriptor. :job/turns, when a map, is the member's
   turn lease ({:initial :hard-cap :max-extensions :judge :wrap-up?}), carried
   as :turn-budget so the ling-wave spawns it with that budget."
  [job workspace]
  (cond-> {:provider (:job/provider job) :cwd (:path workspace)}
    (not (blank? (:job/model job))) (assoc :model (:job/model job))
    (map? (:job/turns job))         (assoc :turn-budget (:job/turns job))))

(defn dispatch-params
  "One wave as the plan-step shape hive-workflows.method's LingWaveStrategy
   projects onto ling-wave dispatch: :tasks and :providers zipped 1:1, each
   provider carrying its job's worktree as :cwd (and its turn lease as
   :turn-budget when the job declares :job/turns). `pairs` is [[job workspace] ...].

   The collect deadline is :sliding: it re-arms while any member still makes
   progress, so a worker granted more turns is not folded as :pending by the
   clock that would have been right for its first grant. `opts` may set
   :deadline-policy :fixed to get one deadline of timeout-ms."
  ([pairs timeout-ms] (dispatch-params pairs timeout-ms {}))
  ([pairs timeout-ms {:keys [deadline-policy] :or {deadline-policy :sliding}}]
   (cond-> {:tasks           (mapv (fn [[j w]] (worker-prompt j w)) pairs)
            :providers       (mapv (fn [[j w]] (provider-spec j w)) pairs)
            :strategy        "zip"
            :deadline-policy deadline-policy
            :title           (str "belt wave: " (str/join ", " (map (comp :job/id first) pairs)))}
     timeout-ms (assoc :timeout-ms timeout-ms))))

;; =============================================================================
;; Verdict
;; =============================================================================

(def verdicts
  "Every verdict, the kanban status it sends the card to, and whether it is a
   success for the dependency wave that follows."
  {:belt/ready-for-review {:status "inreview" :success? true}
   :belt/worker-failed    {:status "todo"     :success? false}
   :belt/truncated        {:status "todo"     :success? false}
   :belt/no-commit        {:status "todo"     :success? false}
   :belt/dirty-worktree   {:status "todo"     :success? false}
   :belt/verify-failed    {:status "todo"     :success? false}
   :belt/blocked          {:status "todo"     :success? false}
   :belt/workspace-failed {:status "todo"     :success? false}
   :belt/deferred-held    {:status "todo"     :success? false}})

(defn truncated?
  "True when the worker's loop ended by running out of turns, as the member
   outcome reports it: a :max-turns termination, or a result map carrying the
   :max-turns? discriminator or a :max-turns constraint."
  [outcome]
  (let [r (:result outcome)]
    (boolean (or (= :max-turns (:termination outcome))
                 (and (map? r)
                      (or (true? (:max-turns? r))
                          (= :max-turns (:constraint r))))))))

(defn budget-of
  "The turn lease as the worker's result reports it ({:initial :granted :used
   :hard-cap :extensions}), or nil."
  [outcome]
  (let [r (:result outcome)]
    (when (map? r) (:budget r))))

(defn verdict
  "The verdict for a job from observations (the worker's own report is not an input).
     outcome       the member outcome {:status :completed|:failed|:pending :result ...}
     inspection    {:commits n :dirty? bool} of the job branch against its base
     verification  {:exit int} of tier 1 re-running :job/verify in the worktree
   Order: worker-failed, no-commit, dirty-worktree, verify-failed, ready-for-review.
   A worker that ran out of turns (see truncated?) and did not deliver is
   :belt/truncated instead of the delivery verdict it would otherwise get, so
   the next attempt is dispatched with more turns rather than a rebuke; one
   that ran out but still delivered a verified commit is ready for review."
  [{:keys [outcome inspection verification]}]
  (let [base (cond
               (not= :completed (:status outcome))       :belt/worker-failed
               (not (pos? (or (:commits inspection) 0))) :belt/no-commit
               (:dirty? inspection)                      :belt/dirty-worktree
               (not= 0 (:exit verification))             :belt/verify-failed
               :else                                     :belt/ready-for-review)]
    (if (and (truncated? outcome)
             (contains? #{:belt/no-commit :belt/dirty-worktree :belt/verify-failed} base))
      :belt/truncated
      base)))

(defn success? [v] (boolean (get-in verdicts [v :success?])))

(defn card-status [v] (get-in verdicts [v :status] "todo"))

(defn- worker-text [outcome]
  (let [r (:result outcome)]
    (str/trim (str (or (when (map? r) (:result r)) r (:error-message outcome) "")))))

(defn- tail-lines [s n]
  (let [ls (str/split-lines (str s))]
    (str/join "\n" (take-last n ls))))

(defn report-note
  "The review note tier 1 reads for one job. Deterministic (golden test)."
  [{:keys [job workspace verdict outcome inspection verification run-id blocked-by held-by workspace-error repo-changed?]}]
  (let [budget (budget-of outcome)]
    (str "# Belt report: " (:job/title job) "\n"
         "\n"
         (when repo-changed?
           (str "> WARNING: the main checkout of " (:job/repo job) " changed while this wave ran.\n"
                "> A worker may have written outside its worktree. Inspect `git status` there before approving.\n\n"))
         (when (truncated? outcome)
           (str "> The worker RAN OUT OF TURNS before finishing. Its branch may hold partial work; "
                "a rerun continues from it.\n\n"))
         "- card: " (:job/id job) "\n"
         "- run: " run-id "\n"
         "- verdict: " (name verdict) "\n"
         "- worker: " (:job/provider job) (when-not (blank? (:job/model job)) (str " / " (:job/model job))) "\n"
         (when budget
           (str "- turns: " (:used budget) " used of " (:granted budget) " granted"
                (when-let [cap (:hard-cap budget)] (str " (cap " cap ")"))
                (let [ext (:extensions budget)]
                  (when (seq ext)
                    (str ", " (count (filter #(= :verdict/granted (:verdict %)) ext)) " of "
                         (count ext) " extension requests granted")))
                "\n"))
         "- repo: " (:job/repo job) "\n"
         (when (seq blocked-by)
           (str "- blocked by: " (str/join ", " blocked-by) "\n"))
         (when (seq held-by)
           (str "- deferred, files held outside the belt: "
                (str/join ", " (map #(str (:file %) " (" (:holder %) ")") held-by)) "\n"))
         (when workspace-error
           (str "- workspace error: " (pr-str workspace-error) "\n"))
         (when workspace
           (str "- branch: " (:branch workspace) " (base " (:base-sha workspace) ")\n"
                "- worktree: " (:path workspace) "\n"))
         (when inspection
           (str "- commits: " (or (:commits inspection) 0) (when (:dirty? inspection) ", worktree DIRTY") "\n"))
         (when (or inspection verification)
           (str "- verification: `" (:job/verify job) "` "
                (if (some? (:exit verification)) (str "exit " (:exit verification)) "not run") "\n"))
         (when-let [ds (not-empty (str/trim (str (:diffstat inspection))))]
           (str "\n## Diffstat\n```\n" ds "\n```\n"))
         (when-let [out (not-empty (str/trim (str (:out verification))))]
           (str "\n## Verification output (tail)\n```\n" (tail-lines out 30) "\n```\n"))
         (when outcome
           (str "\n## Worker's own report (unverified)\n"
                (let [t (worker-text outcome)] (if (str/blank? t) "_empty_" t))
                "\n"))
         (when (= :belt/ready-for-review verdict)
           (str "\n## Review\n"
                "Approve merges `" (:branch workspace) "` into the base; reject sends the card back to todo with feedback.\n")))))
