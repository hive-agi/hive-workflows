(ns hive-workflows.belt.run
  "Two-tier belt pipeline. run-belt! takes a manifest and ports:
     :workspace  IWorkspace
     :board      IBoard or nil
     :wave-fn    (fn [step run-id]) -> {:outcomes [member-outcome ...]} in member
                 order, or {:error kw :outcomes? ...}; default ling-wave-fn
                 (hive-workflows.method :ling-wave strategy)
     :ledger     ILedger or nil
     :claims     fn file -> holder or nil: files held by live agents outside
                 the belt; a job declaring one is deferred (:belt/deferred-held)
                 instead of dispatched. Absent: host-claims. nil: no claims.
     :planner    fn [schedule-jobs] -> {:waves [[id]] :unplaced [id]} or nil,
                 consulted only when a job declares :job/spans (see
                 core/layer). Absent: host-planner. nil: file layering.
     :after-wave (fn [run-id]) called once each wave has settled and been
                 saved (e.g. an auto-land pass); its ledger decisions are kept
   Per dependency wave: block jobs whose dependency did not succeed, prepare
   worktrees on the dependency branches, dispatch once, inspect and re-verify
   each worktree, record the verdict, move the card, attach the report."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as result :refer [rescue]]
            [hive-spi.workflow.strategy :as spi]
            [hive-workflows.belt.board :as board]
            [hive-workflows.belt.core :as core]
            [hive-workflows.belt.workspace :as ws]
            [hive-workflows.method :as method]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; =============================================================================
;; Ledger — durable run records, so review survives the process
;; =============================================================================

(defprotocol ILedger
  (save-run! [this run] "Persist the run map (keyed by :run-id). Returns run.")
  (load-run [this run-id] "The run map or nil.")
  (list-runs [this] "Run ids, newest first.")
  (update-run! [this run-id f]
    "Atomically replace run `run-id` with (f run): no concurrent update-run! on
     the same run can interleave. Returns the new run, or nil when absent."))

(defonce ^:private run-locks (java.util.concurrent.ConcurrentHashMap.))

(defn- run-lock
  "The JVM-wide lock object for one ledger file."
  [^java.io.File f]
  (.computeIfAbsent ^java.util.concurrent.ConcurrentHashMap run-locks (.getCanonicalPath f)
                    (reify java.util.function.Function (apply [_ _] (Object.)))))

(defn- write-atomically!
  "Write `text` to `f` through a sibling temp file and an atomic move, so a
   reader never sees a half-written run."
  [^java.io.File f text]
  (let [tmp (java.io.File. (.getParentFile f) (str "." (.getName f) ".tmp"))]
    (spit tmp text)
    (java.nio.file.Files/move (.toPath tmp) (.toPath f)
                              (into-array java.nio.file.CopyOption
                                          [java.nio.file.StandardCopyOption/REPLACE_EXISTING
                                           java.nio.file.StandardCopyOption/ATOMIC_MOVE]))))

(defrecord FileLedger [dir]
  ILedger
  (save-run! [_ run]
    (let [f (io/file dir (str (:run-id run) ".edn"))]
      (.mkdirs (io/file dir))
      (locking (run-lock f)
        (write-atomically! f (binding [*print-length* nil *print-level* nil] (pr-str run))))
      run))
  (load-run [_ run-id]
    (let [f (io/file dir (str run-id ".edn"))]
      (when (.isFile f) (edn/read-string (slurp f)))))
  (list-runs [_]
    (->> (.listFiles (io/file dir))
         (filter #(str/ends-with? (.getName ^java.io.File %) ".edn"))
         (sort-by #(.lastModified ^java.io.File %) >)
         (mapv #(str/replace (.getName ^java.io.File %) #"\.edn$" ""))))
  (update-run! [_ run-id f]
    (let [file (io/file dir (str run-id ".edn"))]
      (locking (run-lock file)
        (when (.isFile file)
          (let [run' (f (edn/read-string (slurp file)))]
            (write-atomically! file (binding [*print-length* nil *print-level* nil] (pr-str run')))
            run'))))))

(def default-ledger-dir
  (str (System/getProperty "user.home") "/.cache/hive-belt/runs"))

(defn file-ledger
  ([] (file-ledger default-ledger-dir))
  ([dir] (->FileLedger dir)))

(defrecord MemoryLedger [state]
  ILedger
  (save-run! [_ run] (swap! state assoc (:run-id run) run) run)
  (load-run [_ run-id] (get @state run-id))
  (list-runs [_] (vec (reverse (keys @state))))
  (update-run! [_ run-id f]
    (get (swap! state (fn [m] (if (contains? m run-id) (update m run-id f) m))) run-id)))

(defn memory-ledger [] (->MemoryLedger (atom (array-map))))

;; =============================================================================
;; Default wave fn: the workflow ling-wave method
;; =============================================================================

(defn ling-wave-fn
  "The :wave-fn over hive-workflows.method's LingWaveStrategy. A wave that
   completed only partially still yields its per-member outcomes; a refused
   dispatch yields {:error kw :details}. Members still :pending at the collect
   timeout are killed."
  [step run-id]
  (let [r        (spi/dispatch (:ling-wave method/strategies) step {:run-id run-id})
        outcomes (vec (or (get-in r [:ok :outcomes]) (:outcomes r)))
        wave-id  (or (get-in r [:ok :wave-id]) (:wave-id r))]
    (when (and wave-id (some #(= :pending (:status %)) outcomes))
      (rescue nil
        (when-let [kill! (requiring-resolve 'hive-agent.swarm.mcp-tool/handle-kill)]
          (kill! {:wave_id wave-id}))))
    (cond
      (result/ok? r)   {:outcomes outcomes :wave-id wave-id}
      (seq outcomes)   {:outcomes outcomes :wave-id wave-id :error (:error r)}
      :else            {:error (:error r) :details (dissoc r :error)})))

;; =============================================================================
;; One job, observed
;; =============================================================================

(defn- blocked-by
  "Dependencies of `job` whose verdict is not a success."
  [job records]
  (vec (remove #(core/success? (get-in records [% :verdict])) (:job/depends-on job))))

(defn- base-refs
  "{:base-ref :merge-refs} for `job`: its dependencies' branches, in order. A
   dependency already landed (its branch is gone) contributes its merge sha."
  [job records]
  (let [branches (keep #(or (get-in records [% :review :merge-sha])
                            (get-in records [% :workspace :branch]))
                       (:job/depends-on job))]
    (cond-> {}
      (seq branches)        (assoc :base-ref (first branches))
      (next branches)       (assoc :merge-refs (vec (rest branches))))))

(defn observe
  "Inspect and (when it can matter) verify a job whose worker finished.
   {:inspection :verification}; verification is {:skipped? true} unless the
   outcome completed with commits on a clean worktree."
  [workspace job wsp outcome]
  (let [inspection (ws/inspect workspace wsp)
        verify?    (and (= :completed (:status outcome))
                        (pos? (:commits inspection))
                        (not (:dirty? inspection)))
        verification (if verify?
                       (ws/verify! workspace job wsp)
                       {:exit nil :out "" :skipped? true})]
    {:inspection inspection :verification verification}))

(defn- settle!
  "Record a finished job: verdict, report, board move."
  [{:keys [board run-id]} {:keys [job] :as rec}]
  (let [v       (:verdict rec)
        note    (core/report-note (assoc rec :run-id run-id))
        card-id (:job/id job)
        on-board? (and board (rescue nil (board/card board card-id)))
        report  (when on-board?
                  (board/attach-report! board card-id
                                        {:content note
                                         :tags ["belt" (str "belt-run:" run-id)
                                                (str "belt-verdict:" (name v))]}))
        move    (when on-board? (board/move! board card-id (core/card-status v)))]
    (assoc rec
           :note note
           :board (cond
                    (not board)     :none
                    (not on-board?) :card-absent
                    :else           {:report (or (:ok report) (select-keys report [:error]))
                                     :move   (or (:ok move) (select-keys move [:error]))}))))

;; =============================================================================
;; Run
;; =============================================================================

(defonce ^:private live-runs (atom {}))

(defn run-status
  "In-process status of a run started in this JVM, or nil."
  [run-id]
  (get @live-runs run-id))

(defn- summarize [run]
  (assoc run :counts (frequencies (map :verdict (vals (:records run))))))

(defn- public-record
  "A record as it is persisted: the job, its workspace and verdict evidence."
  [rec]
  (-> rec
      (update :outcome #(select-keys % [:status :result :error-message :ling-id]))
      (update-in [:verification :out] #(some-> % (str/split-lines) (->> (take-last 60) (str/join "\n"))))))

(defn claim-holder
  "The holder a host claim answer names: the claim's :slave-id, else
   :belt/unknown-holder for a claim that names none, nil when unclaimed."
  [claim]
  (cond
    (nil? claim)        nil
    (map? claim)        (or (:slave-id claim) (:claim/slave claim) :belt/unknown-holder)
    (sequential? claim) (some claim-holder claim)
    :else               claim))

(defn host-claims
  "The :claims port over the host's claim store (file -> holder or nil), soft
   resolved from hive-mcp.swarm.datascript/get-claims-for-file. nil when the
   host is absent. A lookup that throws reads as unclaimed."
  []
  (when-let [lookup (rescue nil (requiring-resolve 'hive-mcp.swarm.datascript/get-claims-for-file))]
    (fn [file] (rescue nil (claim-holder (lookup file))))))

(defn host-planner
  "The :planner port over hive-agent's span schedule
   (hive-agent.swarm.claim.schedule/plan, with the carto call graph from
   hive-agent.swarm.claim.graph when it resolves), soft resolved. nil when
   hive-agent is absent. A plan that throws reads as no plan."
  []
  (when-let [plan (rescue nil (requiring-resolve 'hive-agent.swarm.claim.schedule/plan))]
    (let [callers-fn (rescue nil ((requiring-resolve 'hive-agent.swarm.claim.graph/callers-fn) nil))]
      (fn [jobs] (rescue nil (plan jobs {:callers-fn callers-fn}))))))

(defn- absorb-decisions
  "`run` with the review decisions and landing failures `stored` (the ledger's
   copy) recorded after it was saved, so the next save does not erase them."
  [run stored]
  (update run :records
          (fn [records]
            (reduce-kv (fn [acc id rec]
                         (if (contains? acc id)
                           (update acc id merge (select-keys rec [:review :land-failure]))
                           acc))
                       records
                       (or (:records stored) {})))))

(defn run-belt!
  "Run `manifest` through the belt. Returns ok {:run-id :records {job-id rec}
   :counts {verdict n}} or the manifest validation err. Blocks until every wave
   has settled; call it from a future for a background run.

   A job that settles KEEPS its worktree and branch: that is what tier 1
   reviews. A job that never settles because the run threw is different, and
   used to keep them forever, because `discard!` had no call site outside
   prepare!. Every such leak also BLOCKS the job from being run again, since
   prepare! refuses `:belt/branch-exists`. `in-flight` holds the workspaces of
   jobs prepared but not yet settled, and the catch below discards exactly
   those before re-throwing.

   This shrinks the leak, it does not close it: a killed JVM runs no catch. The
   reaper that covers that case is a separate process (hive-git)."
  [manifest {:keys [workspace board wave-fn ledger run-id timeout-ms claims after-wave planner]
             :or   {wave-fn ling-wave-fn} :as ports}]
  (let [planner (if (contains? ports :planner) planner (host-planner))
        checked (core/validate-manifest manifest {:planner planner})]
    (if (result/err? checked)
      checked
      (let [{:keys [jobs waves]} (:ok checked)
            run-id    (or run-id (str "belt-" (subs (str (random-uuid)) 0 8)))
            claims    (if (contains? ports :claims) claims (host-claims))
            ctx       {:board board :run-id run-id}
            in-flight (atom {})
            save!     (fn [run]
                        (let [run (summarize run)]
                          (swap! live-runs assoc run-id run)
                          (when ledger (save-run! ledger (update run :records update-vals public-record)))
                          run))]
        (try
          (loop [wave-idx 0
                 run      (save! {:run-id run-id :status :running :started (str (java.time.Instant/now))
                                  :manifest (assoc manifest :jobs jobs)
                                  :waves (mapv #(mapv :job/id %) waves)
                                  :wave 0 :records {}})]
            (if (= wave-idx (count waves))
              (result/ok (save! (assoc run :status :done :finished (str (java.time.Instant/now)))))
              (let [records   (:records run)
                    wave      (nth waves wave-idx)
                    blocked   (for [j wave :let [bs (blocked-by j records)] :when (seq bs)]
                                {:job j :verdict :belt/blocked :blocked-by bs})
                    unblocked (mapv (fn [j] [j (core/held-files claims j)])
                                    (remove #(seq (blocked-by % records)) wave))
                    deferred  (for [[j h] unblocked :when (seq h)]
                                {:job j :verdict :belt/deferred-held :held-by h})
                    runnable  (for [[j h] unblocked :when (empty? h)] j)
                    prepared  (mapv (fn [j] [j (ws/prepare! workspace j (base-refs j records))]) runnable)
                    prep-fail (for [[j r] prepared :when (result/err? r)]
                                {:job j :verdict :belt/workspace-failed
                                 :workspace-error (select-keys r [:error :repo :branch :path :out :ref])})
                    pairs     (vec (for [[j r] prepared :when (result/ok? r)] [j (:ok r)]))
                    ;; recorded BEFORE the wave runs, so a throw anywhere below
                    ;; still leaves the catch something to clean up
                    _         (swap! in-flight into (map (juxt (comp :job/id first) second) pairs))
                    _         (when board
                                (doseq [[j _] pairs]
                                  (rescue nil (when (board/card board (:job/id j))
                                                (board/move! board (:job/id j) "inprogress")))))
                    repos     (distinct (map (comp :job/repo first) pairs))
                    before    (into {} (for [r repos] [r (ws/repo-state workspace r)]))
                    wave-res  (when (seq pairs)
                                (wave-fn (core/dispatch-params pairs timeout-ms) run-id))
                    changed   (set (for [r repos :when (not= (before r) (ws/repo-state workspace r))] r))
                    outcomes  (:outcomes wave-res)
                    finished  (map-indexed
                               (fn [i [j wsp]]
                                 (let [outcome (or (get outcomes i)
                                                   {:status :failed
                                                    :error-message (str "wave did not run: "
                                                                        (pr-str (select-keys wave-res [:error :details])))})
                                       obs     (observe workspace j wsp outcome)
                                       rec     (cond-> (merge {:job j :workspace wsp :outcome outcome} obs)
                                                 (changed (:job/repo j)) (assoc :repo-changed? true))]
                                   (assoc rec :verdict (core/verdict rec))))
                               pairs)
                    settled   (mapv #(settle! ctx %) (concat blocked deferred prep-fail finished))
                    ;; settled jobs keep their branch for review, so they are no
                    ;; longer this run's to discard
                    _         (swap! in-flight #(apply dissoc % (map (comp :job/id :job) settled)))
                    run'      (save! (-> run
                                         (assoc :wave (inc wave-idx))
                                         (update :records into (map (juxt (comp :job/id :job) identity) settled))))]
                (recur (inc wave-idx)
                       (if after-wave
                         (do (after-wave run-id)
                             (save! (absorb-decisions run' (some-> ledger (load-run run-id)))))
                         run')))))
          (catch Throwable t
            (let [orphans @in-flight
                  swept   (vec (for [[job-id wsp] orphans]
                                 {:job-id job-id
                                  :branch (:branch wsp)
                                  :discarded (rescue {:error :belt/discard-threw}
                                                     (ws/discard! workspace wsp))}))]
              (when (seq swept)
                (swap! live-runs assoc-in [run-id :swept-on-crash] swept)))
            (throw t)))))))

(defn start-belt!
  "run-belt! on a future. Returns {:run-id :future}; poll run-status."
  [manifest ports]
  (let [run-id (or (:run-id ports) (str "belt-" (subs (str (random-uuid)) 0 8)))
        fut    (future (try (run-belt! manifest (assoc ports :run-id run-id))
                            (catch Throwable t
                              (swap! live-runs assoc-in [run-id :status] :crashed)
                              (swap! live-runs assoc-in [run-id :crash] (str t))
                              (result/err :belt/run-crashed {:message (str t)}))))]
    {:run-id run-id :future fut}))
