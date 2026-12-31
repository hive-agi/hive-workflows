(ns hive-workflows.belt-addon
  "IAddon `hive.workflows.belt`: the two-tier belt as `workflow belt <verb>`.

     run     start a manifest in the background        manifest (EDN)  -> {run_id}
     status  a run's waves, verdict counts, records    run_id
     runs    run ids in the ledger, newest first
     queue   undecided ready-for-review jobs of a run  run_id
     approve land one job on the target's tip          run_id job_id [target reverify]
     land    land a run's ready queue, dependency order run_id [target reverify auto]
     reject  discard one job, card back to todo        run_id job_id feedback
     rerun   manifest of a run's undelivered jobs,      run_id [start]
             briefs extended with what went wrong
   Board over the :tools/invoke runtime port; commands via the host extension
   registry. No hive-mcp compile dependency."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-workflows.belt.board :as board]
            [hive-workflows.belt.review :as review]
            [hive-workflows.belt.run :as run]
            [hive-workflows.belt.workspace :as ws]
            [hive-workflows.saa-addon :as saa-addon]
            [hive-addon.protocol]
            [hive-workflows.belt.core :as core]
            [hive-addon.registry.commands :as addon-cmds]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def addon-id "hive.workflows.belt")
(def ^:private owner (keyword addon-id))
(def ^:private tool "workflow")

(defn- resolve-fn [sym] (rescue nil (requiring-resolve sym)))

;; =============================================================================
;; Context: ledger + workspace + board
;; =============================================================================

(defonce ^:private ports (atom nil))

(def ^:dynamic *ctx*
  "Bind a ctx map {:ledger :workspace :board} to run the handlers against
   something other than the process defaults (tests bind in-memory ports)."
  nil)

(defn ctx
  "The belt ctx for the current process: *ctx* when bound, else the file ledger,
   the git workspace and, when the host injected :tools/invoke, the host board."
  []
  (or *ctx*
      (let [invoke (:tools/invoke @ports)]
        {:ledger    (run/file-ledger)
         :workspace (ws/git-workspace)
         :board     (when (ifn? invoke) (board/host-board invoke saa-addon/read-json))})))

;; =============================================================================
;; Responses
;; =============================================================================

(defn- text [v error?]
  (cond-> {:type "text" :text (binding [*print-length* nil] (pr-str v))}
    error? (assoc :isError true)))

(defn- respond [res]
  (cond
    (r/ok? res)  (text (:ok res) false)
    (r/err? res) (text res true)
    :else        (text res false)))

(defn- need [params & ks]
  (let [missing (remove #(let [v (get params %)] (and v (not (and (string? v) (str/blank? v))))) ks)]
    (when (seq missing)
      (text {:error :belt/missing-params :missing (mapv name missing)} true))))

(defn- read-manifest [x]
  (cond
    (map? x)    x
    (string? x) (rescue nil (edn/read-string x))
    :else       nil))

;; =============================================================================
;; Handlers
;; =============================================================================

(declare auto-policy)

(defn- handle-run [params]
  (or (need params :manifest)
      (let [m (read-manifest (:manifest params))]
        (if-not (map? m)
          (text {:error :belt/bad-manifest :hint "manifest must be an EDN map {:jobs [...]}"} true)
          (let [c (ctx)
                v (hive-workflows.belt.core/validate-manifest m)]
            (if (r/err? v)
              (respond v)
              (let [{:keys [run-id]} (run/start-belt! m (cond-> c
                                                          (:run_id params) (assoc :run-id (:run_id params))
                                                          (:timeout_ms params) (assoc :timeout-ms (:timeout_ms params))
                                                          (auto-policy (:auto_land params))
                                                          (assoc :after-wave
                                                                 (let [policy (auto-policy (:auto_land params))]
                                                                   (fn [run-id] (review/land-queue! c run-id {:auto policy}))))))]
                (text {:run-id run-id :jobs (count (:jobs m))
                       :waves (mapv #(mapv :job/id %) (get-in v [:ok :waves]))
                       :hint (str "poll: workflow belt status run_id=" run-id)} false))))))))

(defn- handle-status [params]
  (or (need params :run_id)
      (let [id  (:run_id params)
            run (or (run/run-status id) (run/load-run (:ledger (ctx)) id))]
        (if-not run
          (text {:error :belt/no-such-run :run-id id} true)
          (text {:run-id id :status (:status run) :wave (:wave run) :waves (:waves run)
                 :counts (:counts run) :started (:started run) :finished (:finished run)
                 :crash (:crash run)
                 :records (into (sorted-map)
                                (for [[jid rec] (:records run)]
                                  [jid (cond-> {:verdict (:verdict rec)
                                                :branch (get-in rec [:workspace :branch])
                                                :commits (get-in rec [:inspection :commits])
                                                :exit (get-in rec [:verification :exit])}
                                         (:blocked-by rec) (assoc :blocked-by (:blocked-by rec))
                                         (:workspace-error rec) (assoc :workspace-error (:workspace-error rec))
                                         (:review rec) (assoc :review (select-keys (:review rec) [:decision :merge-sha])))]))}
                false)))))

(defn- handle-runs [_params]
  (text {:runs (vec (take 50 (run/list-runs (:ledger (ctx)))))} false))

(defn- handle-queue [params]
  (or (need params :run_id)
      (text {:queue (review/queue (:ledger (ctx)) (:run_id params))} false)))

(def ^:dynamic *detached-wait-ms*
  "How long approve/reobserve answer synchronously before replying :pending."
  20000)

(defn- detached
  "Run `thunk` on its own thread, detached from the request thread (a client
   timeout interrupts the request thread, never the work). Answers its result
   within *detached-wait-ms*, else {:pending true :hint hint}."
  [thunk hint]
  (let [f (future (thunk))
        v (deref f *detached-wait-ms* ::pending)]
    (if (= ::pending v)
      (text {:pending true :hint hint} false)
      (respond v))))

(def default-auto-policy
  "The auto-land policy `auto=true` stands for."
  {:max-files 10 :max-dependents 20})

(defn auto-policy
  "The auto-land policy a request param names, or nil when it names none.
   Accepts true / \"true\" (default-auto-policy), a map or an EDN map string
   with :max-files / :max-dependents (snake_case and string keys too)."
  [x]
  (let [v (cond
            (or (true? x) (= "true" x)) default-auto-policy
            (map? x)                     x
            (and (string? x) (not (str/blank? x))) (rescue nil (edn/read-string x))
            :else nil)
        pick (fn [m k] (some #(get m %) [k (name k) (keyword (str/replace (name k) "-" "_"))
                                         (str/replace (name k) "-" "_")]))]
    (cond
      (true? v) default-auto-policy
      (map? v)  (let [mf (pick v :max-files) md (pick v :max-dependents)]
                  (cond-> {}
                    (some? mf) (assoc :max-files (long mf))
                    (some? md) (assoc :max-dependents (long md))))
      :else     nil)))

(defn- land-opts [params]
  (cond-> {:reverify? (if (some? (:reverify params)) (boolean (:reverify params)) true)}
    (not (str/blank? (str (:target params)))) (assoc :target (str (:target params)))
    (auto-policy (:auto params))               (assoc :auto (auto-policy (:auto params)))))

(defn- handle-approve [params]
  (or (need params :run_id :job_id)
      (let [c (ctx)]
        (detached #(review/approve! c (:run_id params) (:job_id params) (land-opts params))
                  (str "still verifying and merging; poll: belt status run_id=" (:run_id params))))))

(defn- handle-land [params]
  (or (need params :run_id)
      (let [c (ctx)]
        (detached #(review/land-queue! c (:run_id params) (land-opts params))
                  (str "still landing the queue; poll: belt status run_id=" (:run_id params))))))

(defn- handle-reject [params]
  (or (need params :run_id :job_id :feedback)
      (respond (review/reject! (ctx) (:run_id params) (:job_id params) (:feedback params)))))

(defn- handle-reobserve [params]
  (or (need params :run_id :job_id)
      (let [c (ctx)]
        (detached #(review/reobserve! c (:run_id params) (:job_id params))
                  (str "still re-verifying; poll: belt status run_id=" (:run_id params))))))

(defn- handle-rerun [params]
  (or (need params :run_id)
      (let [m (review/rerun-manifest (:ledger (ctx)) (:run_id params))]
        (if (and (:start params) (seq (:jobs m)))
          (handle-run {:manifest m})
          (text {:manifest m :jobs (count (:jobs m))} false)))))

(def belt-params
  {"manifest"   {:type "string"
                 :description (str "[belt run] EDN {:jobs [{:job/id :job/title :job/brief :job/repo :job/verify "
                                   ":job/provider :job/model? :job/base? :job/depends-on? :job/files?}]}. "
                                   ":job/id should be the kanban card id so the card moves.")}
   "run_id"     {:type "string" :description "[belt status|queue|approve|land|reject|rerun] Belt run id."}
   "job_id"     {:type "string" :description "[belt approve|reject] Job (card) id inside the run."}
   "feedback"   {:type "string" :description "[belt reject] Why the change is rejected; carried into a rerun brief."}
   "reverify"   {:type "boolean" :description "[belt approve|land] Run the verification on the merged tip before the target advances (default true)."}
   "target"     {:type "string" :description (str "[belt approve|land] Branch to land on (default: the branch the repository's "
                                                  "main checkout has checked out). The merge happens in a temporary worktree; "
                                                  "the target ref only advances when the merged tree verifies.")}
   "start"      {:type "boolean" :description "[belt rerun] Start the rerun manifest immediately."}
   "timeout_ms" {:type "integer" :description "[belt run] Per-wave collect timeout (default 600000)."}
   "auto"       {:type "string"
                 :description (str "[belt land] Opt-in auto-land policy, EDN: {:max-files n :max-dependents n} "
                                   "(\"true\" = {:max-files 10 :max-dependents 20}). A job lands only when it is "
                                   "ready-for-review, its commits touch <= max-files files, its carto dependents "
                                   "(hive-git branch-impact, when present) are <= max-dependents, and the merge "
                                   "verifies green on the tip; otherwise it stays for a human as "
                                   ":belt/held-for-review with the failing :gate.")}
   "auto_land"  {:type "string"
                 :description "[belt run] Same policy as `auto`; runs an auto-land pass after every wave settles."}})

(def contribution
  {"belt"
   {:handler {:run     handle-run
              :status  handle-status
              :runs    handle-runs
              :queue   handle-queue
              :approve handle-approve
              :land    handle-land
              :reject  handle-reject
              :reobserve handle-reobserve
              :rerun   handle-rerun}
    :params  belt-params
    :description (str "Two-tier belt: cheap agentic lings (e.g. venice/deepseek) work kanban cards "
                      "in parallel, one git worktree per card; tier 1 re-verifies and reviews. "
                      "Jobs declaring the same :job/files never share a wave; a job whose files are "
                      "claimed by a live agent outside the belt is deferred (:belt/deferred-held). "
                      "approve lands one job, land lands a run's whole ready queue in dependency order, "
                      "each on the target's tip (form-level conflict resolution, verify before the ref moves). "
                      "land auto={:max-files n :max-dependents n} lands only small, low-impact jobs that "
                      "verify green on the tip and leaves the rest :belt/held-for-review naming the gate; "
                      "run auto_land=<same> runs that pass after every wave. "
                      "run, status, runs, queue, approve, land, reject, rerun.")}})

;; =============================================================================
;; Lifecycle
;; =============================================================================

(defonce ^:private installed? (atom false))

(def contribution-targets
  "Host tools the `belt` command group is contributed to: workflow (canonical)
   and analysis (a composite tool the host rebuilds on contribution, so it
   routes on a running host)."
  ["workflow" "analysis"])

(defn install!
  "Contribute the `belt` command group to every tool in contribution-targets.
   Idempotent.

   No {:host-absent true} answer remains: the command store is
   hive-addon.registry.commands, a leaf library this addon already depends on,
   so contributing cannot fail for want of a host. register-schema! IS
   host-only and stays soft-resolved."
  []
  (let [reg-schema! (resolve-fn 'hive-mcp.extensions.registry/register-schema!)]
    (doseq [t contribution-targets]
      (addon-cmds/contribute! t owner contribution)
      (when reg-schema! (rescue nil (reg-schema! t belt-params))))
    (reset! installed? true)
    {:registered ["belt"] :tools contribution-targets}))

(defn stop! []
  (rescue nil (doseq [t contribution-targets] (addon-cmds/retract! t owner)))
  (reset! installed? false)
  :stopped)

(defn make-addon []
  (reify hive-addon.protocol/IAddon
    (addon-id [_] addon-id)
    (addon-type [_] :native)
    (capabilities [_] #{:workflow-belt})
    (initialize! [_ config]
      (reset! ports (:runtime/ports config))
      {:success? true :errors [] :metadata (install!)})
    (shutdown! [_] (stop!) (reset! ports nil) nil)
    (tools [_] [])
    (schema-extensions [_] [])
    (excluded-tools [_] #{})
    (hooks [_] {})
    (health [_]
      {:status  (if @installed? :ok :down)
       :details {:board? (ifn? (:tools/invoke @ports))
                 :ledger run/default-ledger-dir
                 :worktrees ws/default-root}})))

(defn addon-ctor [_config] (make-addon))
