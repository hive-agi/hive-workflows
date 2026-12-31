(ns hive-workflows.belt.integrate-test
  "integrate! and land-queue! over real git repositories. The only stand-in is
   the form-level merge PORT when hive-carto is not on the classpath: a stub
   that honours the hive-carto.merge/merge-forms contract (qn->source maps in,
   {:merged :conflicts :resolutions :clean?} out)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-workflows.belt.board :as board]
            [hive-workflows.belt.fixture :as fx]
            [hive-workflows.belt.resolve :as resolve]
            [hive-workflows.belt.review :as review]
            [hive-workflows.belt.run :as run]
            [hive-workflows.belt.workspace :as ws]))

;; =============================================================================
;; The merge port
;; =============================================================================

(defn- stub-merge-forms
  "hive-carto.merge/merge-forms by contract, equality by read value."
  [base ours theirs]
  (let [rd    (fn [s] (when s (binding [*read-eval* false] (try (read-string s) (catch Exception _ s)))))
        same? (fn [a b] (= (rd a) (rd b)))
        cells (into {} (for [qn (set (concat (keys base) (keys ours) (keys theirs)))
                             :let [b (get base qn) o (get ours qn) t (get theirs qn)]]
                         [qn (cond
                               (and (same? b o) (same? b t)) [:unchanged b]
                               (same? b o)                   [:theirs t]
                               (same? b t)                   [:ours o]
                               (same? o t)                   [:both-same o]
                               :else                         [:conflict {:base b :ours o :theirs t}])]))
        conflicts (into {} (for [[qn [r v]] cells :when (= :conflict r)] [qn v]))]
    {:merged      (into {} (for [[qn [r v]] cells :when (and (not= :conflict r) v)] [qn v]))
     :conflicts   conflicts
     :resolutions (update-vals cells first)
     :stats       {}
     :clean?      (empty? conflicts)}))

(def ^:private merge-port
  "hive-carto's merge-forms when it is on the classpath, else the stub."
  (or (resolve/merge-port nil) stub-merge-forms))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private core-src
  (str "(ns app.core\n  \"App.\")\n\n"
       ";; alpha doubles\n(defn alpha [] 1)\n"
       "(defn beta [] 2)\n"))

(defn- commit! [dir msg]
  (fx/sh! dir "git" "add" "-A")
  (fx/sh! dir "git" "-c" "user.email=w@belt" "-c" "user.name=worker" "commit" "-qm" msg))

(defn- setup
  ([] (setup {}))
  ([ws-opts]
   (let [root (fx/temp-dir "belt-int")
         repo (fx/git-repo! root "lib" {"src/app/core.clj" core-src "a.txt" "a\n"})]
     {:root root :repo repo
      :w (ws/git-workspace (merge {:root (str root "/wt") :merge-forms merge-port} ws-opts))})))

(defn- worked
  "Prepare job `id` on main and commit `edit` (fn of the worktree path) there."
  [w repo id verify edit]
  (let [job (fx/job repo id :job/verify verify)
        wsp (:ok (ws/prepare! w job {}))]
    (edit (:path wsp))
    (commit! (:path wsp) (str "work " id))
    [job wsp]))

(defn- edit-core [f]
  (fn [dir] (spit (io/file dir "src/app/core.clj") (f (slurp (io/file dir "src/app/core.clj"))))))

(defn- rev [repo r] (str/trim (fx/sh! repo "git" "rev-parse" r)))
(defn- status [repo] (fx/sh! repo "git" "status" "--porcelain"))
(defn- show [repo r path] (fx/sh! repo "git" "show" (str r ":" path)))

;; =============================================================================
;; (a) different defns in one file: git conflicts, the form merge lands it
;; =============================================================================

(deftest different-defns-in-one-file-land-through-the-form-merge
  (let [{:keys [repo w]} (setup)
        [ja wa] (worked w repo "left" "grep -q '(defn alpha \\[\\] 10)' src/app/core.clj"
                        (edit-core #(str/replace % "(defn alpha [] 1)" "(defn alpha [] 10)")))
        [jb wb] (worked w repo "right" "grep -q '(defn beta \\[\\] 20)' src/app/core.clj"
                        (edit-core #(str/replace % "(defn beta [] 2)" "(defn beta [] 20)")))]
    (is (= :belt/landed (get-in (ws/integrate! w ja wa {:target "main"}) [:ok :verdict])))
    (testing "precondition: git alone refuses the second branch (adjacent lines)"
      (let [probe (str (fx/temp-dir "probe") "/p")]
        (fx/sh! repo "git" "worktree" "add" "-q" "--detach" probe "main")
        (is (not (zero? (:exit (ws/run {:dir probe} ["git" "merge" "--no-edit" "--no-gpg-sign" (:branch wb)])))))
        (ws/run {:dir probe} ["git" "merge" "--abort"])
        (fx/sh! repo "git" "worktree" "remove" "--force" probe)))
    (let [before (rev repo "main")
          r      (ws/integrate! w jb wb {:target "main"})
          text   (show repo "main" "src/app/core.clj")]
      (is (result/ok? r) (pr-str r))
      (is (= ["src/app/core.clj"] (get-in r [:ok :resolved])))
      (is (= before (get-in r [:ok :previous])))
      (is (= (rev repo "main") (get-in r [:ok :merge-sha])))
      (is (str/includes? text "(defn alpha [] 10)"))
      (is (str/includes? text "(defn beta [] 20)"))
      (is (str/includes? text ";; alpha doubles") "comments above a form travel with it")
      (is (str/starts-with? text "(ns app.core") "form order is kept")
      (is (fx/signed? repo "main") "the resolved merge commit is signed like any belt merge")
      ;; a real merge commit: the line is "<sha> <parent1> <parent2>"
      (is (= 3 (count (str/split (str/trim (fx/sh! repo "git" "rev-list" "--parents" "-n" "1" "main")) #" ")))
          "a real merge commit: two parents"))))

;; =============================================================================
;; (b) the same defn on both sides: refused, qn named, nothing moves
;; =============================================================================

(deftest the-same-defn-on-both-sides-is-refused-and-named
  (let [{:keys [repo w]} (setup)
        [ja wa] (worked w repo "one" "true" (edit-core #(str/replace % "(defn alpha [] 1)" "(defn alpha [] :one)")))
        [jb wb] (worked w repo "two" "true" (edit-core #(str/replace % "(defn alpha [] 1)" "(defn alpha [] :two)")))
        _       (is (result/ok? (ws/integrate! w ja wa {:target "main"})))
        tip     (rev repo "main")
        worktrees (fx/sh! repo "git" "worktree" "list")
        r       (ws/integrate! w jb wb {:target "main"})]
    (is (= :belt/merge-conflict (:error r)))
    (is (= ["app.core/alpha"] (:conflicts r)))
    (is (= ["src/app/core.clj"] (:files r)))
    (is (= tip (rev repo "main")) "the target ref did not move")
    (is (= "" (status repo)) "the main checkout is clean")
    (is (= worktrees (fx/sh! repo "git" "worktree" "list")) "the integration worktree is gone")))

(deftest without-a-resolver-a-conflict-is-refused-as-before
  (let [{:keys [repo w]} (setup {:merge-forms :none})
        [ja wa] (worked w repo "left" "true" (edit-core #(str/replace % "(defn alpha [] 1)" "(defn alpha [] 10)")))
        [jb wb] (worked w repo "right" "true" (edit-core #(str/replace % "(defn beta [] 2)" "(defn beta [] 20)")))
        _   (ws/integrate! w ja wa {:target "main"})
        tip (rev repo "main")
        r   (ws/integrate! w jb wb {:target "main"})]
    (is (= :belt/merge-conflict (:error r)))
    (is (= [:resolver-unavailable] (mapv :reason (:unresolved r))))
    (is (= tip (rev repo "main")))))

(deftest a-conflict-outside-clojure-is-not-resolved
  (let [{:keys [repo w]} (setup)
        [ja wa] (worked w repo "one" "true" #(spit (io/file % "a.txt") "one\n"))
        [jb wb] (worked w repo "two" "true" #(spit (io/file % "a.txt") "two\n"))
        _ (ws/integrate! w ja wa {:target "main"})
        r (ws/integrate! w jb wb {:target "main"})]
    (is (= :belt/merge-conflict (:error r)))
    (is (= [{:path "a.txt" :reason :not-clojure :conflicts []}] (:unresolved r)))))

;; =============================================================================
;; (c) each passes alone, the combination does not: the second is held
;; =============================================================================

(def ^:private at-most-one-flag "test $(ls *.flag 2>/dev/null | wc -l) -le 1")

(deftest branches-that-pass-alone-but-not-together-hold-the-second
  (let [{:keys [repo w]} (setup)
        [ja wa] (worked w repo "one" at-most-one-flag #(spit (io/file % "one.flag") "1\n"))
        [jb wb] (worked w repo "two" at-most-one-flag #(spit (io/file % "two.flag") "2\n"))]
    (is (zero? (:exit (ws/verify! w ja wa))) "precondition: each verifies alone")
    (is (zero? (:exit (ws/verify! w jb wb))))
    (is (= :belt/landed (get-in (ws/integrate! w ja wa {:target "main"}) [:ok :verdict])))
    (let [tip (rev repo "main")
          r   (ws/integrate! w jb wb {:target "main"})]
      (is (= :belt/verify-failed-on-tip (:error r)))
      (is (= tip (:tip r)))
      (is (= tip (rev repo "main")) "the target did not move")
      (is (= "" (status repo))))))

;; =============================================================================
;; (d) the main checkout is never touched
;; =============================================================================

(deftest integrate-never-touches-the-main-checkout
  (let [{:keys [repo w]} (setup)
        [ja wa] (worked w repo "feat" "test -f feat.txt" #(spit (io/file % "feat.txt") "x\n"))
        _       (fx/sh! repo "git" "checkout" "-q" "-b" "dev")
        _       (spit (io/file repo "a.txt") "local edit\n")
        _       (spit (io/file repo "scratch.txt") "untracked\n")
        head    (rev repo "HEAD")
        st      (status repo)
        main0   (rev repo "main")
        r       (ws/integrate! w ja wa {:target "main"})]
    (is (= :belt/landed (get-in r [:ok :verdict])))
    (is (not= main0 (rev repo "main")) "the target advanced")
    (is (= main0 (rev repo "main^1")) "by exactly one merge on its old tip")
    (is (= "dev" (str/trim (fx/sh! repo "git" "symbolic-ref" "--short" "HEAD"))))
    (is (= head (rev repo "HEAD")))
    (is (= st (status repo)) "local edits and untracked files are exactly as they were")
    (is (= "local edit\n" (slurp (io/file repo "a.txt"))))
    (is (not (.exists (io/file repo "feat.txt"))) "nothing was checked out into the main worktree")))

(deftest a-target-that-moves-during-the-merge-is-not-overwritten
  (testing "update-ref is a compare-and-swap on the tip the merge was built on"
    (let [{:keys [repo w]} (setup)
          main0 (rev repo "main")
          moved (str/trim (fx/sh! repo "git" "commit-tree" "-m" "moved" "-p" main0 (str main0 "^{tree}")))
          ;; the target moves while the merged tree is being verified
          [ja wa] (worked w repo "feat" (str "git update-ref refs/heads/main " moved)
                          #(spit (io/file % "feat.txt") "x\n"))
          _ (fx/sh! repo "git" "checkout" "-q" "-b" "dev")
          r (ws/integrate! w ja wa {:target "main"})]
      (is (= :belt/land-failed (:error r)))
      (is (= moved (rev repo "main")) "the concurrent update survives")
      (is (= "dev" (str/trim (fx/sh! repo "git" "symbolic-ref" "--short" "HEAD")))))))

;; =============================================================================
;; land-queue!
;; =============================================================================

(deftest land-queue-lands-in-dependency-order-and-holds-what-does-not-compose
  (let [root  (fx/temp-dir "belt-land")
        repo  (fx/git-repo! root "lib" {"a.txt" "a\n"})
        ids   ["x" "y" "w" "z"]
        ctx   {:workspace (ws/git-workspace {:root (str root "/wt") :merge-forms merge-port})
               :board     (board/memory-board (into {} (for [id ids] [id {:id id :status "todo"}])))
               :ledger    (run/memory-ledger)
               :wave-fn   (fx/scripted-wave {})
               :run-id    "belt-land"}
        jobs  [(fx/job repo "x")
               (fx/job repo "y" :job/verify "test -f y.txt && test ! -f x.txt")
               (fx/job repo "w")
               (fx/job repo "z" :job/depends-on ["y"])]
        res   (run/run-belt! {:jobs jobs} ctx)]
    (is (= #{:belt/ready-for-review} (set (map :verdict (vals (get-in res [:ok :records]))))))
    (let [r (review/land-queue! ctx "belt-land" {:target "main"})
          {:keys [landed held]} (:ok r)]
      (is (= ["w" "x"] (mapv :job-id landed)) "dependency order, job id order within a layer")
      (is (= [["y" :belt/verify-failed-on-tip] ["z" :belt/dependency-not-landed]]
             (mapv (juxt :job-id :error) held)))
      (is (every? #(.isFile (io/file repo (str % ".txt"))) ["x" "w"])
          "main is checked out in the repository, so it was fast-forwarded")
      (is (= "" (status repo)))
      (let [recs (:records (run/load-run (:ledger ctx) "belt-land"))]
        (is (= :approved (get-in recs ["x" :review :decision])))
        (is (= "main" (get-in recs ["x" :review :target])))
        (is (nil? (get-in recs ["y" :review])) "held, not decided")
        (is (= :belt/verify-failed-on-tip (get-in recs ["y" :land-failure :error]))))
      (is (= ["y" "z"] (mapv :job-id (review/queue (:ledger ctx) "belt-land")))
          "what did not land is still waiting for review")
      (is (some #(= "y" (:job/id %)) (:jobs (review/rerun-manifest (:ledger ctx) "belt-land")))))))

;; =============================================================================
;; resolve, pure
;; =============================================================================

(deftest segment-keys-forms-by-qualified-name
  (let [s (resolve/segment (str "(ns a.b (:require [x]))\n\n(defn ^:private f [] 1)\n(def g 2)\n"
                                "(defmethod m :k [_] 1)\n(defmethod m :j [_] 2)\n"
                                "(comment 1)\n(comment 2)\n(s/def ::spec int?)\n#?(:clj 1)\n;; tail\n"))]
    (is (= ["ns" "a.b/f" "a.b/g" "a.b/m :k" "a.b/m :j" "comment 1" "comment 2" "s/def ::spec" "#top #?(:clj 1)"]
           (:order s)))
    (is (= "\n;; tail\n" (:trailer s)) "what follows the last form")
    (is (= (str "(ns a.b (:require [x]))\n\n(defn ^:private f [] 1)\n(def g 2)\n"
                "(defmethod m :k [_] 1)\n(defmethod m :j [_] 2)\n"
                "(comment 1)\n(comment 2)\n(s/def ::spec int?)\n#?(:clj 1)\n;; tail\n")
           (str (apply str (map (:forms s) (:order s))) (:trailer s)))
        "segmenting loses nothing")))

(deftest the-scanner-survives-strings-chars-and-reader-macros
  (let [src "(ns q)\n(def s \"a ) ( \\\" ;\")\n(def c [\\) \\( \\;])\n(def r #\"\\)\")\n#_(def gone 1)\n(def m ^{:a 1} {:b #{1}})\n"]
    (is (= ["ns" "q/s" "q/c" "q/r" "#top #_(def gone 1)" "q/m"] (:order (resolve/segment src))))))

(deftest a-form-only-theirs-added-lands-after-its-predecessor
  (let [base "(ns a)\n\n(defn f [] 1)\n\n(defn h [] 3)\n"
        ours "(ns a)\n\n(defn f [] 1)\n\n(defn h [] 30)\n"
        theirs "(ns a)\n\n(defn f [] 1)\n\n(defn g [] 2)\n\n(defn h [] 3)\n"
        r (resolve/merge-file stub-merge-forms base ours theirs)]
    (is (:clean? r))
    (is (= "(ns a)\n\n(defn f [] 1)\n\n(defn g [] 2)\n\n(defn h [] 30)\n" (:text r)))))

(deftest a-comment-only-edit-survives-the-merge
  (let [base "(ns a)\n\n(defn f [] 1)\n"
        ours "(ns a)\n\n;; explains f\n(defn f [] 1)\n"
        r    (resolve/merge-file stub-merge-forms base ours base)]
    (is (= ours (:text r)))))

(deftest resolve-files-is-all-or-nothing
  (let [ok  {:base "(ns a)\n(defn f [] 1)\n" :ours "(ns a)\n(defn f [] 2)\n" :theirs "(ns a)\n(defn f [] 1)\n"}
        bad {:base "x" :ours "y" :theirs "z"}]
    (is (:clean? (resolve/resolve-files stub-merge-forms {"src/a.clj" ok})))
    (let [r (resolve/resolve-files stub-merge-forms {"src/a.clj" ok "README.md" bad})]
      (is (false? (:clean? r)))
      (is (nil? (:files r)))
      (is (= [{:path "README.md" :reason :not-clojure :conflicts []}] (:unresolved r))))
    (is (= [:resolver-unavailable] (mapv :reason (:unresolved (resolve/resolve-files nil {"src/a.clj" ok})))))
    (is (= [:deleted-on-one-side]
           (mapv :reason (:unresolved (resolve/resolve-files stub-merge-forms {"src/a.clj" (assoc ok :theirs nil)})))))
    (is (= [:unparseable]
           (mapv :reason (:unresolved (resolve/resolve-files stub-merge-forms {"src/a.clj" (assoc ok :ours "(ns a")})))))))

(deftest clojure-paths-are-the-clj-family-only
  (is (every? resolve/clojure-path? ["a.clj" "x/y.cljc" "z.cljs"]))
  (is (not-any? resolve/clojure-path? ["deps.edn" "a.txt" "clj" "a.clj.orig"])))
