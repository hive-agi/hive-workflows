(ns hive-workflows.belt.claims-autoland-test
  "Overlap-aware wave planning, deferral of jobs whose files are claimed outside
   the belt, and the opt-in auto-land policy of land-queue!. Claims and impact
   are stub ports; git is real (temp repositories)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-workflows.belt-addon :as addon]
            [hive-workflows.belt.board :as board]
            [hive-workflows.belt.core :as core]
            [hive-workflows.belt.fixture :as fx]
            [hive-workflows.belt.review :as review]
            [hive-workflows.belt.run :as run]
            [hive-workflows.belt.workspace :as ws]))

;; =============================================================================
;; Path normalization
;; =============================================================================

(deftest spellings-of-one-file-normalize-to-one-path
  (is (= #{"/r/src/a.clj"}
         (set (map #(core/normalize-path "/r" %)
                   ["src/a.clj" "./src/a.clj" "/r/src/a.clj" "src//a.clj" "src/./a.clj"
                    "src/b/../a.clj" "/r/./src/a.clj"]))))
  (is (= "/r/src/a.clj" (core/normalize-path "/r/" "src/a.clj")) "a trailing / on the repo is dropped")
  (is (not= (core/normalize-path "/r" "src/a.clj") (core/normalize-path "/q" "src/a.clj"))
      "the same relative path in two repositories is two files"))

;; =============================================================================
;; Property: no wave holds two jobs sharing a file; dependency order holds
;; =============================================================================

(def ^:private repo "/repo")

(def ^:private canonical ["src/a.clj" "src/b.clj" "test/c.clj" "README.md" "deps.edn"])

(defn- spell
  "One of the spellings of canonical file `k` in `repo`."
  [k variant]
  (let [f (nth canonical k)]
    (case (mod variant 4)
      0 f
      1 (str "./" f)
      2 (str repo "/" f)
      3 (str/replace f "/" "//"))))

(def ^:private gen-manifest
  "[jobs owner] where owner maps a job id to the set of canonical file indices
   it declares (the oracle, independent of core/normalize-path). Dependencies
   follow a random rank, so they may point forward in manifest order, and are
   always acyclic."
  (gen/let [n     (gen/choose 1 9)
            rank  (gen/shuffle (range n))
            files (gen/vector (gen/vector (gen/tuple (gen/choose 0 (dec (count canonical)))
                                                     (gen/choose 0 3))
                                          0 3)
                              n)
            deps  (gen/vector (gen/vector (gen/choose 0 (max 0 (dec n))) 0 3) n)]
    (let [ids  (mapv #(str "j" %) (range n))
          jobs (vec (for [i (range n)]
                      {:job/id         (ids i)
                       :job/repo       repo
                       :job/files      (mapv (fn [[k v]] (spell k v)) (files i))
                       :job/depends-on (vec (distinct (for [d (deps i) :when (< (rank d) (rank i))]
                                                        (ids d))))}))]
      [jobs (into {} (for [i (range n)] [(ids i) (set (map first (files i)))]))])))

(defspec no-wave-shares-a-file-and-dependencies-come-first 200
  (prop/for-all [[jobs owner] gen-manifest]
    (let [ws       (core/waves jobs)
          wave-of  (into {} (for [[i w] (map-indexed vector ws) j w] [(:job/id j) i]))
          position (into {} (map-indexed (fn [i j] [(:job/id j) i]) jobs))]
      (and (some? ws)
           (= (sort (map :job/id jobs)) (sort (keys wave-of)))
           (= (count jobs) (count (mapcat identity ws)))
           (every? (fn [w]
                     (let [fs (mapcat #(owner (:job/id %)) w)]
                       (= (count fs) (count (distinct fs)))))
                   ws)
           (every? (fn [j] (every? #(< (wave-of %) (wave-of (:job/id j))) (:job/depends-on j))) jobs)
           (every? (fn [w] (apply < -1 (map #(position (:job/id %)) w))) ws)))))

(deftest the-later-job-of-an-overlapping-pair-moves-to-a-later-wave
  (let [a {:job/id "a" :job/repo repo :job/files ["src/a.clj"] :job/depends-on []}
        b {:job/id "b" :job/repo repo :job/files ["./src/a.clj"] :job/depends-on []}
        c {:job/id "c" :job/repo repo :job/files ["src/b.clj"] :job/depends-on []}
        d {:job/id "d" :job/repo repo :job/files [] :job/depends-on []}]
    (is (= [["a" "c" "d"] ["b"]] (mapv #(mapv :job/id %) (core/waves [a b c d]))))
    (testing "without declared files nothing changes"
      (is (= [["a" "b"]] (mapv #(mapv :job/id %) (core/waves [(assoc a :job/files []) (assoc b :job/files [])])))))))

;; =============================================================================
;; Claims: a job whose file is held outside the belt is deferred
;; =============================================================================

(defn- recording-claims
  "A claims port over `held` {path holder} that records every path it is asked."
  [held asked]
  (fn [path] (swap! asked conj path) (get held path)))

(deftest a-job-whose-file-is-held-is-deferred-not-dispatched
  (let [root  (fx/temp-dir "belt-claims")
        repo  (fx/git-repo! root "lib" {"a.txt" "a\n" "src/core.clj" "(ns core)\n"})
        calls (atom [])
        asked (atom [])
        held  {(str repo "/src/core.clj") "ling-42"}
        ctx   {:workspace (ws/git-workspace {:root (str root "/wt")})
               :board     (board/memory-board {"x" {:id "x" :status "todo"} "y" {:id "y" :status "todo"}})
               :ledger    (run/memory-ledger)
               :wave-fn   (fx/scripted-wave {} calls)
               :claims    (recording-claims held asked)
               :run-id    "belt-claims"}
        jobs  [(fx/job repo "x" :job/files ["./src/core.clj"])
               (fx/job repo "y")
               (fx/job repo "z" :job/depends-on ["x"])]
        res   (run/run-belt! {:jobs jobs} ctx)
        recs  (get-in res [:ok :records])]
    (is (= :belt/deferred-held (get-in recs ["x" :verdict])))
    (is (= [{:file (str repo "/src/core.clj") :holder "ling-42"}] (get-in recs ["x" :held-by])))
    (is (nil? (get-in recs ["x" :workspace])) "no worktree was prepared for it")
    (is (= :belt/ready-for-review (get-in recs ["y" :verdict])))
    (is (= :belt/blocked (get-in recs ["z" :verdict])) "its dependents wait for it")
    (is (not-any? #(str/includes? % "id: x") (mapcat #(get-in % [:step :tasks]) @calls))
        "the deferred job never reached the wave")
    (is (contains? (set @asked) (str repo "/src/core.clj")) "the port is asked the normalized absolute path")
    (is (= "todo" (:status (board/card (:board ctx) "x"))))
    (is (str/includes? (get-in recs ["x" :note]) "ling-42"))))

(deftest nil-claims-holds-nothing
  (is (= [] (core/held-files nil {:job/repo repo :job/files ["src/a.clj"]})))
  (is (= [] (core/held-files (constantly nil) {:job/repo repo :job/files ["src/a.clj"]}))))

(deftest a-claim-answer-names-its-holder
  (is (nil? (run/claim-holder nil)))
  (is (= "ling-1" (run/claim-holder {:file "/a" :slave-id "ling-1"})))
  (is (= :belt/unknown-holder (run/claim-holder {:file "/a"})) "a claim without a holder still holds"))

;; =============================================================================
;; Auto-land policy
;; =============================================================================

(deftest auto-gate-names-the-gate-that-failed
  (let [ready {:verdict :belt/ready-for-review :files 2 :impact {:dependents 3}}]
    (is (nil? (review/auto-gate {:max-files 2 :max-dependents 3} ready)))
    (is (= :verdict (:gate (review/auto-gate {} (assoc ready :verdict :belt/verify-failed)))))
    (is (= {:gate :max-files :files 2 :max-files 1} (review/auto-gate {:max-files 1} ready)))
    (is (= :files-unmeasured (:gate (review/auto-gate {:max-files 1} (assoc ready :files nil)))))
    (is (= {:gate :max-dependents :dependents 3 :max-dependents 2} (review/auto-gate {:max-dependents 2} ready)))
    (is (nil? (review/auto-gate {:max-dependents 2} (assoc ready :impact nil)))
        "no impact port: the dependents gate does not apply")
    (is (= :dependents-unmeasured
           (:gate (review/auto-gate {:max-dependents 2} (assoc ready :impact {:carto/unavailable true})))))))

(defn- impact-stub
  "An :impact port answering `dependents` for every job, recording each call."
  [dependents asked]
  (fn [job _wsp] (swap! asked conj (:job/id job)) {:dependents dependents}))

(defn- ready-run!
  "Run `jobs` in a fresh repository through a scripted wave. Returns ctx."
  [root repo jobs extra-ctx]
  (let [ids (map :job/id jobs)
        ctx (merge {:workspace (ws/git-workspace {:root (str root "/wt") :merge-forms :none})
                    :board     (board/memory-board (into {} (for [id ids] [id {:id id :status "todo"}])))
                    :ledger    (run/memory-ledger)
                    :wave-fn   (fx/scripted-wave {})
                    :claims    nil
                    :run-id    "belt-auto"}
                   extra-ctx)]
    (run/run-belt! {:jobs jobs} ctx)
    ctx))

(defn- rev [repo r] (str/trim (fx/sh! repo "git" "rev-parse" r)))

(deftest a-small-clean-job-auto-lands
  (let [root  (fx/temp-dir "belt-auto")
        repo  (fx/git-repo! root "lib" {"a.txt" "a\n"})
        asked (atom [])
        ctx   (ready-run! root repo [(fx/job repo "x")] {:impact (impact-stub 0 asked)})
        main0 (rev repo "main")
        r     (review/land-queue! ctx "belt-auto" {:target "main" :auto {:max-files 1 :max-dependents 5}})]
    (is (= ["x"] (mapv :job-id (get-in r [:ok :landed]))))
    (is (= [] (get-in r [:ok :held])))
    (is (not= main0 (rev repo "main")))
    (is (.isFile (io/file repo "x.txt")))
    (is (= ["x"] @asked) "the impact port was consulted")
    (is (= :approved (get-in (run/load-run (:ledger ctx) "belt-auto") [:records "x" :review :decision])))))

(deftest a-job-over-max-files-is-held-for-review
  (let [root  (fx/temp-dir "belt-auto")
        repo  (fx/git-repo! root "lib" {"a.txt" "a\n"})
        ctx   (ready-run! root repo [(fx/job repo "x")] {:impact nil})
        main0 (rev repo "main")
        r     (review/land-queue! ctx "belt-auto" {:target "main" :auto {:max-files 0}})
        [h]   (get-in r [:ok :held])]
    (is (= [] (get-in r [:ok :landed])))
    (is (= {:job-id "x" :error :belt/held-for-review :gate :max-files :files 1 :max-files 0}
           (select-keys h [:job-id :error :gate :files :max-files])))
    (is (= main0 (rev repo "main")) "nothing landed")
    (let [rec (get-in (run/load-run (:ledger ctx) "belt-auto") [:records "x"])]
      (is (nil? (:review rec)) "left for a human, undecided")
      (is (= :max-files (get-in rec [:auto-held :gate])))
      (is (nil? (:land-failure rec)) "not a landing failure, so no rerun is made of it"))
    (is (= ["x"] (mapv :job-id (review/queue (:ledger ctx) "belt-auto"))) "still in the review queue")
    (is (= [] (get-in (review/land-queue! ctx "belt-auto" {:target "main" :auto {:max-files 0}}) [:ok :held]))
        "a later auto pass leaves the held job to the human")
    (testing "a human land without the policy still lands it"
      (is (= ["x"] (mapv :job-id (get-in (review/land-queue! ctx "belt-auto" {:target "main"}) [:ok :landed])))))))

(deftest a-job-over-max-dependents-is-held-for-review
  (let [root (fx/temp-dir "belt-auto")
        repo (fx/git-repo! root "lib" {"a.txt" "a\n"})
        ctx  (ready-run! root repo [(fx/job repo "x")] {:impact (impact-stub 99 (atom []))})
        r    (review/land-queue! ctx "belt-auto" {:target "main" :auto {:max-files 5 :max-dependents 10}})]
    (is (= [[:max-dependents 99]] (mapv (juxt :gate :dependents) (get-in r [:ok :held]))))))

(deftest a-job-red-on-the-tip-is-held-for-review
  (let [root  (fx/temp-dir "belt-auto")
        repo  (fx/git-repo! root "lib" {"a.txt" "a\n"})
        ctx   (ready-run! root repo
                          [(fx/job repo "x")
                           (fx/job repo "y" :job/verify "test -f y.txt && test ! -f x.txt")]
                          {:impact nil})
        r     (review/land-queue! ctx "belt-auto" {:target "main" :auto {:max-files 5}})
        tip   (rev repo "main")]
    (is (= ["x"] (mapv :job-id (get-in r [:ok :landed]))))
    (is (= [["y" :belt/held-for-review :verify-on-tip :belt/verify-failed-on-tip]]
           (mapv (juxt :job-id :error :gate :cause) (get-in r [:ok :held]))))
    (is (= tip (rev repo "main")) "the red merge did not move the target")))

(deftest run-with-after-wave-auto-lands-and-keeps-the-decisions
  (let [root (fx/temp-dir "belt-auto")
        repo (fx/git-repo! root "lib" {"a.txt" "a\n"})
        ctx0 {:workspace (ws/git-workspace {:root (str root "/wt") :merge-forms :none})
              :board     (board/memory-board {})
              :ledger    (run/memory-ledger)
              :wave-fn   (fx/scripted-wave {})
              :claims    nil
              :impact    nil
              :run-id    "belt-chain"}
        ctx  (assoc ctx0 :after-wave #(review/land-queue! ctx0 % {:target "main" :auto {:max-files 1}}))
        res  (run/run-belt! {:jobs [(fx/job repo "x") (fx/job repo "z" :job/depends-on ["x"])]} ctx)
        recs (get-in res [:ok :records])]
    (is (= :approved (get-in recs ["x" :review :decision])) "the wave-0 landing survives the next save")
    (is (= :approved (get-in recs ["z" :review :decision])))
    (is (= :approved (get-in (run/load-run (:ledger ctx) "belt-chain") [:records "z" :review :decision])))
    (is (every? #(.isFile (io/file repo (str % ".txt"))) ["x" "z"]))))

(deftest the-auto-param-reads-edn-maps-and-true
  (is (= addon/default-auto-policy (addon/auto-policy true)))
  (is (= addon/default-auto-policy (addon/auto-policy "true")))
  (is (= {:max-files 3 :max-dependents 7} (addon/auto-policy "{:max-files 3 :max-dependents 7}")))
  (is (= {:max-files 3} (addon/auto-policy {"max_files" 3})))
  (is (nil? (addon/auto-policy nil)))
  (is (nil? (addon/auto-policy ""))))
