(ns hive-workflows.belt.core-test
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as result]
            [hive-workflows.belt.core :as core]))

(defn job
  ([id] (job id []))
  ([id deps]
   {:job/id id :job/title (str "Title " id) :job/brief (str "Do " id)
    :job/repo "/repo/x" :job/verify "bb test" :job/provider "venice"
    :job/model "deepseek-v4-flash" :job/depends-on deps}))

;; =============================================================================
;; Manifest validation
;; =============================================================================

(deftest validate-refuses-each-malformed-manifest
  (is (= :belt/empty-manifest (:error (core/validate-manifest {:jobs []}))))
  (let [r (core/validate-manifest {:jobs [(dissoc (job "a") :job/verify)]})]
    (is (= :belt/missing-fields (:error r)))
    (is (= [:job/verify] (:missing r))))
  (is (= [:job/brief] (:missing (core/validate-manifest {:jobs [(assoc (job "a") :job/brief "  ")]}))))
  (let [r (core/validate-manifest {:jobs [(job "a") (job "a")]})]
    (is (= :belt/duplicate-job (:error r)))
    (is (= ["a"] (:job-ids r))))
  (let [r (core/validate-manifest {:jobs [(job "a" ["ghost"])]})]
    (is (= :belt/unknown-dependency (:error r)))
    (is (= ["ghost"] (:unknown r))))
  (let [r (core/validate-manifest {:jobs [(job "a" ["b"]) (job "b" ["a"]) (job "c")]})]
    (is (= :belt/dependency-cycle (:error r)))
    (is (= #{"a" "b"} (set (:job-ids r))) "the free job is not blamed")))

(deftest validate-normalizes-defaults
  (let [{:keys [jobs waves]} (:ok (core/validate-manifest {:jobs [(dissoc (job "a") :job/depends-on)]}))]
    (is (= "HEAD" (:job/base (first jobs))))
    (is (= [] (:job/depends-on (first jobs))))
    (is (= [] (:job/files (first jobs))))
    (is (= [["a"]] (mapv #(mapv :job/id %) waves)))))

;; =============================================================================
;; Layering properties
;; =============================================================================

(def gen-dag
  "A random acyclic manifest of 1..12 jobs, listed in a shuffled order."
  (gen/let [n     (gen/choose 1 12)
            edges (gen/vector (gen/vector gen/boolean n) n)
            order (gen/shuffle (range n))]
    (let [jobs (vec (for [i (range n)]
                      (job (str "j" i)
                           (vec (for [k (range i) :when (get-in edges [i k])] (str "j" k))))))]
      (mapv jobs order))))

(defspec waves-partition-every-job-exactly-once 200
  (prop/for-all [jobs gen-dag]
    (let [ws (core/waves (mapv core/normalize-job jobs))]
      (= (sort (map :job/id jobs))
         (sort (map :job/id (apply concat ws)))))))

(defspec every-dependency-lands-in-an-earlier-wave 200
  (prop/for-all [jobs gen-dag]
    (let [ws    (core/waves (mapv core/normalize-job jobs))
          index (into {} (for [[i w] (map-indexed vector ws) j w] [(:job/id j) i]))]
      (every? (fn [j] (every? #(< (index %) (index (:job/id j))) (:job/depends-on j)))
              (apply concat ws)))))

(defspec waves-are-as-early-as-possible 200
  (prop/for-all [jobs gen-dag]
    (let [ws    (core/waves (mapv core/normalize-job jobs))
          index (into {} (for [[i w] (map-indexed vector ws) j w] [(:job/id j) i]))]
      (every? (fn [j] (= (index (:job/id j))
                         (if (empty? (:job/depends-on j))
                           0
                           (inc (apply max (map index (:job/depends-on j)))))))
              (apply concat ws)))))

(defspec each-wave-keeps-manifest-order 200
  (prop/for-all [jobs gen-dag]
    (let [pos (into {} (map-indexed (fn [i j] [(:job/id j) i]) jobs))]
      (every? #(apply < -1 (map (comp pos :job/id) %))
              (core/waves (mapv core/normalize-job jobs))))))

(def gen-cyclic
  "A DAG with one extra back edge that closes a cycle through at least two jobs."
  (gen/let [jobs gen-dag
            n    (gen/return (count jobs))]
    (gen/let [a (gen/choose 0 (max 0 (dec n)))]
      (let [by-id (into {} (map (juxt :job/id identity) jobs))
            ids   (sort-by #(parse-long (subs % 1)) (keys by-id))]
        (if (< (count ids) 2)
          (gen/return [(job "x" ["y"]) (job "y" ["x"])])
          (let [lo (first ids) hi (last ids)
                ;; hi -> ... reachable? force a 2-cycle between lo and hi
                jobs' (mapv (fn [j]
                              (cond
                                (= lo (:job/id j)) (update j :job/depends-on conj hi)
                                (= hi (:job/id j)) (update j :job/depends-on (comp vec distinct conj) lo)
                                :else j))
                            jobs)]
            (gen/return jobs')))))))

(defspec a-cycle-is-always-refused-and-names-its-members 200
  (prop/for-all [jobs gen-cyclic]
    (let [r (core/validate-manifest {:jobs jobs})]
      (and (= :belt/dependency-cycle (:error r))
           (seq (:job-ids r))
           (nil? (core/waves (mapv core/normalize-job jobs)))))))

;; =============================================================================
;; Naming
;; =============================================================================

(deftest names-are-filesystem-and-ref-safe
  (let [j (assoc (job "20260913211739-3f46e57b") :job/repo "/home/me/PP/hive/Hive Workflows/")]
    (is (= "belt/20260913211739-3f46e57b" (core/branch-name j)))
    (is (= "/root/wt/hive-workflows/20260913211739-3f46e57b" (core/worktree-path "/root/wt/" j)))))

(defspec branch-names-are-valid-git-ref-fragments 300
  (prop/for-all [id (gen/not-empty gen/string-ascii)]
    (let [b (core/branch-name {:job/id id})]
      (and (re-matches #"belt/[a-z0-9][a-z0-9-]*" b)
           (not (str/ends-with? b "-"))
           (<= (count b) (+ 5 48))))))

(deftest ids-that-share-a-branch-are-refused
  (let [r (core/validate-manifest {:jobs [(job "Fix A") (job "fix-a")]})]
    (is (= :belt/branch-collision (:error r)))
    (is (= "belt/fix-a" (:branch r)))
    (is (= ["Fix A" "fix-a"] (:job-ids r))))
  (testing "the same slug in two different repositories is not a collision"
    (is (result/ok? (core/validate-manifest {:jobs [(job "Fix A") (assoc (job "fix-a") :job/repo "/repo/y")]})))))

(deftest a-symbol-only-id-still-gets-a-branch
  (is (re-matches #"belt/x[0-9a-f]+" (core/branch-name {:job/id "!!!"}))))

;; =============================================================================
;; Dispatch params
;; =============================================================================

(defspec dispatch-params-zip-tasks-providers-and-cwds 100
  (prop/for-all [n (gen/choose 1 8)]
    (let [pairs (vec (for [i (range n)]
                       [(job (str "j" i)) {:path (str "/wt/j" i) :branch (str "belt/j" i)}]))
          p     (core/dispatch-params pairs 1234)]
      (and (= "zip" (:strategy p))
           (= n (count (:tasks p)) (count (:providers p)))
           (= 1234 (:timeout-ms p))
           (every? true? (map (fn [task {:keys [cwd provider model]} i]
                                (and (= cwd (str "/wt/j" i))
                                     (= "venice" provider)
                                     (= "deepseek-v4-flash" model)
                                     (str/includes? task (str "id: j" i))
                                     (str/includes? task (str "cd /wt/j" i " && "))))
                              (:tasks p) (:providers p) (range)))))))

(deftest a-job-without-model-leaves-model-to-the-provider-default
  (let [p (core/dispatch-params [[(dissoc (job "a") :job/model) {:path "/w" :branch "b"}]] nil)]
    (is (= {:provider "venice" :cwd "/w"} (first (:providers p))))
    (is (not (contains? p :timeout-ms)))))

;; =============================================================================
;; Verdict
;; =============================================================================

(deftest verdict-table
  (let [good {:outcome {:status :completed} :inspection {:commits 1 :dirty? false} :verification {:exit 0}}]
    (is (= :belt/ready-for-review (core/verdict good)))
    (is (= :belt/worker-failed (core/verdict (assoc-in good [:outcome :status] :failed))))
    (is (= :belt/worker-failed (core/verdict (assoc-in good [:outcome :status] :pending))))
    (is (= :belt/no-commit (core/verdict (assoc-in good [:inspection :commits] 0))))
    (is (= :belt/dirty-worktree (core/verdict (assoc-in good [:inspection :dirty?] true))))
    (is (= :belt/verify-failed (core/verdict (assoc-in good [:verification :exit] 1))))
    (is (= :belt/verify-failed (core/verdict (assoc-in good [:verification :exit] nil))) "skipped verification never passes")))

(def gen-observation
  (gen/hash-map :outcome      (gen/hash-map :status (gen/elements [:completed :failed :pending]))
                :inspection   (gen/hash-map :commits (gen/choose 0 3) :dirty? gen/boolean)
                :verification (gen/hash-map :exit (gen/elements [0 1 2 -1 nil]))))

(defspec ready-for-review-iff-every-observation-is-good 500
  (prop/for-all [o gen-observation]
    (= (= :belt/ready-for-review (core/verdict o))
       (and (= :completed (get-in o [:outcome :status]))
            (pos? (get-in o [:inspection :commits]))
            (not (get-in o [:inspection :dirty?]))
            (= 0 (get-in o [:verification :exit]))))))

(defspec only-ready-for-review-is-a-success-and-goes-to-inreview 500
  (prop/for-all [o gen-observation]
    (let [v (core/verdict o)]
      (and (contains? core/verdicts v)
           (= (core/success? v) (= :belt/ready-for-review v))
           (= (core/card-status v) (if (core/success? v) "inreview" "todo"))))))

;; =============================================================================
;; Golden text
;; =============================================================================

(def ^:private golden-dir "test/hive_workflows/belt/golden")

(def ^:dynamic *update-golden*
  "Bind true (or set BELT_UPDATE_GOLDEN=1) to rewrite golden files from the current output."
  false)

(defn- golden
  "Compare `actual` with the golden file `name`. When updating, the file is
   rewritten first, and the test still asserts it now matches. Review the diff
   of a rewritten golden before committing it: the golden is the spec."
  [name actual]
  (let [f (io/file golden-dir name)]
    (when (or *update-golden* (= "1" (System/getenv "BELT_UPDATE_GOLDEN")))
      (io/make-parents f)
      (spit f actual))
    (is (.isFile f) (str "golden file missing: " f " (run with BELT_UPDATE_GOLDEN=1)"))
    (when (.isFile f)
      (is (= (slurp f) actual) (str "golden mismatch: " name)))))

(def golden-job
  (assoc (job "20260913211739-3f46e57b")
         :job/title "Implement smoke.calc/clamp so bb test passes"
         :job/brief "  File src/smoke/calc.clj has (defn clamp [lo hi x]) that throws.\nReplace the body so it returns x clamped into [lo hi].\n"
         :job/repo "/home/me/PP/belt-smoke"
         :job/files ["src/smoke/calc.clj" "test/smoke/calc_test.clj"]))

(def golden-ws {:path "/home/me/.cache/hive-belt/worktrees/belt-smoke/20260913211739-3f46e57b"
                :branch "belt/20260913211739-3f46e57b"
                :base-sha "13f0282"})

(deftest worker-prompt-golden
  (golden "worker_prompt.txt" (core/worker-prompt golden-job golden-ws)))

(deftest worker-prompt-without-files-golden
  (golden "worker_prompt_no_files.txt" (core/worker-prompt (assoc golden-job :job/files []) golden-ws)))

(deftest report-note-golden
  (golden "report_note_ready.txt"
          (core/report-note {:job golden-job :workspace golden-ws :run-id "belt-0001"
                             :verdict :belt/ready-for-review
                             :outcome {:status :completed :result {:result "Changed calc.clj. 0 failures, 0 errors. sha 4b181a2"}}
                             :inspection {:commits 1 :dirty? false :diffstat " src/smoke/calc.clj | 2 +-\n 1 file changed"}
                             :verification {:exit 0 :out "Ran 3 tests containing 3 assertions.\n0 failures, 0 errors.\n"}})))

(deftest report-note-failed-golden
  (golden "report_note_failed.txt"
          (core/report-note {:job (dissoc golden-job :job/model) :workspace golden-ws :run-id "belt-0002"
                             :verdict :belt/worker-failed
                             :outcome {:status :failed :error-message "venice API error: 429"}
                             :inspection {:commits 0 :dirty? true :diffstat ""}
                             :verification {:exit nil :out ""}})))

(deftest report-note-blocked-golden
  (golden "report_note_blocked.txt"
          (core/report-note {:job golden-job :run-id "belt-0003"
                             :verdict :belt/blocked :blocked-by ["20260913000000-aaaaaaaa"]})))

(deftest worker-prompt-states-the-safety-rules
  (let [p (core/worker-prompt golden-job golden-ws)]
    (doseq [s ["git push" "cd /home/me/.cache/hive-belt/worktrees/belt-smoke/20260913211739-3f46e57b && bb test"
               "Never claim a success you did not observe" "branch `belt/20260913211739-3f46e57b`"]]
      (is (str/includes? p s) s))))
