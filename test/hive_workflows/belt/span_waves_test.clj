(ns hive-workflows.belt.span-waves-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-workflows.belt.core :as core]))

(defn- job
  [id & {:keys [deps files spans]}]
  (cond-> {:job/id id :job/title (str "Title " id) :job/brief (str "Do " id)
           :job/repo "/repo/x" :job/verify "bb test" :job/provider "venice"
           :job/depends-on (vec deps) :job/files (vec files)}
    spans (assoc :job/spans (vec spans))))

(defn- recording
  "`planner` plus the argument of every call made to it."
  [planner]
  (let [calls (atom [])]
    {:calls   calls
     :planner (fn [jobs] (swap! calls conj jobs) (planner jobs))}))

(defn- one-wave [jobs]
  {:waves [(mapv :job/id jobs)] :unplaced []})

(defn- wave-ids [layered]
  (mapv #(mapv :job/id %) (:waves layered)))

(def ^:private alpha {:file "src/a.clj" :qn "app.a/alpha"})
(def ^:private beta  {:file "src/a.clj" :qn "app.a/beta"})

;; =============================================================================
;; The adapter
;; =============================================================================

(deftest a-job-reads-as-spans-then-whole-files
  (is (= {:job/id         "a"
          :job/depends-on ["z"]
          :job/spans      [{:span/file "/repo/x/src/a.clj" :span/qn "app.a/alpha" :span/mode :body}
                           {:span/file "/repo/x/src/a.clj" :span/qn "app.a/beta" :span/mode :signature}
                           {:span/file "/repo/x/src/b.clj" :span/qn "app.b/c" :span/mode :signature}
                           {:span/file "/repo/x/src/c.clj" :span/qn nil :span/mode :file}
                           {:span/file "/repo/x/README.md" :span/qn nil :span/mode :file}]}
         (core/schedule-job
          (job "a" :deps ["z"] :files ["./README.md"]
               :spans [alpha
                       (assoc beta :mode "signature")
                       {:file "src/b.clj" :qn "app.b/c" :mode :signature}
                       {:file "src/c.clj" :qn " " :mode :body}])))))

(deftest span-files-count-as-the-job's-files
  (is (= #{"/repo/x/src/a.clj" "/repo/x/src/b.clj"}
         (core/job-files (job "a" :files ["src/b.clj"] :spans [alpha]))))
  (is (= [{:file "/repo/x/src/a.clj" :holder "ling-9"}]
         (core/held-files {"/repo/x/src/a.clj" "ling-9"} (job "a" :spans [alpha])))))

;; =============================================================================
;; Layering through the planner port
;; =============================================================================

(deftest a-manifest-without-spans-never-consults-the-planner
  (let [jobs [(job "a" :files ["src/a.clj"]) (job "b" :files ["src/a.clj"])]
        {:keys [calls planner]} (recording one-wave)]
    (is (= (core/layer jobs) (core/layer jobs planner)))
    (is (= [["a"] ["b"]] (wave-ids (core/layer jobs planner))))
    (is (empty? @calls))))

(deftest spans-hand-the-waves-to-the-planner
  (let [jobs [(job "a" :spans [alpha]) (job "b" :spans [beta]) (job "c" :files ["src/c.clj"])]
        {:keys [calls planner]} (recording one-wave)
        layered (core/layer jobs planner)]
    (is (= [["a" "b" "c"]] (wave-ids layered)))
    (is (= jobs (first (:waves layered))) "ids are mapped back to the whole jobs")
    (is (= [(mapv core/schedule-job jobs)] @calls))))

(deftest without-a-planner-spans-layer-as-their-files
  (let [jobs [(job "a" :spans [alpha]) (job "b" :spans [beta])]]
    (is (= [["a"] ["b"]] (wave-ids (core/layer jobs nil))))
    (is (= [["a"] ["b"]] (wave-ids (core/layer jobs (constantly nil)))))))

(deftest a-plan-that-does-not-place-every-job-once-is-ignored
  (let [jobs     [(job "a" :spans [alpha]) (job "b" :spans [beta])]
        fallback [["a"] ["b"]]]
    (testing "a job is missing"
      (is (= fallback (wave-ids (core/layer jobs (constantly {:waves [["a"]] :unplaced []}))))))
    (testing "a job is placed twice"
      (is (= fallback (wave-ids (core/layer jobs (constantly {:waves [["a" "b"] ["a"]] :unplaced []}))))))
    (testing "an unknown id stands in for a job"
      (is (= fallback (wave-ids (core/layer jobs (constantly {:waves [["a" "ghost"]] :unplaced []}))))))))

(deftest the-planner's-unplaced-jobs-are-a-dependency-cycle
  (let [jobs    [(job "a" :deps ["b"] :spans [alpha]) (job "b" :deps ["a"]) (job "c")]
        planner (constantly {:waves [["c"]] :unplaced ["a" "b"]})]
    (is (= ["a" "b"] (mapv :job/id (:unplaced (core/layer jobs planner)))))
    (let [r (core/validate-manifest {:jobs jobs} {:planner planner})]
      (is (= :belt/dependency-cycle (:error r)))
      (is (= ["a" "b"] (:job-ids r))))))

(deftest validate-manifest-layers-through-its-planner
  (let [manifest {:jobs [(job "a" :spans [alpha]) (job "b" :spans [beta])]}]
    (is (= [["a" "b"]]
           (wave-ids (:ok (core/validate-manifest manifest {:planner one-wave})))))
    (is (= [["a"] ["b"]]
           (wave-ids (:ok (core/validate-manifest manifest)))))))
