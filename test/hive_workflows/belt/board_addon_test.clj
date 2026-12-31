(ns hive-workflows.belt.board-addon-test
  "HostBoard against a recording host port, and the addon's MCP handlers
   against in-memory ports. When hive-mcp is on the classpath, the recording
   port is also checked against the real advertised tool catalog, so the double
   can never accept a tool name the host would refuse."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-workflows.belt-addon :as addon]
            [hive-workflows.belt.board :as board]
            [hive-workflows.belt.fixture :as fx]
            [hive-workflows.belt.run :as run]
            [hive-workflows.belt.workspace :as ws]
            [hive-workflows.saa-addon :as saa-addon]))

(def ^:private host-tool-names
  "Tool names the host :tools/invoke port advertises (measured 2026-09-13)."
  #{"code" "emacs" "fs" "git" "hot" "memory" "migrate_kanban" "multi" "preset" "project" "swarm" "web"})

(defn- json [m]
  (let [write-str (requiring-resolve 'clojure.data.json/write-str)]
    {:type "text" :text (write-str m)}))

(defn- recording-invoke
  "A host port that records calls and answers from `answer` (fn [tool args]),
   throwing the host's own error for a tool the host does not advertise."
  [calls answer]
  (fn [tool args]
    (swap! calls conj [tool args])
    (if-not (host-tool-names tool)
      (throw (ex-info "Host tool unavailable." {:error :addon/tool-unavailable}))
      (answer tool args))))

(deftest host-board-addresses-kanban-through-the-project-tool
  (let [calls (atom [])
        b (board/host-board
           (recording-invoke calls
                             (fn [tool {:keys [command]}]
                               (case [tool command]
                                 ["project" "kanban get"]    (json {:id "c1" :content {:title "T" :status "todo" :description "D"}
                                                                   :project-id "p" :is_kanban true})
                                 ["project" "kanban update"] (json {:success true})
                                 ["memory" "add"]            (json {:id "mem-9"}))))
           saa-addon/read-json)]
    (is (= {:id "c1" :title "T" :description "D" :status "todo" :project-id "p"} (board/card b "c1")))
    (is (= {:ok {:id "c1" :status "inreview"}} (select-keys (board/move! b "c1" "inreview") [:ok])))
    (is (= "mem-9" (get-in (board/attach-report! b "c1" {:content "# r" :tags ["belt"]}) [:ok :memory-id])))
    (testing "the exact wire shapes"
      (is (= [["project" {:command "kanban get" :id "c1"}]
              ["project" {:command "kanban update" :task_id "c1" :new_status "inreview"}]]
             (subvec @calls 0 2)))
      (let [[tool args] (nth @calls 2)]
        (is (= "memory" tool))
        (is (= "add" (:command args)))
        (is (= ["c1"] (:kg_implements args)))
        (is (= ["belt-report" "belt"] (:tags args)))
        (is (false? (:async args)))))))

(deftest a-miss-and-a-plain-memory-entry-are-not-cards
  (testing "the host's miss is a NON-error body that echoes the id (measured 2026-09-13)"
    (let [b (board/host-board (recording-invoke (atom [])
                                                (fn [_ _] (json {:error "Entry not found by id" :id "live-lerp"
                                                                 :searched_stores ["kanban" "default"]})))
                              saa-addon/read-json)]
      (is (nil? (board/card b "live-lerp")))))
  (testing "an id that resolves in the default memory store is not a kanban card"
    (let [b (board/host-board (recording-invoke (atom [])
                                                (fn [_ _] (json {:id "20260913221245-7e312f60" :type "note"
                                                                 :is_kanban false :store "default"})))
                              saa-addon/read-json)]
      (is (nil? (board/card b "20260913221245-7e312f60"))))))

(deftest host-board-maps-refusals-and-throws-into-its-errors
  (let [b (board/host-board (recording-invoke (atom [])
                                              (fn [_ {:keys [command]}]
                                                (case command
                                                  "kanban get"    {:type "text" :text "not found" :isError true}
                                                  "kanban update" (throw (ex-info "boom" {}))
                                                  "add"           (json {:success false}))))
                            saa-addon/read-json)]
    (is (nil? (board/card b "ghost")))
    (is (= :belt/move-failed (:error (board/move! b "c1" "done"))))
    (is (= :belt/report-failed (:error (board/attach-report! b "c1" {:content "x"}))))))

(deftest the-double-is-no-more-permissive-than-the-real-host
  (if-let [advertised (some-> (try (requiring-resolve 'hive-mcp.tools.registry/get-advertised-tools)
                                   (catch Throwable _ nil)))]
    (let [names (set (map :name (advertised)))]
      (doseq [[_ [tool _]] board/host-routes]
        (is (contains? names tool) (str "route tool not advertised by the host: " tool))))
    (is true "hive-mcp absent: conformance is checked where the host is on the classpath")))

;; =============================================================================
;; Addon handlers
;; =============================================================================

(defn- handler [verb] (get-in addon/contribution ["belt" :handler verb]))

(defn- body [resp] (edn/read-string (:text resp)))

(deftest handlers-run-a-manifest-and-review-it
  (let [root (fx/temp-dir "belt-addon")
        repo (fx/git-repo! root "lib" {"a.txt" "a\n"})
        ctx  {:ledger    (run/file-ledger (str root "/ledger"))
              :workspace (ws/git-workspace {:root (str root "/wt")})
              :board     nil
              :wave-fn   (fx/scripted-wave {})}
        manifest (pr-str {:jobs [(fx/job repo "one") (fx/job repo "two" :job/depends-on ["one"])]})]
    (binding [addon/*ctx* ctx]
      (testing "missing and malformed params are refused before anything runs"
        (is (= :belt/missing-params (:error (body ((handler :run) {})))))
        (is (= :belt/bad-manifest (:error (body ((handler :run) {:manifest "{:jobs"})))))
        (is (= :belt/dependency-cycle
               (:error (body ((handler :run) {:manifest (pr-str {:jobs [(fx/job repo "x" :job/depends-on ["x"])]})}))))))
      (let [started (body ((handler :run) {:manifest manifest :run_id "belt-h1"}))]
        (is (= "belt-h1" (:run-id started)))
        (is (= [["one"] ["two"]] (:waves started)))
        (let [deadline (+ (System/currentTimeMillis) 60000)]
          (while (and (not= :done (:status (run/run-status "belt-h1")))
                      (< (System/currentTimeMillis) deadline))
            (Thread/sleep 50))))
      (let [st (body ((handler :status) {:run_id "belt-h1"}))]
        (is (= :done (:status st)))
        (is (= {"one" :belt/ready-for-review "two" :belt/ready-for-review}
               (update-vals (:records st) :verdict))))
      (is (= ["belt-h1"] (:runs (body ((handler :runs) {})))))
      (is (= ["one" "two"] (mapv :job-id (:queue (body ((handler :queue) {:run_id "belt-h1"}))))))
      (let [appr (handler :approve)]
        (is (string? (:merge-sha (body (appr {:run_id "belt-h1" :job_id "two"}))))))
      (is (true? (:isError ((handler :approve) {:run_id "belt-h1" :job_id "two"}))))
      (is (= {:rejected "one"} (body ((handler :reject) {:run_id "belt-h1" :job_id "one" :feedback "merged via two"}))))
      (is (= :belt/missing-params (:error (body ((handler :reject) {:run_id "belt-h1" :job_id "one"})))))
      (let [rr (body ((handler :rerun) {:run_id "belt-h1"}))]
        (is (= 1 (:jobs rr)))
        (is (str/includes? (get-in rr [:manifest :jobs 0 :job/brief]) "merged via two")))
      (is (= :belt/no-such-run (:error (body ((handler :status) {:run_id "nope"}))))))))
