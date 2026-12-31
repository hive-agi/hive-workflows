(ns hive-workflows.run-retention-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-spi.workflow.engine :as eng]
            [hive-workflows.engine :as engine]
            [hive-workflows.run-retention :as retention]
            [hive-workflows.run-store :as run-store]
            [hive-workflows.frontend.plan :as plan]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private day (* 24 60 60 1000))
(def ^:private now-ms (* 1000 day))

(defrecord StubStore [rows deleted]
  eng/IWorkflowPersistence
  (save-state [_ wid st] (swap! rows assoc wid st) {:saved? true :workflow-id wid})
  (load-state [_ wid] (get @rows wid))
  (list-workflows [_ _opts] (vec (vals @rows)))
  run-store/IRunDeletion
  (delete-state [_ wid] (swap! deleted conj wid) (swap! rows dissoc wid) true))

(defrecord ReadOnlyStore [rows]
  eng/IWorkflowPersistence
  (save-state [_ wid _] {:saved? false :workflow-id wid})
  (load-state [_ wid] (get rows wid))
  (list-workflows [_ _opts] (vec (vals rows))))

(defn- stub [& runs]
  (->StubStore (atom (into {} (map (juxt :workflow-id identity)) runs)) (atom [])))

(defn- run [wid status age-days]
  {:workflow-id wid :status status :started-at (- now-ms (* age-days day))
   :completed-at (when (not= :running status) (- now-ms (* age-days day)))})

(deftest age-rule-prunes-old-finished-runs-only
  (let [s (stub (run "old-done" :completed 40) (run "old-failed" :failed 31)
                (run "old-interrupted" :interrupted 90) (run "fresh" :completed 2)
                (run "old-running" :running 400))
        r (retention/prune! s {:max-age-days 30 :max-count 0} now-ms)]
    (is (= #{"old-done" "old-failed" "old-interrupted"} (set (:pruned r))))
    (is (= #{"fresh" "old-running"} (set (keys @(:rows s)))))))

(deftest count-rule-keeps-the-newest-finished
  (let [s (stub (run "a" :completed 1) (run "b" :completed 2) (run "c" :cancelled 3)
                (run "d" :completed 4) (run "live" :running 9))
        r (retention/prune! s {:max-age-days 0 :max-count 2} now-ms)]
    (is (= ["c" "d"] (:pruned r)))
    (is (= #{"a" "b" "live"} (set (keys @(:rows s)))))))

(deftest never-deletes-an-active-run
  (testing "a run the engine holds in process is skipped even when finished and old"
    (let [s (stub (run "held" :completed 99) (run "other" :completed 99))]
      (is (= ["other"] (:pruned (retention/prune! s {:max-age-days 1 :max-count 0} now-ms #{"held"}))))))
  (testing "a running stepped run is never a candidate, however old"
    (let [s (stub (assoc (run "stepped" :running 500) :last-step [0]))]
      (is (empty? (:pruned (retention/prune! s {:max-age-days 1 :max-count 1} now-ms))))
      (is (empty? @(:deleted s))))))

(deftest disabled-policy-and-read-only-store-delete-nothing
  (let [s (stub (run "x" :completed 500))]
    (is (empty? (:pruned (retention/prune! s {:max-age-days 0 :max-count 0} now-ms)))))
  (is (= :run-store/no-delete
         (:reason (retention/prune! (->ReadOnlyStore {"x" (run "x" :completed 500)})
                                    {:max-age-days 1 :max-count 0} now-ms)))))

(deftest engine-prune-skips-runs-in-process
  (let [s (stub (run "persisted" :completed 60) (run "mine" :completed 60))
        e (engine/combinator-engine (plan/plan-compiler) s)]
    (swap! (:runs e) assoc "mine" {:workflow-id "mine" :status :running})
    (is (= ["persisted"] (:pruned (retention/prune-engine-runs! e {:max-age-days 30 :max-count 0} now-ms))))))

(deftest edn-dir-store-deletes-run-files
  (let [dir (str (java.nio.file.Files/createTempDirectory "wf-ret" (make-array java.nio.file.attribute.FileAttribute 0)))
        s   (run-store/edn-dir-run-store dir)]
    (eng/save-state s "gone/1" (run "gone/1" :completed 50))
    (eng/save-state s "kept" (run "kept" :completed 1))
    (is (= ["gone/1"] (:pruned (retention/prune! s {:max-age-days 30 :max-count 0} now-ms))))
    (is (nil? (eng/load-state s "gone/1")))
    (is (some? (eng/load-state s "kept")))
    (is (true? (run-store/delete-state s "never-existed")))
    (doseq [f (reverse (file-seq (io/file dir)))] (.delete f))))

(deftest policy-resolves-through-hive-di
  (let [no-env {:env-fn (constantly nil)}]
    (is (= {:max-age-days 30 :max-count 1000} (retention/resolve-policy nil no-env)))
    (is (= {:max-age-days 7 :max-count 1000} (retention/resolve-policy {:max-age-days 7} no-env)))
    (is (= {:max-age-days 30 :max-count 5}
           (retention/resolve-policy {} {:env-fn {"HIVE_WORKFLOW_RUN_MAX_COUNT" "5"}})))
    (testing "an invalid value falls back to the defaults"
      (is (= {:max-age-days 30 :max-count 1000} (retention/resolve-policy {:max-count "lots"} no-env)))
      (is (= {:max-age-days 30 :max-count 1000} (retention/resolve-policy {:max-count -3} no-env))))))
