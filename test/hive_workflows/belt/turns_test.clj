(ns hive-workflows.belt.turns-test
  "A worker's turns are a lease. The belt declares it per job, collects with a
   sliding deadline, tells a truncated worker apart from a lazy one, shows the
   lease in the report, and tells the next attempt it ran out."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-spi.workflow.strategy :as spi]
            [hive-workflows.belt.core :as core]
            [hive-workflows.belt.review :as review]
            [hive-workflows.belt.run :as run]
            [hive-workflows.method :as method]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- job [id]
  {:job/id id :job/title (str "Title " id) :job/brief (str "Do " id)
   :job/repo "/repo/x" :job/verify "bb test" :job/provider "venice"
   :job/model "deepseek-v4-flash" :job/depends-on []})

(def ^:private truncated-outcome
  {:status :completed
   :result {:max-turns? true :result "partial"
            :budget {:initial 50 :granted 100 :used 100 :hard-cap 200
                     :extensions [{:source :agent :turns 50 :granted 50 :verdict :verdict/granted}
                                  {:source :exhausted :turns 50 :granted 0 :verdict :verdict/denied}]}}})

(deftest truncation-is-read-from-the-member-outcome
  (is (core/truncated? {:status :completed :result {:max-turns? true}}))
  (is (core/truncated? {:status :completed :termination :max-turns}))
  (is (core/truncated? {:status :completed :result {:constraint :max-turns}}))
  (is (not (core/truncated? {:status :completed :result {:result "done"}})))
  (is (not (core/truncated? {:status :failed})))
  (is (= (get-in truncated-outcome [:result :budget]) (core/budget-of truncated-outcome)))
  (is (nil? (core/budget-of {:status :completed :result "text"}))))

(deftest a-truncated-worker-that-did-not-deliver-is-truncated-not-lazy
  (let [out truncated-outcome]
    (is (= :belt/truncated (core/verdict {:outcome out :inspection {:commits 0 :dirty? false} :verification {:exit nil}})))
    (is (= :belt/truncated (core/verdict {:outcome out :inspection {:commits 1 :dirty? true} :verification {:exit nil}})))
    (is (= :belt/truncated (core/verdict {:outcome out :inspection {:commits 1 :dirty? false} :verification {:exit 1}})))
    (testing "a verified delivery is still ready for review, however it ended"
      (is (= :belt/ready-for-review (core/verdict {:outcome out :inspection {:commits 1 :dirty? false} :verification {:exit 0}}))))
    (testing "a failed loop is worker-failed, whatever its budget said"
      (is (= :belt/worker-failed (core/verdict {:outcome (assoc out :status :failed) :inspection {:commits 0} :verification {}}))))
    (is (false? (core/success? :belt/truncated)))
    (is (= "todo" (core/card-status :belt/truncated)))))

(deftest the-report-shows-the-lease
  (let [note (core/report-note {:job (job "j1") :workspace {:path "/w" :branch "belt/j1" :base-sha "abc"}
                                :run-id "r" :verdict :belt/truncated :outcome truncated-outcome
                                :inspection {:commits 0 :dirty? false} :verification {:exit nil :out ""}})]
    (is (str/includes? note "RAN OUT OF TURNS"))
    (is (str/includes? note "- turns: 100 used of 100 granted (cap 200), 1 of 2 extension requests granted"))
    (is (str/includes? note "- verdict: truncated")))
  (testing "a report without a lease says nothing about turns"
    (let [note (core/report-note {:job (job "j1") :run-id "r" :verdict :belt/no-commit
                                  :outcome {:status :completed :result {:result "done"}}
                                  :inspection {:commits 0 :dirty? false} :verification {:exit nil :out ""}})]
      (is (not (str/includes? note "- turns:")))
      (is (not (str/includes? note "RAN OUT"))))))

(deftest a-job-declares-its-lease-and-the-wave-collects-sliding
  (let [p (core/dispatch-params [[(assoc (job "a") :job/turns {:initial 80 :hard-cap 240 :judge :llm})
                                  {:path "/w" :branch "b"}]] 1000)]
    (is (= {:initial 80 :hard-cap 240 :judge :llm} (:turn-budget (first (:providers p)))))
    (is (= :sliding (:deadline-policy p)) "the belt's default: progress keeps the wave alive"))
  (let [p (core/dispatch-params [[(job "a") {:path "/w" :branch "b"}]] nil {:deadline-policy :fixed})]
    (is (not (contains? (first (:providers p)) :turn-budget)) "no :job/turns, the backend's default lease")
    (is (= :fixed (:deadline-policy p)))))

(deftest the-step-deadline-policy-reaches-collect
  (let [ns-sym 'hive-agent.swarm.mcp-tool
        n      (create-ns ns-sym)
        calls  (atom [])]
    (intern n 'handle-dispatch (fn [p] (swap! calls conj [:dispatch p])
                                 {:type "text" :text (pr-str {:wave-id "w" :size 1 :roster []})}))
    (intern n 'handle-collect  (fn [p] (swap! calls conj [:collect p])
                                 {:type "text" :text (pr-str {:wave-id "w" :outcomes [{:status :completed}]})}))
    (try
      (spi/dispatch (method/->LingWaveStrategy)
                    {:id :s :title "s" :task "t" :providers [{:provider :venice}]
                     :timeout-ms 5 :deadline-policy :sliding :max-wall-ms 60}
                    {:run-id "r"})
      (let [[_ p] (second @calls)]
        (is (= "sliding" (:deadline_policy p)))
        (is (= 60 (:max_wall_ms p)))
        (is (= 5 (:timeout_ms p))))
      (finally (remove-ns ns-sym)))))

(deftest the-rerun-brief-tells-the-next-attempt-it-ran-out
  (let [ledger (run/memory-ledger)]
    (run/save-run! ledger {:run-id "r1"
                           :records {"j1" {:job (job "j1") :verdict :belt/truncated :outcome truncated-outcome}}})
    (let [brief (get-in (review/rerun-manifest ledger "r1") [:jobs 0 :job/brief])]
      (is (str/includes? brief "RAN OUT OF TURNS"))
      (is (str/includes? brief "100 turns used of 100 granted, 2 extension requests"))
      (is (str/includes? brief "request_turns EARLY")))))
