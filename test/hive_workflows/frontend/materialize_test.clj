(ns hive-workflows.frontend.materialize-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-workflows.frontend.materialize :as m]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def sample-plan
  {:id :demo :default-method :dag-wave
   :steps [{:id :a :verb :a :depends-on []}
           {:id :b :verb :b :depends-on [:a]}
           {:id :c :verb :c :depends-on [:a]}
           {:id :d :verb :d :depends-on [:b :c] :method :saa}]})

;; A recording stub sink: assigns a deterministic id per step, records every
;; create and link, and refuses the steps named in `fail?`.
(defrecord StubSink [created links fail?]
  m/IPlanSink
  (-create-task! [_ spec _directory]
    (let [sid (:plan-step-id spec)]
      (if (contains? fail? sid)
        {:error :stub/refused}
        (do (swap! created conj spec)
            {:ok (str "task-" (name sid))}))))
  (-link-dep! [_ from to scope]
    (swap! links conj {:from from :to to :scope scope})
    (str from "->" to)))

(defn stub [& {:keys [fail?]}] (->StubSink (atom []) (atom []) (or fail? #{})))

;; ── pure: plan -> task specs ─────────────────────────────────────────────────

(deftest plan->task-specs-carries-id-and-deps
  (let [specs (m/plan->task-specs sample-plan)]
    (is (= 4 (count specs)))
    (is (= [:a :b :c :d] (mapv :plan-step-id specs)))
    (is (= [[] [:a] [:a] [:b :c]] (mapv :depends-on specs))
        "the producer step-ids survive compilation, ready for remap")
    (is (every? (comp string? :title) specs))
    (testing "a per-step :method is not silently lost — it names the work"
      (is (re-find #":saa" (:description (last specs)))))))

;; ── boundary: materialize! ───────────────────────────────────────────────────

(deftest materialize-creates-a-card-per-step
  (let [s (stub)
        r (m/materialize! s sample-plan {:directory "/x" :scope "demo"})]
    (is (true? (:complete? r)))
    (is (= 4 (count (:task-ids r))))
    (is (= {:a "task-a" :b "task-b" :c "task-c" :d "task-d"} (:step->task r)))
    (is (empty? (:failures r)))))

(deftest edges-point-from-dependent-to-producer
  (testing "step B depends-on A lowers to a B->A edge — which is what dag-wave's
            get-task-dependencies reads (edges FROM B, relation :depends-on)"
    (let [s (stub)
          r (m/materialize! s sample-plan {:scope "demo"})
          edges (set (map (juxt :from :to) @(:links s)))]
      (is (= #{["task-b" "task-a"]
               ["task-c" "task-a"]
               ["task-d" "task-b"]
               ["task-d" "task-c"]}
             edges))
      (is (= 4 (count (:edges r))))
      (is (every? #(= "demo" (:scope %)) @(:links s))))))

(deftest a-failed-card-is-recorded-and-its-edges-skipped
  (testing "n never shrinks silently, and a dropped step leaves no dangling edge"
    (let [s (stub :fail? #{:b})
          r (m/materialize! s sample-plan {:scope "demo"})
          edges (set (map (juxt :from :to) @(:links s)))]
      (is (false? (:complete? r)))
      (is (= 3 (count (:task-ids r))))
      (is (= [:b] (map :step-id (:failures r))))
      (testing "accounting balances — every step is a card or a failure"
        (is (= 4 (+ (count (:task-ids r)) (count (:failures r))))))
      (testing "no edge touches the dropped step; only d->c survives d's two deps"
        (is (not (contains? (set (mapcat (juxt :from :to) @(:links s))) "task-b")))
        (is (= #{["task-c" "task-a"] ["task-d" "task-c"]} edges))))))

(deftest an-empty-plan-is-not-an-error
  (let [r (m/materialize! (stub) {:id :empty :steps []} {})]
    (is (true? (:complete? r)))
    (is (empty? (:task-ids r)))
    (is (empty? (:edges r)))))

;; ── the live host adapter, without a host ────────────────────────────────────

(deftest host-sink-degrades-when-the-host-is-absent
  (testing "no hive-mcp on the classpath -> every step a failure, never a throw
            and never a live write"
    (if (try (requiring-resolve 'hive-mcp.tools.memory-kanban/handle-mem-kanban-create)
             (catch Throwable _ nil))
      (is true "hive-mcp present here; skip the host-absent path to avoid live writes")
      (let [r (m/materialize-goal! sample-plan {:directory "/x"})]
        (is (false? (:complete? r)))
        (is (= 4 (count (:failures r))))
        (is (every? #(= :materialize/host-absent (:error %)) (:failures r)))))))
