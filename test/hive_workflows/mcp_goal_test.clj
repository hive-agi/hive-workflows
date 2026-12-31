(ns hive-workflows.mcp-goal-test
  "G8 facade (plan-goal): dry-run soundness cert over demo vocab, :goal/no-plan +
   :goal/invalid-spec fail-loud, empty-federation no-plan, and :author? routing
   through the existing author path. Hermetic — the host (hive-mcp) is absent
   under bare :test, so register's memory persistence is a no-op and author?
   persists only to the process store."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-workflows.frontend.materialize :as materialize]
            [hive-workflows.mcp :as wmcp]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private demo-vi
  {:demo/scan   {:provides #{[:carto/scanned]} :cost 1}
   :demo/test   {:requires #{[:carto/scanned]} :provides #{[:tests/green]} :cost 1}
   :demo/commit {:requires #{[:tests/green]} :provides #{[:work/committed]} :cost 1}
   :demo/notify {:provides #{[:human/notified]} :cost 1}})

(def ^:private goal-spec
  {:goal #{[:work/committed] [:human/notified]} :init #{}})

(deftest goal-run-materializes-the-plan-before-executing
  (testing ":materialize? true lowers every plan step to a card, with the step
            DAG as deps, THROUGH the injected sink, before the engine runs (the
            run itself fails runner-absent hermetically — the point is that
            materialization fired first, so dag-wave would find real cards)"
    (let [created (atom [])
          links   (atom [])
          sink (reify materialize/IPlanSink
                 (-create-task! [_ spec _dir]
                   (swap! created conj (:plan-step-id spec))
                   {:ok (:plan-step-id spec)})
                 (-link-dep! [_ from to _scope]
                   (swap! links conj [from to])
                   [from to]))]
      (wmcp/goal-run goal-spec {:verb-index   demo-vi
                                :materialize? true
                                :plan-sink    sink
                                :directory    "/tmp/goal-run-mat-test"})
      (is (= #{:demo/scan :demo/test :demo/commit :demo/notify}
             (set @created))
          "every plan step became a card before run")
      (testing "the dependency DAG lowered to dependent->producer edges"
        (is (contains? (set @links) [:demo/test :demo/scan]))
        (is (contains? (set @links) [:demo/commit :demo/test]))))))

(deftest plan-goal-dry-run-returns-sound-plan
  (testing "GoalSpec over demo vocab -> sound Plan-EDN + proof (dry-run, no store)"
    (let [r (wmcp/plan-goal goal-spec {:verb-index demo-vi})]
      (is (result/ok? r))
      (is (true? (get-in r [:ok :sound?])))
      (is (= #{:demo/scan :demo/test :demo/commit :demo/notify}
             (set (map :id (get-in r [:ok :plan :steps])))))
      (is (map? (get-in r [:ok :proof])))
      (is (= [:work/committed] (get-in r [:ok :proof :demo/commit])))
      (testing "the cert carries an independent per-wave fact-trace"
        (is (vector? (get-in r [:ok :soundness :fact-trace])))))))

(deftest plan-goal-unsatisfiable-fails-loud
  (testing "a goal fact nobody provides -> :goal/no-plan naming it"
    (let [r (wmcp/plan-goal {:goal #{[:nope/x]} :init #{}} {:verb-index demo-vi})]
      (is (result/err? r))
      (is (= :goal/no-plan (:error r)))
      (is (= [[:nope/x]] (:unsatisfiable r))))))

(deftest plan-goal-invalid-spec-fails-loud
  (testing "a malformed GoalSpec (:goal not a FactSet) -> :goal/invalid-spec"
    (let [r (wmcp/plan-goal {:goal [:not-a-set] :init #{}} {:verb-index demo-vi})]
      (is (result/err? r))
      (is (= :goal/invalid-spec (:error r))))))

(deftest plan-goal-empty-federation-is-no-plan
  (testing "no explicit verb-index + no live ontology'd verbs -> unsatisfiable"
    (let [r (wmcp/plan-goal goal-spec {})]
      (is (result/err? r))
      (is (= :goal/no-plan (:error r))))))

(deftest plan-goal-no-plan-says-WHICH-no-plan
  (testing "an empty federation says the vocabulary is empty, not that the goal is unreachable"
    ;; :goal/no-plan has two very different causes and used to look identical:
    ;; a goal genuinely unreachable through a rich vocabulary, and a vocabulary
    ;; that declares no ontology at all — where nothing is plannable and the
    ;; goal was never the problem. The key is unchanged (the staging point above
    ;; still holds); the error now carries which case it is.
    (let [r (wmcp/plan-goal goal-spec {})]
      (is (result/err? r))
      (is (= :goal/no-plan (:error r)))
      (is (= :goal/no-ontology (:cause r)))
      (is (zero? (:verbs-with-ontology r)))
      (is (string? (:hint r)))))

  (testing "an EXPLICIT verb-index that cannot reach the goal is NOT blamed on the vocabulary"
    ;; Here the caller supplied a real ontology, so :goal/no-plan means what it
    ;; says. Mis-attributing this to an empty federation would send the reader
    ;; to fix the wrong thing.
    (let [r (wmcp/plan-goal {:goal #{[:nothing/provides-this]} :init #{}}
                            {:verb-index demo-vi})]
      (is (result/err? r))
      (is (= :goal/no-plan (:error r)))
      (is (nil? (:cause r)) "an explicit index must not be diagnosed as no-ontology"))))

(deftest plan-goal-author-routes-through-author-path
  (testing ":author? true stores the compiled wf-IR (host absent -> no KG write)"
    (let [wid (str "goal-test-" (System/nanoTime))
          r   (wmcp/plan-goal goal-spec {:verb-index demo-vi :author? true :workflow-id wid})]
      (is (result/ok? r))
      (is (true? (get-in r [:ok :sound?])))
      (is (map? (get-in r [:ok :proof])))
      (testing "the stored goal workflow round-trips through get with goal provenance"
        (let [g (wmcp/get-workflow (get-in r [:ok :workflow-id]))]
          (is (result/ok? g))
          (is (= :goal-edn (get-in g [:ok :ast :wf/meta :plan/source])))
          (is (= (:goal goal-spec) (get-in g [:ok :ast :wf/meta :goal]))))))))

;; ── scope bound: goal-run dispatches ONLY the plan's own cards ─────────────

(defn- recording-sink
  "An IPlanSink that creates a card per step (id \"card-<step>\") except for
   the steps in `fail`, and records nothing else."
  [fail]
  (reify materialize/IPlanSink
    (-create-task! [_ spec _dir]
      (if (contains? fail (:plan-step-id spec))
        {:error :stub/refused}
        {:ok (str "card-" (name (:plan-step-id spec)))}))
    (-link-dep! [_ from to _scope] [from to])))

(defn- recording-dispatch
  "A :dispatch-method port that records [verb ctx-dispatch-opts] per call and
   answers ok — the engine's injected seam, not a redef."
  [calls]
  (fn [verb _args ctx]
    (swap! calls conj [verb (:dispatch-opts ctx)])
    (result/ok {:recorded verb})))

(deftest goal-run-bounds-every-dispatch-to-the-materialized-cards
  (let [calls (atom [])
        r     (wmcp/goal-run goal-spec
                             {:verb-index   demo-vi
                              :materialize? true
                              :plan-sink    (recording-sink #{})
                              :directory    "/tmp/goal-run-bound-test"
                              :run-opts     {:dispatch-method (recording-dispatch calls)}})
        cards #{"card-scan" "card-test" "card-commit" "card-notify"}]
    (is (result/ok? r))
    (is (seq @calls) "the engine dispatched the plan's steps")
    (doseq [[_verb dopts] @calls]
      (is (= cards (:task-ids dopts))
          "every dispatch is bounded to exactly the plan's own cards")
      (is (= "/tmp/goal-run-bound-test" (:cwd dopts))))))

(deftest goal-run-refuses-a-partial-materialization
  (let [calls (atom [])
        r     (wmcp/goal-run goal-spec
                             {:verb-index   demo-vi
                              :materialize? true
                              :plan-sink    (recording-sink #{:demo/test})
                              :run-opts     {:dispatch-method (recording-dispatch calls)}})]
    (is (result/err? r))
    (is (= :goal/materialize-incomplete (:error r)))
    (is (empty? @calls) "nothing is dispatched when the plan is only half on the board")))
