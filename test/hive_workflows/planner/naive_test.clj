(ns hive-workflows.planner.naive-test
  "GOAL-G4 tests for the NaivePlanner DefaultAdapter.

   Unit (the Proves clause): a linear 3-chain lowers to three sequential waves;
   a diamond shared-provider dedupes to one producing step feeding a parallel
   middle wave; an unprovidable fact is NAMED in the :unsatisfiable chain; the
   :max-depth bound is respected; the same input twice yields an identical plan;
   plus min-cost selection, STRIPS :deletes, and the IGoalPlanner record.
   PROPERTY (the invariant): every ok output passes the G2 soundness checker
   AND achieves its goal — soundness-by-construction, generatively verified."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.set :as set]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as r]
            [hive-contracts.workflow.planner :as planner]
            [hive-workflows.dag :as dag]
            [hive-workflows.verify.soundness :as sound]
            [hive-workflows.planner.naive :as naive]))

;;; ===========================================================================
;;; Fixtures
;;; ===========================================================================

(def scanned   [:carto/scanned])
(def green     [:tests/green])
(def committed [:work/committed])

(def lin-vi
  "scan -> scanned; test consumes scanned -> green; commit consumes green ->
   committed. The canonical linear regression chain."
  {:demo/scan   {:requires #{} :provides #{scanned} :deletes #{} :cost 1}
   :demo/test   {:requires #{scanned} :provides #{green} :deletes #{} :cost 1}
   :demo/commit {:requires #{green} :provides #{committed} :deletes #{} :cost 1}})

(def base  [:f/base])
(def left  [:f/left])
(def right [:f/right])
(def top   [:f/top])

(def diamond-vi
  "base feeds both left and right; top consumes left AND right — a diamond whose
   shared producer must dedupe to one step."
  {:v/base  {:provides #{base}}
   :v/left  {:requires #{base} :provides #{left}}
   :v/right {:requires #{base} :provides #{right}}
   :v/top   {:requires #{left right} :provides #{top}}})

(defn- step-by-id [plan id]
  (first (filter #(= id (:id %)) (:steps plan))))

(defn- plan-of [res] (:ok res))

;;; ===========================================================================
;;; Unit — the Proves clause
;;; ===========================================================================

(deftest linear-3-chain
  (let [res  (naive/plan-goal* {:goal #{committed} :init #{}} lin-vi {})
        plan (plan-of res)]
    (is (r/ok? res))
    (testing "output is a valid GoalPlan (G3 schema)"
      (is (planner/goal-plan? plan))
      (is (nil? (planner/explain-goal-plan plan))))
    (testing "each step carries the ontology verb-id under :id and :verb"
      (is (= 3 (count (:steps plan))))
      (is (every? #(= (:id %) (:verb %)) (:steps plan))))
    (testing ":depends-on = producer-of-my-precondition edges"
      (is (= []            (:depends-on (step-by-id plan :demo/scan))))
      (is (= [:demo/scan]  (:depends-on (step-by-id plan :demo/test))))
      (is (= [:demo/test]  (:depends-on (step-by-id plan :demo/commit)))))
    (testing "cost = sum of verb costs; proof names each step's established fact"
      (is (= 3 (:cost plan)))
      (is (= committed (get (:proof plan) :demo/commit)))
      (is (= green     (get (:proof plan) :demo/test)))
      (is (= scanned   (get (:proof plan) :demo/scan))))
    (testing "kahn-waves lowers to three sequential waves"
      (is (= [[:demo/scan] [:demo/test] [:demo/commit]]
             (mapv #(mapv :id %) (dag/kahn-waves (:steps plan))))))
    (testing "passes the G2 soundness checker"
      (is (r/ok? (sound/check-soundness (:steps plan) #{} lin-vi))))))

(deftest diamond-shared-provider-parallelizes
  (let [res  (naive/plan-goal* {:goal #{top} :init #{}} diamond-vi {})
        plan (plan-of res)]
    (is (r/ok? res))
    (is (planner/goal-plan? plan))
    (testing "the shared provider is emitted exactly ONCE (dedupe)"
      (is (= 1 (count (filter #(= :v/base (:id %)) (:steps plan)))))
      (is (= 4 (count (:steps plan)))))
    (testing "both dependents point at the single producer"
      (is (= [:v/base] (:depends-on (step-by-id plan :v/left))))
      (is (= [:v/base] (:depends-on (step-by-id plan :v/right))))
      (is (= [:v/left :v/right] (vec (sort (:depends-on (step-by-id plan :v/top)))))))
    (testing "kahn-waves yields a PARALLEL middle wave"
      (is (= [[:v/base] [:v/left :v/right] [:v/top]]
             (mapv #(vec (sort (mapv :id %))) (dag/kahn-waves (:steps plan))))))
    (testing "cost counts the shared producer once; plan is sound"
      (is (= 4 (:cost plan)))
      (is (r/ok? (sound/check-soundness (:steps plan) #{} diamond-vi))))))

(deftest unprovidable-fact-is-named
  (testing "a goal fact nobody provides -> :goal/no-plan naming that fact"
    (let [res (naive/plan-goal* {:goal #{[:x/ghost]} :init #{}} lin-vi {})]
      (is (planner/no-plan? res))
      (is (= :goal/no-plan (:error res)))
      (is (= [[:x/ghost]] (:unsatisfiable res)))))
  (testing "an unreachable precondition names the blocked leaf + regression chain"
    (let [res (naive/plan-goal* {:goal #{green} :init #{}}
                                {:demo/test {:requires #{scanned} :provides #{green}}} {})]
      (is (planner/no-plan? res))
      (is (= [green scanned] (:unsatisfiable res))))))

(deftest depth-bound-respected
  (testing "a 3-chain does not fit within :max-depth 2 -> no-plan"
    (let [res (naive/plan-goal* {:goal #{committed} :init #{} :max-depth 2} lin-vi {})]
      (is (planner/no-plan? res))
      (is (= [committed green scanned] (:unsatisfiable res)))))
  (testing "the same goal is solvable at :max-depth 3"
    (is (r/ok? (naive/plan-goal* {:goal #{committed} :init #{} :max-depth 3} lin-vi {})))))

(deftest deterministic-same-input-same-plan
  (testing "identical input yields an identical plan (no clock/random)"
    (is (= (naive/plan-goal* {:goal #{committed} :init #{}} lin-vi {})
           (naive/plan-goal* {:goal #{committed} :init #{}} lin-vi {})))
    (is (= (naive/plan-goal* {:goal #{top} :init #{}} diamond-vi {})
           (naive/plan-goal* {:goal #{top} :init #{}} diamond-vi {})))))

(deftest min-cost-provider-wins
  (testing "of two providers of the same fact, the cheaper is selected"
    (let [vi   {:v/cheap {:provides #{[:f/g]} :cost 1}
                :v/dear  {:provides #{[:f/g]} :cost 5}}
          plan (plan-of (naive/plan-goal* {:goal #{[:f/g]} :init #{}} vi {}))]
      (is (= [:v/cheap] (mapv :id (:steps plan))))
      (is (= 1 (:cost plan))))))

(deftest goal-already-satisfied-is-the-empty-plan
  (testing "goal subset of init -> an ok, empty, zero-cost plan"
    (let [res (naive/plan-goal* {:goal #{scanned} :init #{scanned}} lin-vi {})]
      (is (r/ok? res))
      (is (= {:steps [] :proof {} :cost 0} (plan-of res)))
      (is (planner/goal-plan? (plan-of res))))))

(deftest strips-deletes-respected
  (testing "a verb that provides AND deletes the same fact cannot establish it"
    (is (planner/no-plan?
         (naive/plan-goal* {:goal #{[:f/g]} :init #{}}
                           {:v/bad {:provides #{[:f/g]} :deletes #{[:f/g]}}} {}))))
  (testing "a clean provider is chosen over a self-deleting one, cost regardless"
    (let [vi   {:v/bad  {:provides #{[:f/g]} :deletes #{[:f/g]} :cost 1}
                :v/good {:provides #{[:f/g]} :cost 3}}
          plan (plan-of (naive/plan-goal* {:goal #{[:f/g]} :init #{}} vi {}))]
      (is (= [:v/good] (mapv :id (:steps plan)))))))

(deftest provider-cycle-is-no-plan-not-a-loop
  (testing "a verb whose only route to its own precondition is itself -> no-plan"
    (let [res (naive/plan-goal* {:goal #{[:f/g]} :init #{}}
                                {:v/self {:requires #{[:f/g]} :provides #{[:f/g]}}} {})]
      (is (planner/no-plan? res)))))

(deftest naive-planner-implements-the-port
  (testing "the record satisfies IGoalPlanner and threads its Result"
    (is (satisfies? planner/IGoalPlanner (naive/naive-planner)))
    (is (satisfies? planner/IGoalPlanner naive/default-planner))
    (let [res (planner/plan-goal (naive/naive-planner)
                                 {:goal #{committed} :init #{}} lin-vi {})]
      (is (r/ok? res))
      (is (planner/goal-plan? (:ok res)))
      (is (= res (naive/plan-goal* {:goal #{committed} :init #{}} lin-vi {})))))
  (testing "the record threads the :goal/no-plan err too"
    (is (planner/no-plan?
         (planner/plan-goal naive/default-planner
                            {:goal #{[:x/ghost]} :init #{}} lin-vi {})))))

;;; ===========================================================================
;;; Property — soundness-by-construction, generatively verified
;;; ===========================================================================

(def ^:private universe (mapv (fn [k] [k]) [:f/a :f/b :f/c :f/d :f/e]))

(def ^:private gen-instance
  "A random propositional planning problem (delete-free — deletes are exercised
   by the unit cases): 1..6 verbs, each with a non-empty :provides and a random
   :requires / :cost over `universe`, plus a random goal + init."
  (gen/let [nverbs (gen/choose 1 6)
            goal   (gen/set (gen/elements universe))
            init   (gen/set (gen/elements universe))
            rows   (apply gen/tuple
                          (for [i (range nverbs)]
                            (gen/let [req  (gen/set (gen/elements universe))
                                      prov (gen/not-empty (gen/set (gen/elements universe)))
                                      cost (gen/choose 1 5)]
                              {:vid  (keyword "v" (str i))
                               :onto {:requires req :provides prov :deletes #{} :cost cost}})))]
    {:goal goal :init init :verb-index (into {} (map (juxt :vid :onto)) rows)}))

(defn- goal-achieved?
  "Delete-free: the goal holds in init unioned with every chosen verb's provides."
  [goal init verb-index steps]
  (set/subset? (set goal)
               (reduce (fn [s step] (set/union s (:provides (verb-index (:verb step)))))
                       (set init) steps)))

(defspec ok-output-passes-g2-checker-and-achieves-goal 400
  (prop/for-all [{:keys [goal init verb-index]} gen-instance]
    (let [res (naive/plan-goal* {:goal goal :init init} verb-index {})]
      (if (r/ok? res)
        (let [plan (:ok res)]
          (and (planner/goal-plan? plan)
               (r/ok? (sound/check-soundness (:steps plan) init verb-index))
               (goal-achieved? goal init verb-index (:steps plan))))
        (and (planner/no-plan? res) (vector? (:unsatisfiable res)))))))

(defspec plan-goal-is-deterministic 200
  (prop/for-all [{:keys [goal init verb-index]} gen-instance]
    (= (naive/plan-goal* {:goal goal :init init} verb-index {})
       (naive/plan-goal* {:goal goal :init init} verb-index {}))))
