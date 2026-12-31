(ns hive-workflows.verify.soundness-test
  "GOAL-G2 tests for the plan soundness checker.

   Unit: sound plan ok; a missing precondition names step+fact; a same-wave
   provider does NOT satisfy a peer's precondition; a delete invalidates a
   later require; opaque-verb :skip vs :reject; cyclic plan. PROPERTY: over
   generated random DAG plans the checker verdict agrees with an independent
   fact-simulation executor. Wiring: the opt-in :check-soundness? flag on
   frontend.plan/validate-plan*."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.set :as set]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [malli.core :as m]
            [hive-dsl.result :as r]
            [hive-workflows.verify.soundness :as sound]
            [hive-workflows.frontend.plan :as plan]))

;;; ===========================================================================
;;; Fixtures — an explicit verb-index (the "for tests" projection)
;;; ===========================================================================

(def scanned [:c/scanned])
(def green   [:t/green])
(def built   [:b/built])

(def vi
  "verb-id -> effect ontology. scan produces scanned; test consumes scanned,
   produces green; wipe deletes scanned; build produces built."
  {:v/scan  {:requires #{} :provides #{scanned} :deletes #{} :cost 1}
   :v/test  {:requires #{scanned} :provides #{green} :deletes #{} :cost 1}
   :v/wipe  {:requires #{} :provides #{} :deletes #{scanned} :cost 1}
   :v/build {:requires #{} :provides #{built} :deletes #{} :cost 1}})

;;; ===========================================================================
;;; Unit — the Proves clause
;;; ===========================================================================

(deftest sound-plan-is-ok
  (let [res (sound/check-soundness
             [{:id :a :verb :v/scan}
              {:id :b :depends-on [:a] :verb :v/test}]
             #{} vi)]
    (is (r/ok? res))
    (is (true? (:sound (:ok res))))
    (testing "ok payload conforms to SoundnessReport"
      (is (m/validate sound/SoundnessReport (:ok res))))
    (testing "per-wave fact-trace threads state forward"
      (let [trace (:fact-trace (:ok res))]
        (is (= 2 (count trace)))
        (is (= #{} (:state-before (first trace))))
        (is (= #{scanned} (:state-after (first trace))))
        (is (= #{scanned} (:state-before (second trace))))
        (is (= #{scanned green} (:state-after (second trace))))))))

(deftest missing-fact-names-step-and-fact
  (let [res (sound/check-soundness
             [{:id :a :verb :v/scan}
              {:id :b :depends-on [:a] :verb :v/test :requires-extra true}
              ;; c requires green AND a never-provided fact
              {:id :c :depends-on [:b] :verb :v/needs-ghost}]
             #{}
             (assoc vi :v/needs-ghost {:requires #{green [:x/ghost]} :provides #{} :deletes #{} :cost 1}))]
    (is (r/err? res))
    (is (= :plan/unsound (:error res)))
    (is (= :c (:step-id res)) "names the offending step")
    (is (= #{[:x/ghost]} (:missing res)) "names only the unsatisfiable fact")
    (is (= 2 (:wave-idx res)))
    (testing "err data conforms to UnsoundError"
      (is (m/validate sound/UnsoundError (select-keys res [:step-id :missing :wave-idx]))))))

(deftest same-wave-provider-is-not-counted
  (testing "a provides scanned, b requires scanned, but no edge -> both wave 0"
    (let [res (sound/check-soundness
               [{:id :a :verb :v/scan}
                {:id :b :verb :v/test}]
               #{} vi)]
      (is (r/err? res))
      (is (= :plan/unsound (:error res)))
      (is (= :b (:step-id res)))
      (is (= #{scanned} (:missing res)))
      (is (= 0 (:wave-idx res)) "the failure is IN wave 0, not a later wave")))
  (testing "the same two steps become sound once b depends on a (wave 1)"
    (is (r/ok? (sound/check-soundness
                [{:id :a :verb :v/scan}
                 {:id :b :depends-on [:a] :verb :v/test}]
                #{} vi)))))

(deftest delete-invalidates-later-require
  (testing "scan -> wipe(deletes scanned) -> test(requires scanned) is unsound"
    (let [res (sound/check-soundness
               [{:id :a :verb :v/scan}
                {:id :b :depends-on [:a] :verb :v/wipe}
                {:id :c :depends-on [:b] :verb :v/test}]
               #{} vi)]
      (is (r/err? res))
      (is (= :plan/unsound (:error res)))
      (is (= :c (:step-id res)))
      (is (= #{scanned} (:missing res)))
      (is (= 2 (:wave-idx res)))))
  (testing "without the wipe the same chain is sound"
    (is (r/ok? (sound/check-soundness
                [{:id :a :verb :v/scan}
                 {:id :c :depends-on [:a] :verb :v/test}]
                #{} vi)))))

(deftest opaque-skip-vs-reject
  (let [steps [{:id :a :verb :v/scan}
               {:id :b :depends-on [:a] :verb :v/unknown-opaque}]]
    (testing ":skip (default) tolerates the opaque verb — plan is sound"
      (let [res (sound/check-soundness steps #{} vi)]
        (is (r/ok? res))
        (is (true? (:sound (:ok res))))))
    (testing ":reject fails loud, naming the opaque step + verb"
      (let [res (sound/check-soundness steps #{} vi {:opaque :reject})]
        (is (r/err? res))
        (is (= :plan/opaque-verb (:error res)))
        (is (= :b (:step-id res)))
        (is (= :v/unknown-opaque (:verb res)))
        (is (= 1 (:wave-idx res)))))))

(deftest cyclic-plan-is-a-railway-error
  (let [res (sound/check-soundness
             [{:id :x :depends-on [:y] :verb :v/scan}
              {:id :y :depends-on [:x] :verb :v/scan}]
             #{} vi)]
    (is (r/err? res))
    (is (= :plan/cyclic (:error res)))
    (is (= #{:x :y} (set (:pending res))))))

(deftest empty-plan-is-trivially-sound
  (let [res (sound/check-soundness [] #{} vi)]
    (is (r/ok? res))
    (is (= [] (:fact-trace (:ok res))))))

(deftest init-facts-satisfy-preconditions
  (testing "test verb is sound at wave 0 when scanned is already in init"
    (is (r/ok? (sound/check-soundness [{:id :a :verb :v/test}] #{scanned} vi)))))

;;; ===========================================================================
;;; Property — checker verdict agrees with a fact-simulation executor
;;; ===========================================================================

(def ^:private universe (mapv (fn [k] [k]) [:f/a :f/b :f/c :f/d]))

(def ^:private gen-plan
  "Random ACYCLIC plan: step i may depend only on earlier steps (so no cycle);
   each step's verb id = its step id, with a random ontology over `universe`."
  (gen/let [n    (gen/choose 1 5)
            init (gen/set (gen/elements universe))]
    (let [ids (mapv #(keyword "s" (str %)) (range n))]
      (gen/let [rows (apply gen/tuple
                            (for [i (range n)]
                              (gen/let [deps (if (zero? i)
                                               (gen/return #{})
                                               (gen/set (gen/elements (subvec ids 0 i))))
                                        req  (gen/set (gen/elements universe))
                                        prov (gen/set (gen/elements universe))
                                        del  (gen/set (gen/elements universe))]
                                {:id (ids i) :depends-on (vec deps)
                                 :requires req :provides prov :deletes del})))]
        {:init       init
         :steps      (mapv (fn [row] {:id (:id row) :depends-on (:depends-on row) :verb (:id row)}) rows)
         :verb-index (into {} (map (fn [row] [(:id row) (select-keys row [:requires :provides :deletes])])) rows)}))))

(defn- oracle-sound?
  "Independent fact-simulation executor: repeatedly execute the wave of all
   currently-runnable steps (deps done), checking each step's :requires against
   the state BEFORE the wave, then apply the wave's provides then deletes."
  [steps init verb-index]
  (let [id-set (set (map :id steps))
        onto   (fn [s] (verb-index (:id s)))]
    (loop [remaining steps, executed #{}, state (set init)]
      (if (empty? remaining)
        true
        (let [ready (filter (fn [s] (every? executed (filter id-set (:depends-on s)))) remaining)]
          (cond
            (empty? ready) false ;; cycle (unreachable for generated acyclic plans)
            (some (fn [s] (not (set/subset? (set (:requires (onto s))) state))) ready) false
            :else
            (let [prov (reduce into #{} (map #(set (:provides (onto %))) ready))
                  del  (reduce into #{} (map #(set (:deletes (onto %))) ready))]
              (recur (remove (set ready) remaining)
                     (into executed (map :id ready))
                     (set/difference (set/union state prov) del)))))))))

(defspec checker-agrees-with-fact-simulation 300
  (prop/for-all [{:keys [steps init verb-index]} gen-plan]
    (= (r/ok? (sound/check-soundness steps init verb-index))
       (oracle-sound? steps init verb-index))))

;;; ===========================================================================
;;; Wiring — opt-in :check-soundness? on frontend.plan/validate-plan*
;;; ===========================================================================

(deftest validate-plan-soundness-optin
  (testing "sound plan passes the opt-in soundness fold"
    (is (:valid? (plan/validate-plan*
                  {:steps [{:id :a :verb :v/scan}
                           {:id :b :depends-on [:a] :verb :v/test}]}
                  {:check-soundness? true :verb-index vi :init #{}}))))
  (testing "unsound plan flips :valid? and records a soundness error"
    (let [v (plan/validate-plan*
             {:steps [{:id :a :verb :v/scan}
                      {:id :b :verb :v/test}]}
             {:check-soundness? true :verb-index vi :init #{}})]
      (is (not (:valid? v)))
      (is (some #(re-find #"unsound" (:message %)) (:errors v)))))
  (testing "opaque :reject surfaces through the validate path"
    (let [v (plan/validate-plan*
             {:steps [{:id :a :verb :v/opaque}]}
             {:check-soundness? true :verb-index vi :init #{} :opaque :reject})]
      (is (not (:valid? v)))
      (is (some #(re-find #"opaque" (:message %)) (:errors v)))))
  (testing "1-arity structural contract is unchanged (no soundness check)"
    (is (:valid? (plan/validate-plan* {:steps [{:id :a :verb :v/test}]}))))
  (testing "structural failure short-circuits before the soundness fold"
    (is (not (:valid? (plan/validate-plan*
                       {:steps [{:id :a} {:id :a}]}
                       {:check-soundness? true :verb-index vi :init #{}}))))))
