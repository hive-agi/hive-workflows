(ns hive-workflows.team.tally-trifecta-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [malli.generator :as mg]
            [hive-schemas.test :as hst]
            [hive-test.properties :refer [defprop-metamorphic]]
            [hive-workflows.team.schema :as s]
            [hive-workflows.team.tally :as tally]))

(def ^:private Member [:enum :a :b :c :d :e])

(def ^:private SmallBallot
  [:map
   [:ballot/member Member]
   [:ballot/vote s/Vote]
   [:ballot/confidence [:double {:min 0.0 :max 1.0}]]
   [:ballot/rationale [:string {:max 8}]]
   [:ballot/invalid? {:optional true} :boolean]])

(def ^:private Input
  [:map
   [:rule s/Rule]
   [:weights [:map-of Member [:double {:min 0.0 :max 10.0}]]]
   [:ballots [:vector {:max 6} SmallBallot]]])

(defn- tally-law [{:keys [ballots]} out]
  (let [lead    (:tally/leading out)
        members (set (map :ballot/member ballots))]
    (and (<= 0.0 (:tally/share out) 1.0)
         (contains? #{lead :no-decision} (:tally/outcome out))
         (or (:tally/quorum? out) (= :no-decision (:tally/outcome out)))
         (= (:tally/valid out) (count (remove :ballot/invalid? ballots)))
         (or (some? lead) (and (= :no-decision (:tally/outcome out)) (empty? (:tally/dissent out))))
         (every? members (:tally/dissent out))
         (= (:tally/dissent out) (sort (:tally/dissent out))))))

(hst/deftrifecta-from-schema tally-contract
  #'tally/tally
  {:in Input
   :out s/Tally
   :rel tally-law
   :contract true
   :num-tests 80
   :seed 0
   :n-cases 10})

(defprop-metamorphic ballot-order-does-not-change-the-tally
  tally/tally
  #(update % :ballots (comp vec reverse))
  =
  (mg/generator Input)
  {:num-tests 80})

(defn- distinct-members [input]
  (update input :ballots #(vec (vals (into {} (map (juxt :ballot/member identity)) %)))))

(defspec a-unanimous-decision-is-also-a-majority-decision 80
  (prop/for-all [input (gen/fmap distinct-members (mg/generator Input))]
    (let [u (tally/tally (assoc input :rule :unanimous))
          m (tally/tally (assoc input :rule :majority))]
      (or (= :no-decision (:tally/outcome u))
          (= (:tally/outcome u) (:tally/outcome m))))))

(defspec one-more-approval-never-unseats-a-majority-approval 80
  (prop/for-all [input (gen/fmap distinct-members (mg/generator Input))]
    (let [before (tally/tally (assoc input :rule :majority))
          after  (tally/tally (-> input
                                  (assoc :rule :majority)
                                  (update :ballots conj {:ballot/member :z :ballot/vote :approve
                                                         :ballot/confidence 1.0 :ballot/rationale ""})))]
      (or (not= :approve (:tally/outcome before))
          (= :approve (:tally/outcome after))))))

(defn- b
  ([m v] (b m v 1.0))
  ([m v c] {:ballot/member m :ballot/vote v :ballot/confidence c :ballot/rationale ""}))

(deftest rules-on-a-two-to-one-split
  (let [ballots [(b :a :approve) (b :b :approve) (b :c :reject)]
        run     #(tally/tally {:rule % :weights {} :ballots ballots})]
    (testing "majority and supermajority carry two of three"
      (is (= :approve (:tally/outcome (run :majority))))
      (is (= :approve (:tally/outcome (run :supermajority))))
      (is (= [:c] (:tally/dissent (run :majority)))))
    (testing "unanimity does not"
      (is (= :no-decision (:tally/outcome (run :unanimous))))
      (is (= :approve (:tally/leading (run :unanimous)))))))

(deftest abstentions-and-invalid-ballots-do-not-count
  (let [t (tally/tally {:rule :unanimous :weights {}
                        :ballots [(b :a :approve) (b :b :abstain)
                                  (assoc (b :c :reject) :ballot/invalid? true)]})]
    (is (= :approve (:tally/outcome t)))
    (is (= [] (:tally/dissent t)))))

(deftest a-tie-decides-nothing
  (is (= :no-decision (:tally/outcome (tally/tally {:rule :majority :weights {}
                                                     :ballots [(b :a :approve) (b :b :reject)]})))))

(deftest weighted-rule-weighs-expertise-and-confidence
  (let [ballots [(b :lawyer :reject 0.9) (b :pm :approve 0.6) (b :dev :approve 0.5)]]
    (is (= :approve (:tally/outcome (tally/tally {:rule :majority :weights {:lawyer 3.0} :ballots ballots}))))
    (is (= :reject (:tally/outcome (tally/tally {:rule :weighted :weights {:lawyer 3.0} :ballots ballots}))))))
