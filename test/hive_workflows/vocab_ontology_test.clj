(ns hive-workflows.vocab-ontology-test
  "GOAL-G1 contract tests: the VerbSpec effect ontology
   (:requires / :provides / :deletes / :cost). register-verb! validates every
   ontology fact against the Fact schema and, under strict mode, against the
   closed fact vocabulary (fail-loud :vocab/unknown-fact; opt-out via
   :strict-facts? false). The ontology round-trips through describe-verb,
   federation/list-verbs, and mcp/describe-vocabulary. An empty ontology = an
   opaque verb (back-compat). Isolated deps: the fx home is present, the four
   hive-mcp homes are absent."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as result]
            [hive-contracts.workflow.facts :as facts]
            [hive-workflows.vocab :as vocab]
            [hive-workflows.vocab.federation :as fed]
            [hive-workflows.mcp :as wmcp]))

(def ^:private probes
  [:fx/g1-opaque :fx/g1-onto :fx/g1-unknown :fx/g1-optout :fx/g1-bad :fx/g1-cost])

(defn- cleanup! []
  (vocab/reset-catalog!)
  (let [unreg (requiring-resolve 'hive.events.fx/unreg-fx)]
    (doseq [p probes] (unreg p))))

(use-fixtures :each (fn [t] (cleanup!) (t) (cleanup!)))

;; The facts these tests speak in — registered into the closed vocab. The G0 API
;; has no unregister-fact!; the process-local vocab is ephemeral test-JVM state,
;; and every id here is test-namespaced, so lingering registrations are inert.
(defn- register-demo-facts! []
  (facts/register-fact! {:id :demo.g1/scanned :doc "scan complete"})
  (facts/register-fact! {:id :demo.g1/green   :doc "tests green"}))

(defn- fx-verb [m]
  (merge {:tags [:fx] :handler (fn [_ _] (result/ok :ran))} m))

;; ---------------------------------------------------------------------------
;; Happy path: an ontology'd verb registers and round-trips through every surface
;; ---------------------------------------------------------------------------

(deftest ontology-round-trips-through-describe-surfaces
  (register-demo-facts!)
  (let [reg (vocab/register-verb!
             (fx-verb {:id       :fx/g1-onto
                       :requires #{[:demo.g1/scanned]}
                       :provides #{[:demo.g1/green]}
                       :cost     2}))]
    (is (result/ok? reg) "a known-fact ontology registers under strict default")
    (testing "describe-verb (IIntrospectable) carries the ontology"
      (let [o (:ontology (vocab/describe-verb :fx/g1-onto))]
        (is (= #{[:demo.g1/scanned]} (:requires o)))
        (is (= #{[:demo.g1/green]}   (:provides o)))
        (is (= #{}                   (:deletes o)))
        (is (= 2                     (:cost o)))))
    (testing "verb-ontology accessor IS the verb-index projection"
      (is (= {:requires #{[:demo.g1/scanned]} :provides #{[:demo.g1/green]}
              :deletes #{} :cost 2}
             (vocab/verb-ontology :fx/g1-onto))))
    (testing "federation/list-verbs row carries the ontology"
      (let [row (first (filter #(= :fx/g1-onto (:id %)) (fed/list-verbs)))]
        (is (some? row))
        (is (= #{[:demo.g1/green]} (get-in row [:ontology :provides])))))
    (testing "mcp/describe-vocabulary round-trips it (per-verb and in the listing)"
      (let [d (wmcp/describe-vocabulary "fx/g1-onto")]
        (is (= #{[:demo.g1/scanned]} (get-in d [:ontology :requires])))
        (is (= 2 (get-in d [:ontology :cost]))))
      (let [row (->> (wmcp/describe-vocabulary) :verbs
                     (filter #(= :fx/g1-onto (:id %))) first)]
        (is (= #{[:demo.g1/green]} (get-in row [:ontology :provides])))))))

;; ---------------------------------------------------------------------------
;; Back-compat: empty ontology = opaque verb (defaults, no strict tripwire)
;; ---------------------------------------------------------------------------

(deftest opaque-verb-defaults-and-registers
  (let [reg (vocab/register-verb! (fx-verb {:id :fx/g1-opaque}))]
    (is (result/ok? reg) "a verb with no ontology registers under strict default")
    (is (= {:requires #{} :provides #{} :deletes #{} :cost 1}
           (vocab/verb-ontology :fx/g1-opaque))
        "defaults: empty fact-sets and cost 1")))

;; ---------------------------------------------------------------------------
;; Fail-loud: strict vocabulary membership, Fact-schema conformance, cost
;; ---------------------------------------------------------------------------

(deftest unknown-fact-is-refused-under-strict
  (let [res (vocab/register-verb!
             (fx-verb {:id :fx/g1-unknown :provides #{[:demo.g1/never-registered]}}))]
    (is (result/err? res))
    (is (= :vocab/unknown-fact (:error res)))
    (is (= [:demo.g1/never-registered] (:unknown res))
        "the error names the unsatisfiable fact predicate")
    (is (nil? (vocab/lookup :fx/g1-unknown)) "refused before the catalog write")))

(deftest strict-facts-opt-out-allows-unknown
  (let [res (vocab/register-verb!
             (fx-verb {:id :fx/g1-optout :provides #{[:demo.g1/never-registered]}})
             {:strict-facts? false})]
    (is (result/ok? res) "bootstrap opt-out skips the vocabulary-membership check")))

(deftest malformed-fact-is-refused-even-with-strict-off
  (let [res (vocab/register-verb!
             (fx-verb {:id :fx/g1-bad :provides #{:not-a-fact}})
             {:strict-facts? false})]
    (is (result/err? res))
    (is (= :vocab/invalid-fact (:error res))
        "a non-Fact element fails the Fact-schema arm regardless of strict")))

(deftest non-positive-cost-is-refused
  (let [res (vocab/register-verb! (fx-verb {:id :fx/g1-cost :cost 0}))]
    (is (result/err? res))
    (is (= :vocab/invalid-cost (:error res)))))
