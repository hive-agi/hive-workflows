(ns hive-workflows.vocab-argv-test
  "argv-schema enforcement (HWF2-M9): a verb's malli :schema is checked when it
   registers (it must be a schema) and when it dispatches (args must conform,
   else the handler never runs)."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as result]
            [hive-contracts.workflow.ports :as ports]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-workflows.vocab :as vocab]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- cleanup! [f] (vocab/reset-catalog!) (f) (vocab/reset-catalog!))
(use-fixtures :each cleanup!)

(def ^:private args-schema [:map [:n :int]])

(defn classify-args
  "Subject: the error category args-violation answers for `args` under
   `args-schema`, or :ok when it admits them."
  [args]
  (if-let [e (vocab/args-violation :test/verb args-schema args)]
    (:error e)
    :ok))

(def args-cases
  {:conforming   {:n 1}
   :extra-key    {:n 1 :m 2}
   :wrong-type   {:n "1"}
   :missing-key  {}
   :not-a-map    [1 2]
   :nil-args     nil})

(defn- mutant-never-checks [_args] :ok)

(defn- mutant-only-map-check [args]
  (if (map? args) :ok :vocab/invalid-args))

(deftrifecta verb-args-enforcement
  hive-workflows.vocab-argv-test/classify-args
  {:golden-path "test/hive_workflows/golden/vocab_argv.edn"
   :cases args-cases
   :gen (gen/one-of [(gen/fmap (fn [n] {:n n}) gen/small-integer)
                     (gen/fmap (fn [s] {:n s}) gen/string-alphanumeric)
                     (gen/return {})
                     (gen/return nil)])
   :pred #{:ok :vocab/invalid-args}
   :num-tests 100
   :mutations [["never-checks" mutant-never-checks]
               ["only-map-check" mutant-only-map-check]]})

(deftest dispatch-refuses-nonconforming-args-without-running-handler
  (let [calls (atom 0)
        spec  (vocab/verb-spec {:id :test/argv :tags #{:fx} :schema args-schema
                                :handler (fn [_ctx args] (swap! calls inc) (:n args))})]
    (testing "conforming args reach the handler"
      (is (= 7 (ports/handle-effect spec {} {:n 7})))
      (is (= 1 @calls)))
    (testing "nonconforming args are refused before the handler"
      (let [r (ports/handle-effect spec {} {:n "x"})]
        (is (result/err? r))
        (is (= :vocab/invalid-args (:error r)))
        (is (= 1 @calls))))
    (testing "no schema means unchecked"
      (let [open (vocab/verb-spec {:id :test/open :tags #{:fx} :handler (fn [_ a] a)})]
        (is (= "anything" (ports/handle-effect open {} "anything")))))))

(deftest register-refuses-an-invalid-schema-before-routing
  (let [r (vocab/register-verb! {:id :test/bad-schema :tags #{:fx}
                                 :schema [:not-a-real-malli-type]})]
    (is (result/err? r))
    (is (= :vocab/invalid-schema (:error r)))
    (is (nil? (vocab/lookup :test/bad-schema)) "nothing reached the catalog"))
  (is (result/ok? (vocab/register-verb! {:id :test/good-schema :tags #{:fx}
                                         :schema args-schema})))
  (is (= args-schema (ports/argv-schema (vocab/lookup :test/good-schema)))))
