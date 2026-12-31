(ns hive-workflows.progress-config-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-di.schema :as di-schema]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-workflows.progress-config :as config]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn choose [[operator environment]]
  (config/transport-kind operator environment))

(def transport-cases
  {:default [nil nil]
   :operator [:fanout :ws]
   :operator-string ["NATS" :ws]
   :environment [nil "WS"]
   :invalid-operator [:bogus :nats]
   :invalid-environment [nil :bogus]})

(defn- mutant-env-first [[operator environment]]
  (or (when (#{:auto :ws :nats :fanout} environment) environment)
      (when (#{:auto :ws :nats :fanout} operator) operator)
      :auto))

(defn- mutant-unchecked [[operator _environment]]
  (or operator :auto))

(deftrifecta progress-transport-preference
  hive-workflows.progress-config-test/choose
  {:golden-path "test/hive_workflows/golden/progress_transport.edn"
   :cases transport-cases
   :gen (gen/tuple (gen/elements [nil :auto :ws :nats :fanout :bogus "WS" "bad"])
                   (gen/elements [nil :auto :ws :nats :fanout :bogus "NATS" "bad"]))
   :pred #(#{:auto :ws :nats :fanout} %)
   :num-tests 100
   :mutations [["env-first" mutant-env-first]
               ["unchecked-operator" mutant-unchecked]]})

(deftest progress-config-contract
  (is (= "HIVE_PROGRESS_TRANSPORT" (get-in config/ProgressConfig-fields [:transport :env-var])))
  (is (= #{:auto :ws :nats :fanout}
         (get-in config/ProgressConfig-fields [:transport :allowed])))
  (is (= :auto (:transport (:ok (config/resolve-ProgressConfig {} {:env-fn (constantly nil)})))))
  (is (= :ws (:transport (:ok (config/resolve-ProgressConfig {} {:env-fn (constantly "ws")})))))
  (is (r/err? (config/resolve-ProgressConfig {} {:env-fn (constantly "invalid")})))
  (is (m/validate config/ProgressConfig-schema {:transport :nats}))
  (is (not (m/validate config/ProgressConfig-schema {:transport :invalid})))
  (is (r/ok? (di-schema/validate-resolved config/ProgressConfig-schema {:transport :auto})))
  (is (r/err? (di-schema/validate-resolved config/ProgressConfig-schema {:transport :invalid}))))
