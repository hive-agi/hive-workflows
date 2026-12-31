(ns hive-workflows.progress-config
  "Typed, discoverable progress transport preference. An invalid config.edn
   value falls back to the environment, then :auto. This module does not read
   host configuration: callers inject the operator value and environment value."
  (:require [clojure.string :as str]
            [hive-di.core :refer [defconfig env]]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defconfig ProgressConfig
  :transport (env "HIVE_PROGRESS_TRANSPORT"
                  :default :auto
                  :type :enum
                  :allowed #{:auto :ws :nats :fanout}
                  :doc "Progress transport preference. :auto picks NATS when connected, otherwise WebSocket; :ws, :nats and :fanout degrade when unavailable. config.edn [:progress :transport] takes precedence over HIVE_PROGRESS_TRANSPORT."))

;; hive-di's generated :enum schema currently checks only :keyword; narrow it
;; here so the published schema also rejects keywords outside the allowed set.
(def ProgressConfig-schema
  "Malli schema for the operator's resolved progress transport preference."
  [:map {:closed true}
   [:transport (into [:enum] (sort (get-in ProgressConfig-fields [:transport :allowed])))]] )

(defn transport-kind
  "Choose a validated transport keyword from operator config, environment,
   then :auto. Accepts strings or keywords; invalid values do not shadow the
   lower-priority source. Both inputs are injected (no host state in this fn)."
  [operator-value environment-value]
  (or (some (fn [value]
              (let [kind (when (or (keyword? value) (string? value))
                           (-> value name str/lower-case keyword))]
                (when (m/validate ProgressConfig-schema {:transport kind})
                  kind)))
            [operator-value environment-value])
      :auto))
