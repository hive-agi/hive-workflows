(ns hive-workflows.strategy-registry
  "Port onto the method strategy registry: the host's, or the one bound to
   `*registry*`. The only place the host registry's names are spelled."
  (:require [hive-dsl.result :as result :refer [rescue]]
            [hive-spi.workflow.strategy :as strategy]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:dynamic *registry*
  "The registry read for method strategies, as
     {:lookup      (fn [method] entry-or-nil)   entry = {:strategy :owner ...}
      :all-methods (fn [] method-keys)}
   nil reads the host's (hive-mcp.workflows.strategy-registry), when present."
  nil)

(def default-method
  "The registry key whose strategy answers a method nobody registered."
  :wf/default)

(defn- host [sym] (rescue nil (requiring-resolve sym)))

(defn present?
  "True when a registry is bound or the host's is on the classpath."
  []
  (boolean (or *registry* (host 'hive-mcp.workflows.strategy-registry/lookup))))

(defn lookup
  "The registry's entry for `method`, or nil when unregistered or no registry
   is present. Never a default."
  [method]
  (rescue nil
    (when-let [f (or (:lookup *registry*)
                     (host 'hive-mcp.workflows.strategy-registry/lookup))]
      (f method))))

(defn all-methods
  "The set of method keys the registry holds, or #{} when none is present."
  []
  (or (rescue nil
        (when-let [f (or (:all-methods *registry*)
                         (host 'hive-mcp.workflows.strategy-registry/all-methods))]
          (set (f))))
      #{}))

(defrecord NoStrategy []
  strategy/IDispatchStrategy
  (dispatch [_ plan _opts]
    (result/err :wf/no-strategy {:plan-id (:id plan) :method (:method plan)})))

(defn strategy-or-default
  "The IDispatchStrategy that dispatches `method`: its own entry's, else the
   `default-method` entry's, else one that answers :wf/no-strategy. nil when no
   registry is present. A bound registry is read through `lookup`; the host's
   answers through its own defaulting resolver."
  [method]
  (if *registry*
    (or (:strategy (lookup method))
        (:strategy (lookup default-method))
        (->NoStrategy))
    (when-let [f (host 'hive-mcp.workflows.strategy-registry/lookup-strategy-or-default)]
      (f method))))
