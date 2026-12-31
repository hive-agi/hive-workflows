(ns hive-workflows.hooks.ir
  "clj-kondo hook for the quoted workflow IR declaration."
  (:require [clj-kondo.hooks-api :as api]))

(defn defworkflow
  "Register the workflow var; its DSL body is quoted data, not executable code."
  [{:keys [node]}]
  (let [[_ name-node] (:children node)]
    {:node (api/list-node
            [(api/token-node 'def) name-node (api/token-node nil)])}))
