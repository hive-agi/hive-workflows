(ns hive-workflows.resource-addon
  "Read-only MCP resources projected from the workflow store and live verb
   federation. The host serves these descriptors through the optional IAddon
   resources method; no host API or transport dependency lives here."
  (:require [clojure.string :as str]
            [hive-addon.protocol :as addon]
            [hive-dsl.result :as result]
            [hive-workflows.mcp :as mcp]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn resource-descriptors
  "Enumerate stored workflows and live verbs at request time, not at mount time.
   URI segments are the original ids (workflow ids are strings, verbs are
   keyword names); an exact descriptor match is required before reading.
   The zero-arity production path uses the facade; the port map permits hermetic
   testing without rebinding live stores or concrete vars."
  ([] (resource-descriptors {:list-workflows mcp/list-workflows
                             :get-workflow mcp/get-workflow
                             :describe-vocabulary mcp/describe-vocabulary}))
  ([{:keys [list-workflows get-workflow describe-vocabulary]}]
   (concat
    (for [{:keys [workflow-id]} (:workflows (list-workflows {}))
          :when (and (string? workflow-id) (not (str/blank? workflow-id)))]
      {:uri (str "workflow://" workflow-id)
       :name (str "Workflow " workflow-id)
       :mimeType "application/edn"
       :handler (fn [_] (let [r (get-workflow workflow-id)]
                          (when (result/ok? r) (pr-str (get-in r [:ok :ast])))))})
    (for [{:keys [id]} (:verbs (describe-vocabulary))
          :when (keyword? id)
          :let [verb (subs (str id) 1)]]
      {:uri (str "verb://" verb)
       :name (str "Verb " verb)
       :mimeType "application/edn"
       :handler (fn [_] (let [r (describe-vocabulary verb)]
                          (when-not (result/err? r) (pr-str r))))}))))

(defn addon-ctor
  "Construct a legacy-compatible addon; attach optional resource methods only
   when the host has the separate hive-addon.resources protocol installed."
  [config]
  (let [resource-protocol (try
                            (some-> (requiring-resolve 'hive-addon.resources/IAddonResources) deref)
                            (catch java.io.FileNotFoundException _ nil))
        ports (:resource-ports config)
        addon (reify clojure.lang.ILookup
                (valAt [_ key] (when (= key :resource-ports) ports))
                (valAt [_ key not-found] (if (= key :resource-ports) ports not-found))
                addon/IAddon
                (addon-id [_] "hive.workflows.resources")
                (addon-type [_] :native)
                (capabilities [_] (if resource-protocol #{:resources} #{}))
                (initialize! [_ _] {:success? true :errors []})
                (shutdown! [_] nil)
                (tools [_] [])
                (schema-extensions [_] [])
                (health [_] {:status :ok})
                (excluded-tools [_] #{})
                (hooks [_] {}))]
    (when resource-protocol
      (extend (class addon) resource-protocol
              {:list-resources (fn [instance]
                                 (if-let [ports (:resource-ports instance)]
                                   (resource-descriptors ports)
                                   (resource-descriptors)))
               :read-resources (fn [instance uri]
                                 (when-let [descriptor (some #(when (= uri (:uri %)) %)
                                                            (if-let [ports (:resource-ports instance)]
                                                              (resource-descriptors ports)
                                                              (resource-descriptors)))]
                                   ((:handler descriptor) uri)))}))
    addon))
