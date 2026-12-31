(ns hive-workflows.resource-addon-test
  "Hermetic MCP resource contribution and its live facade integration."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-addon.protocol :as addon]
            [hive-dsl.result :as result]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-workflows.resource-addon :as resources]))

(defn stub-ports [wid]
  {:list-workflows (fn [_] {:workflows [{:workflow-id wid}]})
   :get-workflow (fn [id] (when (= id wid)
                            (result/ok {:ast {:wf/op :wf.op/call}})))
   :describe-vocabulary (fn
                          ([] {:verbs [{:id :demo/scan}]})
                          ([verb] (when (= verb "demo/scan")
                                    {:id :demo/scan :doc "scan"})))})

(defn project-resources [wid]
  (vec (resources/resource-descriptors (stub-ports wid))))

(deftrifecta workflow-resource-projection
  #'project-resources
  {:golden-path "test/golden/resource-addon.edn"
   :cases {:one "one" :two "two"}
   :xf (fn [descs] (mapv #(select-keys % [:uri :name :mimeType]) descs))
   :gen (gen/elements ["one" "two" "three"])
   :pred (fn [descs] (and (= 2 (count descs))
                          (every? #(and (string? (:uri %)) (ifn? (:handler %))) descs)))
   :mutations [["no-verbs" (fn [wid]
                             [{:uri (str "workflow://" wid)
                               :name wid :handler identity}])]]
   :assert (fn []
             (let [[workflow verb] (project-resources "one")
                   instance (resources/addon-ctor {:resource-ports (stub-ports "one")})
                   accessor (try (requiring-resolve 'hive-addon.resources/resources)
                                 (catch java.io.FileNotFoundException _ nil))]
               (is (= "workflow://one" (:uri workflow)))
               (is (= {:wf/op :wf.op/call} (edn/read-string ((:handler workflow) (:uri workflow)))))
               (is (= "verb://demo/scan" (:uri verb)))
               (is (= :demo/scan (:id (edn/read-string ((:handler verb) (:uri verb))))))
               (is (= (if accessor #{:resources} #{}) (addon/capabilities instance)))
               (if accessor
                 (let [descs (accessor instance)
                       reader (requiring-resolve 'hive-addon.resources/read-resource)
                       uris (set (map :uri descs))]
                   (is (contains? uris "workflow://one"))
                   (is (contains? uris "verb://demo/scan"))
                   (is (= {:wf/op :wf.op/call}
                          (edn/read-string (reader instance "workflow://one"))))
                   (is (nil? (reader instance "workflow://missing"))))
                 (is (nil? accessor)))))})
