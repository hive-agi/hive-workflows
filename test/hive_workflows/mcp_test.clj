(ns hive-workflows.mcp-test
  "HWF2-M8 facade: fail-loud author, register/get/describe round-trip, method +
   vocabulary introspection, and host-engine backing flag. Hermetic — the host
   (hive-mcp) is absent under bare :test, so register's memory persistence is a
   no-op and no live store is touched."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-workflows.mcp :as wmcp]))

(defn- call-ast [verb]
  {:wf/op :wf.op/call :wf/args {:verb verb} :wf/children [] :wf/id []
   :wf/meta {}})

(defn- named [id verb]
  {:wf/op :wf.op/call :wf/args {:verb verb} :wf/children [] :wf/id []
   :wf/meta {:id id :title (str id) :tags [:hwf2 :test]}})

(deftest author-rejects-unknown-verb
  (let [r (wmcp/author (call-ast :method/does-not-exist) {})]
    (is (result/err? r))
    (is (= :author/unknown-refs (:error r)))
    (is (= [:method/does-not-exist] (:unknown-verbs r)))))

(deftest author-accepts-known-method-verb
  (let [r (wmcp/author (call-ast :method/saa) {})]
    (is (result/ok? r))
    (is (contains? (get-in r [:ok :refs :verbs]) :method/saa))))

(deftest register-get-describe-round-trip
  (let [wid (str "test-wf-" (System/nanoTime))
        reg (wmcp/register (named (keyword wid) :method/saa) {:workflow-id wid})]
    (is (result/ok? reg))
    (is (= wid (get-in reg [:ok :workflow-id])))
    (testing "get returns the stored AST"
      (let [g (wmcp/get-workflow wid)]
        (is (result/ok? g))
        (is (= :wf.op/call (get-in g [:ok :ast :wf/op])))))
    (testing "describe surfaces referenced verbs"
      (let [d (wmcp/describe-workflow wid)]
        (is (result/ok? d))
        (is (= #{:method/saa} (get-in d [:ok :verbs])))))
    (testing "describe ships the DescribeAlgebra tree — the algebra is on the
              production path, not only under test"
      (let [d (wmcp/describe-workflow wid)]
        (is (= :wf.op/call (get-in d [:ok :tree :op])))
        (is (= (get-in d [:ok :op]) (get-in d [:ok :tree :op])))
        (is (contains? (get-in d [:ok :tree]) :children))))))

(deftest describe-method-names-its-source-and-the-known-union
  (testing "with no host registry answering, a core strategy describes as :core"
    (let [d (wmcp/describe-method "saa")]
      (is (= :saa (:method d)))
      (is (= :core (:source d)))
      (is (nil? (:owner d)) "no registry entry, so no owner to report")))
  (testing "describe-all lists the union — here just the core set"
    (let [ms (:methods (wmcp/describe-method))]
      (is (= #{:saa :dag-wave :forge-belt :ling-wave} (set (map :method ms))))
      (is (every? #(= :core (:source %)) ms))))
  (testing "an unknown method is loud and reports what IS known"
    (let [e (wmcp/describe-method "nope")]
      (is (result/err? e))
      (is (= :method/unknown (:error e)))
      (is (contains? (set (:known e)) :saa)))))

(deftest describe-method-lists-all-strategies
  (let [ms (:methods (wmcp/describe-method))]
    (is (= #{:saa :dag-wave :forge-belt :ling-wave} (set (map :method ms))))
    (is (every? #(and (:id %) (:title %) (:doc %) (:tags %)) ms))))

(deftest describe-method-unknown-is-loud
  (let [r (wmcp/describe-method "nope")]
    (is (result/err? r))
    (is (= :method/unknown (:error r)))))

(deftest list-reports-host-engine-backing
  (let [e (:engine (wmcp/list-workflows {}))]
    (is (contains? e :enhanced?))
    (is (contains? e :engine-type))))

(deftest run-unknown-workflow-is-loud
  (let [r (wmcp/run (str "missing-" (System/nanoTime)) {})]
    (is (result/err? r))
    (is (= :workflow/not-found (:error r)))))
