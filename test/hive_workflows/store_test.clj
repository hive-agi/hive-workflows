(ns hive-workflows.store-test
  "HWF2-M8 InMemoryWorkflowStore: put/get round-trip, revisions, tag-filtered
   list, idempotent delete, and describe-of-a-stored-AST."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-contracts.workflow.ports :as ports]
            [hive-workflows.ir :as ir]
            [hive-workflows.algebra.describe :as desc]
            [hive-workflows.store :as store]
            [clojure.edn :as edn]))

(defn- wf [id] (ir/seq* {} [(ir/call* {:verb :fx/log})] {:title (str id) :tags ["demo"]}))

(deftest store-satisfies-port
  (is (satisfies? ports/IWorkflowStore (store/in-memory-store))))

(deftest put-get-round-trip
  (let [s   (store/in-memory-store)
        ast (wf :w1)
        put (ports/put-workflow! s :w1 ast)]
    (is (:stored? put))
    (is (= 1 (:revision put)))
    (is (= ast (ports/get-workflow s :w1)))))

(deftest put-bumps-revision
  (let [s (store/in-memory-store)]
    (ports/put-workflow! s :w1 (wf :w1))
    (is (= 2 (:revision (ports/put-workflow! s :w1 (wf :w1)))))))

(deftest put-invalid-ast-throws
  (is (thrown? clojure.lang.ExceptionInfo
        (ports/put-workflow! (store/in-memory-store) :bad {:not "an ast"}))))

(deftest list-and-filter-by-tags
  (let [s (store/in-memory-store)]
    (ports/put-workflow! s :a (ir/seq* {} [] {:title "a" :tags ["x" "y"]}))
    (ports/put-workflow! s :b (ir/seq* {} [] {:title "b" :tags ["x"]}))
    (is (= 2 (count (ports/list-workflows s {}))))
    (is (= [:a] (mapv :workflow-id (ports/list-workflows s {:tags ["y"]}))))
    (is (= 1 (count (ports/list-workflows s {:limit 1}))))))

(deftest list-rows-are-wire-safe
  (testing "summary rows carry no host objects — mcp/list-workflows returns them
            verbatim, so an Instant would print as #object[...] and break any
            consumer that reads the tool response back"
    (let [s (store/in-memory-store)]
      (ports/put-workflow! s :a (ir/seq* {} [] {:title "a" :tags ["x"]}))
      (let [rows (ports/list-workflows s {})]
        (is (every? string? (map :updated rows)))
        (is (= rows (edn/read-string (pr-str rows))))))))

(deftest delete-is-idempotent
  (let [s (store/in-memory-store)]
    (ports/put-workflow! s :w1 (wf :w1))
    (is (:deleted? (ports/delete-workflow! s :w1)))
    (is (nil? (ports/get-workflow s :w1)))
    (is (false? (:deleted? (ports/delete-workflow! s :w1))))))

(deftest describe-of-stored-ast-round-trips
  (testing "get a stored AST and describe it (DescribeAlgebra) — structural map"
    (let [s   (store/in-memory-store)
          ast (ir/parse '(seq {} (call {:verb :fx/log}) (pure {:value 1})))]
      (ports/put-workflow! s :w1 ast)
      (let [d (desc/describe (ports/get-workflow s :w1))]
        (is (= :wf.op/seq (:op d)))
        (is (= 2 (count (:children d))))))))
