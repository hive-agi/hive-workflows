(ns hive-workflows.mcp-memory-id-test
  "register reads the memory id out of the host's JSON answer. The host's
   memory add is stood in for by a var interned under its real name for the
   length of one test, then the namespace is removed again, so the other
   tests still see no host."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-workflows.mcp :as wmcp]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private host-ns 'hive-mcp.tools.memory.crud)

(defn- with-host-add
  "Run `f` while hive-mcp.tools.memory.crud/handle-add answers `text`."
  [text f]
  (let [created? (nil? (find-ns host-ns))]
    (try
      (intern (create-ns host-ns) 'handle-add (fn [_] {:type "text" :text text}))
      (f)
      (finally
        (when created? (remove-ns host-ns))))))

(defn- named [id]
  {:wf/op :wf.op/call :wf/args {:verb :method/saa} :wf/children [] :wf/id []
   :wf/meta {:id id :title (str id)}})

(defn- memory-id-for [text]
  (let [wid (str "mem-id-wf-" (System/nanoTime))]
    (with-host-add text
      #(let [r (wmcp/register (named (keyword wid)) {:workflow-id wid})]
         (is (result/ok? r))
         (get-in r [:ok :memory-id])))))

(deftest memory-id-from-compact-json
  (is (= "20261207-abc" (memory-id-for (json/write-str {:id "20261207-abc" :status "ok"})))))

(deftest memory-id-with-space-after-the-colon
  (is (= "20261207-abc" (memory-id-for "{\"id\": \"20261207-abc\", \"status\": \"ok\"}"))))

(deftest memory-id-holding-an-escaped-quote
  (is (= "a\"b" (memory-id-for (json/write-str {:id "a\"b" :status "ok"})))))

(deftest memory-id-is-the-top-level-key
  (testing "an id inside a nested object that comes first is not the entry id"
    (is (= "top" (memory-id-for "{\"kg\":{\"id\":\"edge-1\"},\"id\":\"top\"}")))))

(deftest memory-id-nil-on-text-that-is-not-json
  (is (nil? (memory-id-for "Invalid memory type"))))
