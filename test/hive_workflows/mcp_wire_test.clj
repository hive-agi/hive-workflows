(ns hive-workflows.mcp-wire-test
  "Wire contract: the public facade must be safe to project over EDN.
   engine is a port (pinned public on purpose for the host) but must never
   be returned as a tool result; store is deliberately private, so no caller
   outside mcp.clj."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [hive-workflows.mcp :as wmcp]))

(deftest store-is-private
  (is (nil? (get (ns-publics 'hive-workflows.mcp) 'store))))

(deftest engine-is-public-port
  ;; engine is a port, pinned public on purpose so the host (hive-mcp addons
  ;; runtime ports) can resolve it in-process. Wire callers use the projections.
  (is (some? (get (ns-publics 'hive-workflows.mcp) 'engine))))

(deftest list-workflows-round-trip
  (let [v (wmcp/list-workflows {})]
    (is (= v (edn/read-string (pr-str v))))
    (is (not (re-find #"#object" (pr-str v))))))

(deftest describe-method-round-trip
  (let [v (wmcp/describe-method nil)]
    (is (= v (edn/read-string (pr-str v))))
    (is (not (re-find #"#object" (pr-str v))))))
