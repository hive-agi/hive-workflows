(ns hive-workflows.saa-host-double
  "Test double for the host :tools/invoke port used by the SAA Act compositions.

   Responses are built the way the host builds them (hive-mcp.tools.core
   mcp-json / mcp-error), and a tool outside the host catalog throws the way
   hive-mcp.addons.runtime-ports/invoke-registered-tool! throws. The conformance
   tests in saa-act-test compare both against the host whenever it resolves."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn json-response
  "A successful host response carrying `data` as JSON text."
  [data]
  {:type "text" :text (json/write-str data)})

(defn error-response
  "An error host response carrying `message`."
  [message]
  {:type "text" :text message :isError true})

(defn content-response
  "A successful response in the {:content [{:type :text}]} envelope."
  [data]
  {:content [{:type "text" :text (json/write-str data)}]})

(defn read-json
  "JSON text -> value with keyword keys."
  [text]
  (json/read-str text :key-fn keyword))

(defn scripted
  "A respond fn answering [tool (:command args)] from `script`. A script value
   that is a Throwable is thrown instead of answered; any unscripted call
   answers an error response naming it."
  [script]
  (fn [tool args]
    (let [v (get script [tool (:command args)]
                 (error-response (str "unscripted " tool " " (:command args))))]
      (if (instance? Throwable v)
        (throw v)
        v))))

(def host-tool-names
  "Tool names the host :tools/invoke catalog carries without addon tools: the
   names hive-mcp.tools.registry/get-advertised-tools answered on 2026-09-13."
  #{"code" "emacs" "fs" "git" "hot" "memory" "migrate_kanban" "multi" "preset"
    "project" "swarm" "web"})

(defn unavailable
  "The ex-info the host :tools/invoke port throws for a tool it does not carry."
  []
  (ex-info "Host tool unavailable." {:error :addon/tool-unavailable}))

(defn recording-host
  "{:calls atom :invoke (fn [tool args])}: invoke records [tool args] into
   :calls, throws (unavailable) for a tool outside `tool-names` (default
   host-tool-names) the way the host port does, else answers (respond tool args)."
  ([respond] (recording-host host-tool-names respond))
  ([tool-names respond]
   (let [calls (atom [])]
     {:calls  calls
      :invoke (fn [tool args]
                (swap! calls conj [tool args])
                (when-not (contains? tool-names tool)
                  (throw (unavailable)))
                (respond tool args))})))

(defn ports
  "The saa-act ports map over a recording host."
  [host]
  {:invoke (:invoke host) :read-json read-json})

(defn commands
  "[[tool command] ...] for every recorded call."
  [host]
  (mapv (fn [[tool args]] [tool (:command args)]) @(:calls host)))

(defn edn-block
  "The value read from the first fenced EDN block of `content`, or nil."
  [content]
  (some->> content (re-find #"(?s)```edn\n(.*)\n```") second edn/read-string))
