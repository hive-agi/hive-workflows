(ns hive-workflows.run-store
  "Run-state stores behind the hive-spi IWorkflowPersistence port.

   The engine never names a storage technology: it holds an
   IWorkflowPersistence and calls save-state / load-state / list-workflows.
   Two adapters live here:
     - in-memory-run-store: an atom; the default seat, not durable.
     - edn-dir-run-store:   one EDN file per run under a directory; durable
                            across a process restart, no database dependency.
   A host with its own durable backend supplies any other IWorkflowPersistence.

   A state whose value does not survive an EDN round-trip is saved without its
   :context and flagged :context-dropped? true, so one unprintable env value
   never loses the run's status."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [hive-dsl.result :refer [rescue]]
            [hive-spi.workflow.engine :as eng])
  (:import (java.net URLEncoder)
           (java.nio.file Files StandardCopyOption CopyOption)))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- select-rows
  "Filter run states by :status (one keyword or a set) and cap by :limit,
   ordered by workflow-id so the listing is stable."
  [states {:keys [status limit]}]
  (let [want (cond (nil? status) nil (set? status) status :else #{status})
        rows (->> states
                  (filter (fn [s] (or (nil? want) (contains? want (:status s)))))
                  (sort-by (comp str :workflow-id)))]
    (vec (if limit (take limit rows) rows))))

;;; ===========================================================================
;;; In-memory
;;; ===========================================================================

(defprotocol IRunDeletion
  "Removing a persisted run, which IWorkflowPersistence does not cover. A store
   without it is never pruned."
  (delete-state [this workflow-id]
    "Remove run `workflow-id`. Returns true when it is gone afterwards."))

(defrecord InMemoryRunStore [state]
  IRunDeletion
  (delete-state [_ workflow-id]
    (swap! state dissoc workflow-id)
    true)
  eng/IWorkflowPersistence
  (save-state [_ workflow-id st]
    (swap! state assoc workflow-id st)
    {:saved? true :workflow-id workflow-id})
  (load-state [_ workflow-id]
    (get @state workflow-id))
  (list-workflows [_ opts]
    (select-rows (vals @state) opts)))

(defn in-memory-run-store
  "A non-durable IWorkflowPersistence. Pass a shared atom to model two engine
   instances over one backing store."
  ([] (in-memory-run-store (atom {})))
  ([state-atom] (->InMemoryRunStore state-atom)))

;;; ===========================================================================
;;; EDN directory
;;; ===========================================================================

(def ^:private suffix ".edn")

(defn- file-of [dir workflow-id]
  (io/file dir (str (URLEncoder/encode (str workflow-id) "UTF-8") suffix)))

(defn- reads-back? [s] (some? (rescue nil (edn/read-string s))))

(defn- edn-text
  "EDN text for `st`, or for `st` minus :context when the full state does not
   read back. nil when neither does."
  [st]
  (let [full (rescue nil (pr-str st))]
    (if (and full (reads-back? full))
      full
      (let [lean (rescue nil (pr-str (-> st (dissoc :context) (assoc :context-dropped? true))))]
        (when (and lean (reads-back? lean)) lean)))))

(defn- write-atomically!
  "Write `text` to `f` through a sibling temp file and an atomic move, so a
   process killed mid-write leaves the previous state, never a torn file."
  [^java.io.File f ^String text]
  (let [tmp (io/file (.getParentFile f) (str "." (.getName f) ".tmp"))]
    (spit tmp text)
    (Files/move (.toPath tmp) (.toPath f)
                (into-array CopyOption [StandardCopyOption/REPLACE_EXISTING
                                        StandardCopyOption/ATOMIC_MOVE]))))

(defn- read-run-file [^java.io.File f]
  (rescue nil (edn/read-string (slurp f))))

(defn- run-file? [^java.io.File f]
  (and (.isFile f)
       (.endsWith (.getName f) suffix)
       (not (.startsWith (.getName f) "."))))

(defrecord EdnDirRunStore [dir]
  IRunDeletion
  (delete-state [_ workflow-id]
    (let [f (file-of dir workflow-id)]
      (or (not (.exists f)) (.delete f))))
  eng/IWorkflowPersistence
  (save-state [_ workflow-id st]
    (if-let [text (edn-text st)]
      (if (rescue nil (do (.mkdirs (io/file dir))
                          (write-atomically! (file-of dir workflow-id) text)
                          true))
        {:saved? true :workflow-id workflow-id}
        {:saved? false :workflow-id workflow-id :error :run-store/write-failed})
      {:saved? false :workflow-id workflow-id :error :run-store/unprintable}))
  (load-state [_ workflow-id]
    (let [f (file-of dir workflow-id)]
      (when (.isFile f) (read-run-file f))))
  (list-workflows [_ opts]
    (select-rows (keep read-run-file (filter run-file? (.listFiles (io/file dir))))
                 opts)))

(defn edn-dir-run-store
  "A durable IWorkflowPersistence keeping one EDN file per run under `dir`.
   The directory is created on first write."
  [dir]
  (->EdnDirRunStore (str dir)))
