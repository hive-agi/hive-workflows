(ns hive-workflows.run-persistence-test
  "A workflow run must outlive the engine instance that started it. A restart
   is modelled as two CombinatorWorkflowEngine instances over one run store:
   the second shares nothing with the first except what went through the
   hive-spi IWorkflowPersistence port."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-spi.workflow.engine :as spi]
            [hive-workflows.engine :as engine]
            [hive-workflows.ir :as ir]
            [hive-workflows.run-store :as run-store]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; Stub store: the port and nothing else. Every row is forced through an EDN
;;; round-trip, as any durable backend would, so a state that only survives
;;; in-process (a live atom, a fn) cannot pass for persisted.
;;; ===========================================================================

(defrecord StubRunStore [rows]
  spi/IWorkflowPersistence
  (save-state [_ wid st]
    (swap! rows assoc wid (pr-str st))
    {:saved? true :workflow-id wid})
  (load-state [_ wid]
    (some-> (get @rows wid) edn/read-string))
  (list-workflows [_ {:keys [status]}]
    (vec (cond->> (map edn/read-string (vals @rows))
           status (filter #(= status (:status %)))))))

(defn- stub-store [] (->StubRunStore (atom {})))

(def ^:private sample-plan
  {:id :demo :title "demo" :default-method :dag-wave
   :steps [{:id :a} {:id :b :depends-on [:a]} {:id :c :depends-on [:a]}]})

(defn- ok-dispatch [_verb args _ctx] (result/ok {:ran (:step/id args)}))

(defn- boot
  "A fresh engine instance over `store`, recovered the way a host boots it."
  [store]
  (let [e (engine/combinator-engine)]
    [e (engine/attach-run-store! e store)]))

;;; ===========================================================================
;;; Survival across two instances
;;; ===========================================================================

(deftest the-engine-is-a-persistent-engine
  (testing "the host reports :persistence? from spi/persistent-engine?"
    (is (spi/persistent-engine? (engine/combinator-engine)))))

(deftest a-completed-run-survives-a-restart
  (let [store  (stub-store)
        [e1 _] (boot store)
        w      (spi/load-workflow e1 nil {:plan sample-plan})
        wid    (:workflow-id w)
        res    (spi/execute-workflow e1 w {:dispatch-method ok-dispatch})
        [e2 _] (boot store)]
    (is (:success? res))
    (testing "the second instance never ran it, and still reports it"
      (is (empty? @(:runs e2)))
      (let [st (spi/get-status e2 wid)]
        (is (= :completed (:status st)))
        (is (= 3 (:steps-total st)))
        (is (true? (:ok? st)))))
    (testing "and lists it through the port"
      (is (= [wid] (mapv :workflow-id (spi/list-workflows e2 {:status :completed})))))))

(deftest a-stepped-run-resumes-with-its-context-after-a-restart
  (let [store  (stub-store)
        [e1 _] (boot store)
        w      (spi/load-workflow e1 nil {:plan sample-plan})
        wid    (:workflow-id w)
        _      (spi/execute-step e1 w [0 0] {:dispatch-method ok-dispatch :env {:seed 1}})
        [e2 recovered] (boot store)]
    (is (empty? (:interrupted recovered))
        "a stepped run is driven step by step by its caller; it is paused, not orphaned")
    (let [st (spi/get-status e2 wid)]
      (is (= :running (:status st)))
      (is (= 1 (:steps-completed st)))
      (is (= [0 0] (:last-step st))))
    (testing "the next step on the new instance inherits the persisted env"
      (let [r (spi/execute-step e2 w [0 0] {:dispatch-method ok-dispatch})]
        (is (:success? r))
        (is (= {:seed 1} (get-in r [:context :env])))
        (is (= 2 (:steps-completed (spi/get-status e2 wid))))))))

(deftest a-run-killed-mid-fold-reports-interrupted-not-running-forever
  (let [store  (stub-store)
        [e1 _] (boot store)
        w      {:workflow-id "wf-killed" :ast (ir/seq* {} [(ir/call* {:verb :fx/a})
                                                          (ir/call* {:verb :fx/b})])
                :steps [{:id :a} {:id :b}]}
        ;; the process dies inside :fx/a: capture the store as it was then
        snap   (atom nil)
        fx     (fn [verb _ _]
                 (when (= verb :fx/a) (reset! snap @(:rows store)))
                 (result/ok verb))
        _      (spi/execute-workflow e1 w {:dispatch-fx fx})
        dead   (->StubRunStore (atom @snap))
        [e2 recovered] (boot dead)]
    (is (= :running (:status (edn/read-string (get @snap "wf-killed"))))
        "the store held the run as :running at the moment of death")
    (is (= ["wf-killed"] (:interrupted recovered)))
    (is (= :interrupted (:status (spi/get-status e2 "wf-killed"))))
    (testing "an interrupted run is not cancellable as though it were running"
      (is (false? (:success? (spi/cancel-workflow e2 "wf-killed" {})))))))

(deftest a-persisted-run-never-carries-live-objects
  (let [store  (stub-store)
        [e1 _] (boot store)
        w      (spi/load-workflow e1 nil {:plan sample-plan})]
    (spi/execute-workflow e1 w {:dispatch-method ok-dispatch})
    (let [row (spi/load-state store (:workflow-id w))]
      (is (map? row) "the row read back as EDN")
      (is (not (contains? row :result)) "the raw eval Result holds fns and is not persisted"))))

;;; ===========================================================================
;;; The durable adapter
;;; ===========================================================================

(defn- temp-dir []
  (str (java.nio.file.Files/createTempDirectory
        "wf-runs" (make-array java.nio.file.attribute.FileAttribute 0))))

(deftest edn-dir-store-survives-two-engine-instances
  (let [dir    (temp-dir)
        [e1 _] (boot (run-store/edn-dir-run-store dir))
        w      (spi/load-workflow e1 nil {:plan sample-plan})
        _      (spi/execute-workflow e1 w {:dispatch-method ok-dispatch})
        [e2 _] (boot (run-store/edn-dir-run-store dir))]
    (is (= :completed (:status (spi/get-status e2 (:workflow-id w)))))))

(deftest edn-dir-store-keeps-status-when-context-is-unprintable
  (let [s (run-store/edn-dir-run-store (temp-dir))]
    (is (:saved? (spi/save-state s "wf/odd id" {:workflow-id "wf/odd id" :status :running
                                               :context {:env {:f (Object.)}}})))
    (let [row (spi/load-state s "wf/odd id")]
      (is (= :running (:status row)))
      (is (:context-dropped? row)))
    (is (= ["wf/odd id"] (mapv :workflow-id (spi/list-workflows s {:status :running}))))))
