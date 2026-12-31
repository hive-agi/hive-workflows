(ns hive-workflows.saa-addon-test
  "Contract suite for the `hive.workflows.saa` IAddon: the saa hook data it
   publishes, the variant guard for hosts without the Act ports, and the
   initialize!/hooks/shutdown! lifecycle over an injected :tools/invoke port."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-addon.protocol :as proto]
            [hive-workflows.saa-addon :as saa-addon]
            [hive-workflows.saa-host-double :as host]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def full-variants
  #{:saa/phase-provider :saa/scorer :saa/planner :saa/tool-intent
    :saa/plan-store :saa/dispatch-mode})

(def pre-act-variants
  #{:saa/phase-provider :saa/scorer :saa/planner :saa/tool-intent})

(defn- forge-ready-host []
  (host/recording-host
   (host/scripted {["memory" "add"]                      (host/json-response {:id "m1"})
                   ["project" "kanban plan-to-kanban"]  (host/json-response {:success true :task-ids ["t1"] :edge-count 1})
                   ["project" "workflow forge survey"] (host/json-response {:selection-status "ready"})
                   ["project" "workflow forge strike"] (host/json-response {:queued true})})))

(def plan {:title "p" :steps [{:id "s1" :title "one"}]})

;; =============================================================================
;; act-hooks: pure hook data
;; =============================================================================

(deftest act-hooks-empty-without-invoke-port
  (is (= {} (saa-addon/act-hooks nil full-variants)))
  (is (= {} (saa-addon/act-hooks {} full-variants)))
  (is (= {} (saa-addon/act-hooks {:tools/invoke "not-a-fn"} full-variants)))
  (is (= :no-tools-invoke-port (saa-addon/readiness {} full-variants))))

(deftest act-hooks-empty-on-host-without-act-variants
  (let [ports {:tools/invoke (:invoke (forge-ready-host))}]
    (is (= {} (saa-addon/act-hooks ports pre-act-variants)))
    (is (= {} (saa-addon/act-hooks ports (disj full-variants :saa/dispatch-mode))))
    (is (= {} (saa-addon/act-hooks ports nil)))
    (is (= :host-lacks-act-ports (saa-addon/readiness ports pre-act-variants)))))

(deftest act-hooks-publish-one-entry-per-act-port
  (let [h     (forge-ready-host)
        hooks (saa-addon/act-hooks {:tools/invoke (:invoke h)} full-variants)
        [store-entry]    (:saa/plan-store hooks)
        [dispatch-entry] (:saa/dispatch-mode hooks)]
    (is (= #{:saa/plan-store :saa/dispatch-mode} (set (keys hooks))))
    (is (every? #(= 1 (count %)) (vals hooks)))
    (is (= {:adt/type :SaaRegistryEntry :adt/variant :saa/plan-store :owner :hive.workflows.saa}
           (dissoc store-entry :store)))
    (is (= {:adt/type :SaaRegistryEntry :adt/variant :saa/dispatch-mode :owner :hive.workflows.saa :mode :forge}
           (dissoc dispatch-entry :dispatch)))
    (is (ifn? (:store store-entry)))
    (is (ifn? (:dispatch dispatch-entry)))

    (testing "the published fns run over the injected port"
      (is (= {:memory-id "m1" :kanban-ids ["t1"] :kg-edges 1}
             ((:store store-entry) plan "a" "/p")))
      (is (= {:wave-id "r1" :status :queued}
             (let [out ((:dispatch dispatch-entry) plan "a" {:run-id "r1" :plan-memory-id "m1" :directory "/p"})]
               {:wave-id (:wave-id out) :status (get-in out [:result :status])})))
      (is (= [["memory" "add"] ["project" "kanban plan-to-kanban"]
              ["project" "workflow forge survey"] ["project" "workflow forge strike"]]
             (host/commands h))))))

(deftest act-hook-entries-conform-to-host-constructor
  (let [ctor  (try (requiring-resolve 'hive-mcp.saa.types/saa-registry-entry) (catch Exception _ nil))
        pred  (try (requiring-resolve 'hive-mcp.saa.types/saa-registry-entry?) (catch Exception _ nil))
        hooks (saa-addon/act-hooks {:tools/invoke (fn [_ _] nil)} full-variants)]
    (if (and ctor pred (every? (or (saa-addon/host-act-variants) #{}) saa-addon/act-variants))
      (testing "each entry equals what the host constructor builds from the same fields"
        (doseq [[k [entry]] hooks]
          (is (pred entry))
          (is (= entry (ctor k (dissoc entry :adt/type :adt/variant))))))
      (testing "host absent: entries carry the ADT tag and variant as data"
        (doseq [[k [entry]] hooks]
          (is (= :SaaRegistryEntry (:adt/type entry)))
          (is (= k (:adt/variant entry))))))))

;; =============================================================================
;; IAddon lifecycle
;; =============================================================================

(deftest addon-lifecycle-publishes-hooks-only-while-ported
  (let [h     (forge-ready-host)
        addon (saa-addon/make-addon (constantly full-variants))]
    (is (satisfies? proto/IAddon addon))
    (is (= "hive.workflows.saa" (proto/addon-id addon) saa-addon/addon-id))
    (is (= {} (proto/hooks addon)) "no hooks before initialize!")
    (is (= {:status :down :details {:reason :no-tools-invoke-port}} (proto/health addon)))

    (is (:success? (proto/initialize! addon {:runtime/ports {:tools/invoke (:invoke h)}})))
    (let [hooks (proto/hooks addon)]
      (is (= #{:saa/plan-store :saa/dispatch-mode} (set (keys hooks))))
      (is (= :queued (get-in ((-> hooks :saa/dispatch-mode first :dispatch)
                              plan "a" {:plan-memory-id "m1" :directory "/p"})
                             [:result :status])))
      (is (= [["project" "workflow forge survey"] ["project" "workflow forge strike"]] (host/commands h))))
    (is (= :ok (:status (proto/health addon))))

    (proto/shutdown! addon)
    (is (= {} (proto/hooks addon)) "no hooks after shutdown!")
    (is (= :down (:status (proto/health addon))))))

(deftest addon-stays-inert-on-host-without-act-ports
  (let [addon (saa-addon/make-addon (constantly pre-act-variants))]
    (is (:success? (proto/initialize! addon {:runtime/ports {:tools/invoke (fn [_ _] nil)}})))
    (is (= {} (proto/hooks addon)))
    (is (= {:status :down :details {:reason :host-lacks-act-ports}} (proto/health addon)))))

(deftest addon-instances-do-not-share-ports
  (let [a (saa-addon/make-addon (constantly full-variants))
        b (saa-addon/make-addon (constantly full-variants))]
    (proto/initialize! a {:runtime/ports {:tools/invoke (fn [_ _] nil)}})
    (is (seq (proto/hooks a)))
    (is (= {} (proto/hooks b)))))

(deftest host-variant-guard-follows-the-classpath
  (let [types-present? (some? (io/resource "hive_mcp/saa/types.clj"))
        addon          (saa-addon/addon-ctor {})]
    (proto/initialize! addon {:runtime/ports {:tools/invoke (fn [_ _] nil)}})
    (if types-present?
      (testing "host present: the resolved variants decide"
        (is (= (every? (or (saa-addon/host-act-variants) #{}) saa-addon/act-variants)
               (= #{:saa/plan-store :saa/dispatch-mode} (set (keys (proto/hooks addon)))))))
      (testing "host absent: no variants resolve and the addon publishes nothing"
        (is (nil? (saa-addon/host-act-variants)))
        (is (= {} (proto/hooks addon)))))))

;; =============================================================================
;; JSON reader and manifest
;; =============================================================================

(deftest read-json-keywordizes-keys
  (is (= {:selection-status "ready" :quenched? true}
         (saa-addon/read-json "{\"selection-status\":\"ready\",\"quenched?\":true}"))))

(deftest manifest-names-this-addon
  (let [m (some-> (io/resource "META-INF/hive-addons/hive-workflows-saa.edn") slurp edn/read-string)]
    (is (= saa-addon/addon-id (:addon/id m)))
    (is (= "hive-workflows.saa-addon" (:addon/init-ns m)))
    (is (= "addon-ctor" (:addon/init-fn m)))
    (is (ifn? (requiring-resolve (symbol (:addon/init-ns m) (:addon/init-fn m)))))))
