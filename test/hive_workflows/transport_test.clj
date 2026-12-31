(ns hive-workflows.transport-test
  "Contract tests for hive-workflows.transport — the IProgressTransport records
   (LSP substitutability), the NATS subject helpers, and the config-driven
   selection matrix (config > env > :auto, then degrade to Noop)."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.string :as str]
            [hive-workflows.transport :as t]))

;; ---------------------------------------------------------------------------
;; Subjects
;; ---------------------------------------------------------------------------

(deftest subjects
  (is (= "hive.v1.progress" t/subject-prefix))
  (is (= "hive.v1.progress.>" t/subject-wildcard))
  (is (= "hive.v1.progress.workflow-transition" (t/progress-subject :workflow-transition)))
  (is (= "hive.v1.progress.subagent-message" (t/progress-subject :subagent-message))))

;; ---------------------------------------------------------------------------
;; Records — protocol contract / LSP substitutability
;; ---------------------------------------------------------------------------

(deftest noop-transport-contract
  (let [n (t/->NoopTransport)]
    (is (= :noop (t/transport-id n)))
    (is (nil? (t/emit-progress! n :workflow-transition {:a 1})))
    (is (identical? n (t/open! n)))
    (is (nil? (t/close! n)))))

(deftest ws-transport-emits-through-fn
  (let [seen (atom [])
        w    (t/->WsTransport (fn [ev data] (swap! seen conj [ev data])))]
    (is (= :ws (t/transport-id w)))
    (is (identical? w (t/open! w)))
    (t/emit-progress! w :subagent-message {:x 1})
    (is (= [[:subagent-message {:x 1}]] @seen))
    (is (nil? (t/close! w)))))

(deftest nats-transport-publishes-to-subject
  (let [pubs (atom [])
        n    (t/->NatsTransport :bb
                                (fn [_bb subject payload] (swap! pubs conj [subject payload]))
                                (fn [_bb _subj _h] nil)
                                (fn [_bb _subj] nil)
                                (fn [_ev _data] nil))]
    (is (= :nats (t/transport-id n)))
    (t/emit-progress! n :workflow-transition {:run-id "r"})
    (is (= [["hive.v1.progress.workflow-transition"
             {:run-id "r" :progress-event "workflow-transition"}]]
           @pubs))))

(deftest nats-transport-open-bridges-to-ws
  (let [sub (atom nil)
        ws  (atom [])
        n   (t/->NatsTransport :bb
                               (fn [_ _ _] nil)
                               (fn [_bb subject handler] (reset! sub [subject handler]))
                               (fn [_bb _subj] nil)
                               (fn [ev data] (swap! ws conj [ev data])))]
    (is (identical? n (t/open! n)))
    (let [[subject handler] @sub]
      (is (= "hive.v1.progress.>" subject))
      (testing "the bridge re-emits a tagged nats payload onto the ws sink"
        (handler {:progress-event "workflow-transition" :run-id "r" :phase "started"})
        (is (= [[:workflow-transition {:run-id "r" :phase "started"}]] @ws)))
      (testing "a payload with no :progress-event is ignored"
        (reset! ws [])
        (handler {:no-event true})
        (is (= [] @ws))))))

(deftest fanout-transport-propagates
  (let [a  (atom [])
        b  (atom [])
        ta (t/->WsTransport (fn [e d] (swap! a conj [e d])))
        tb (t/->WsTransport (fn [e d] (swap! b conj [e d])))
        f  (t/->FanoutTransport [ta tb])]
    (is (= :fanout (t/transport-id f)))
    (is (identical? f (t/open! f)))
    (t/emit-progress! f :workflow-transition {:n 1})
    (is (= [[:workflow-transition {:n 1}]] @a))
    (is (= [[:workflow-transition {:n 1}]] @b))
    (is (nil? (t/close! f)))))

(deftest fanout-isolates-a-failing-child
  (testing "a throwing child does not abort the fan-out"
    (let [ok   (atom [])
          bad  (t/->WsTransport (fn [_ _] (throw (ex-info "boom" {}))))
          good (t/->WsTransport (fn [e d] (swap! ok conj [e d])))
          f    (t/->FanoutTransport [bad good])]
      (t/emit-progress! f :subagent-message {:z 1})
      (is (= [[:subagent-message {:z 1}]] @ok)))))

;; ---------------------------------------------------------------------------
;; Selection matrix — config-driven, with degrade chain
;; ---------------------------------------------------------------------------

(def ^:private stub-ports
  {:ws-emit      (fn [_ _] nil)
   :get-backbone (fn [] :bb)
   :publish      (fn [_ _ _] nil)
   :subscribe    (fn [_ _ _] nil)
   :unsubscribe  (fn [_ _] nil)
   :connected?   (fn [_] true)})

(defn- built-with
  "Run make-transport with the config kind, backbone connectivity, and host
   ports injected."
  [config-kind backbone-up? ports]
  (with-redefs [hive-workflows.transport/resolve-host-ports  (fn [] ports)
                hive-workflows.transport/config-value        (fn [_path] config-kind)
                hive-workflows.transport/backbone-connected? (fn [_ports] backbone-up?)]
    (t/make-transport)))

(defn- kind-with [config-kind backbone-up? ports]
  (t/transport-id (built-with config-kind backbone-up? ports)))

(deftest selection-explicit-config-wins
  (is (= :ws     (kind-with :ws     true stub-ports)))
  (is (= :nats   (kind-with :nats   true stub-ports)))
  (is (= :fanout (kind-with :fanout true stub-ports))))

(deftest selection-auto-resolves-by-backbone
  (is (= :nats (kind-with :auto true  stub-ports)))
  (is (= :ws   (kind-with :auto false stub-ports))))

(deftest selection-config-unset-falls-to-auto
  (if (System/getenv "HIVE_PROGRESS_TRANSPORT")
    (is true "skipped: HIVE_PROGRESS_TRANSPORT overrides config in this env")
    (do
      (is (= :nats (kind-with nil true  stub-ports)))
      (is (= :ws   (kind-with nil false stub-ports))))))

(deftest selection-degrades-through-fallback-order
  (testing "preferred :nats degrades to :ws when the backbone ports are absent"
    (is (= :ws (kind-with :nats true (dissoc stub-ports :get-backbone :publish
                                             :subscribe :unsubscribe)))))
  (testing "no host ports at all degrades to :noop"
    (is (= :noop (kind-with :nats true {})))))

(deftest make-transport-is-total
  (testing "the real make-transport (no hive-mcp on this classpath) is a valid transport"
    (is (satisfies? t/IProgressTransport (t/make-transport)))))

;; ---------------------------------------------------------------------------
;; Properties
;; ---------------------------------------------------------------------------

(defspec progress-subject-format 100
  (prop/for-all [ev gen/keyword]
    (let [s (t/progress-subject ev)]
      (and (str/starts-with? s (str t/subject-prefix "."))
           (str/ends-with? s (name ev))))))

(defspec make-transport-always-satisfies-protocol 50
  (prop/for-all [ck  (gen/elements [:ws :nats :fanout :auto nil])
                 up? gen/boolean]
    (satisfies? t/IProgressTransport (built-with ck up? stub-ports))))
