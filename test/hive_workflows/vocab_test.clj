(ns hive-workflows.vocab-test
  "HWF2-M3 contract tests: hot-register a verb, author a NEW workflow from EDN,
   run it the SAME session (no reload); registration over an un-namespaced core
   key is REFUSED; VerbSpec is self-describing; the federation facade lists the
   fx home. The four hive-mcp homes are absent under isolated test deps, so
   their routes return :home-absent (proven live in the server REPL, not here)."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as result]
            [hive-contracts.workflow.ports :as ports]
            [hive-workflows.ir :as ir]
            [hive-workflows.algebra.eval :as ev]
            [hive-workflows.vocab :as vocab]
            [hive-workflows.vocab.home :as home]
            [hive-workflows.vocab.federation :as fed]))

(def ^:private probes
  [:fx/vocab-probe :fx/vocab-run :fx/vocab-desc :fx/vocab-fed])

(defn- cleanup! []
  (vocab/reset-catalog!)
  (let [unreg (requiring-resolve 'hive.events.fx/unreg-fx)]
    (doseq [p probes] (unreg p))))

(use-fixtures :each (fn [t] (cleanup!) (t) (cleanup!)))

;; ---------------------------------------------------------------------------
;; Hot-register + author-from-EDN + run SAME session (no reload) — the M3 proof
;; ---------------------------------------------------------------------------

(deftest hot-register-author-and-run-same-session
  (testing "a verb registered at runtime is runnable by a freshly-authored AST"
    (let [seen (atom nil)
          reg  (vocab/register-verb!
                (vocab/verb-spec
                 {:id :fx/vocab-run
                  :tags [:fx]
                  :doc "test probe"
                  :handler (fn [_ctx args] (reset! seen args) (result/ok :ran))}))]
      (is (result/ok? reg))
      (is (= :ok (get-in reg [:ok :routed :fx])))
      ;; author a NEW workflow from EDN referencing the just-registered verb
      (let [ast (ir/edn->ast (ir/->edn (ir/call* {:verb :fx/vocab-run :n 1})))
            r   (ev/run ast {})]                 ;; default dispatch -> hive.events.fx
        (is (result/ok? r))
        (is (= {:n 1} @seen) "fx handler saw the call args (sans :verb)")))))

;; ---------------------------------------------------------------------------
;; Fail-loud: registration over an un-namespaced core key is REFUSED
;; ---------------------------------------------------------------------------

(deftest unnamespaced-verb-is-refused
  (testing "a bare (un-namespaced) id is rejected before any home is touched"
    (let [r (vocab/register-verb! {:id :log :tags [:fx] :handler (fn [_ _] nil)})]
      (is (result/err? r))
      (is (= :vocab/unnamespaced-verb (:error r)))
      (is (nil? (vocab/lookup :log)))
      (is (nil? ((requiring-resolve 'hive.events.fx/get-fx) :log))
          "no clobbering write reached the fx registry"))))

(deftest unknown-tag-is-refused
  (testing "an unrecognized routing tag fails loud"
    (let [r (vocab/register-verb! {:id :fx/vocab-probe :tags [:bogus]
                                   :handler (fn [_ _] nil)})]
      (is (result/err? r))
      (is (= :vocab/unknown-tags (:error r))))))

;; ---------------------------------------------------------------------------
;; VerbSpec is self-describing (IEffectHandler + IIntrospectable)
;; ---------------------------------------------------------------------------

(deftest verbspec-satisfies-both-ports
  (let [spec (vocab/verb-spec {:id :fx/vocab-desc :tags [:fx]
                               :doc "desc" :handler (fn [_ a] (result/ok a))})]
    (is (satisfies? ports/IEffectHandler spec))
    (is (satisfies? ports/IIntrospectable spec))
    (is (= :fx/vocab-desc (ports/verb-id spec)))
    (is (= #{:fx} (ports/verb-tags spec)))
    (testing "describe mirrors the spec"
      (let [d (ports/describe spec)]
        (is (= :fx/vocab-desc (:id d)))
        (is (= "desc" (:doc d)))
        (is (= #{:fx} (:tags d)))))))

(deftest register-populates-describe-catalog
  (vocab/register-verb! {:id :fx/vocab-desc :tags [:fx]
                         :doc "cataloged" :handler (fn [_ _] (result/ok :x))})
  (is (= "cataloged" (:doc (vocab/describe-verb :fx/vocab-desc))))
  (is (some #{:fx/vocab-desc} (map :id (vocab/all-specs)))))

;; ---------------------------------------------------------------------------
;; hive-mcp homes are absent under isolated deps -> :home-absent (graceful DIP)
;; ---------------------------------------------------------------------------

(deftest hive-mcp-homes-degrade-gracefully
  (testing "routing a :method verb with no strategy-registry on the classpath"
    (let [r (vocab/register-verb! {:id :method/vocab-probe :tags [:method]
                                   :handler (fn [_ p] (result/ok p))})]
      (is (result/ok? r))
      (is (= :home-absent (get-in r [:ok :routed :method]))
          "absent hive-mcp home degrades, does not throw"))))

;; ---------------------------------------------------------------------------
;; Federation read-facade unions the fx home + catalog
;; ---------------------------------------------------------------------------

(deftest federation-lists-registered-fx-verb
  (vocab/register-verb! {:id :fx/vocab-fed :tags [:fx]
                         :doc "fed" :handler (fn [_ _] (result/ok :ok))})
  (let [rows (fed/list-verbs)
        row  (first (filter #(= :fx/vocab-fed (:id %)) rows))]
    (is (some? row) "verb appears in the unified listing")
    (is (contains? (:homes row) :fx))
    (is (:described? row) "authored verb is flagged describable")
    (is (contains? (set (:fx (fed/home-verbs))) :fx/vocab-fed))))

(deftest homes-are-keyed-by-their-own-tag
  (testing "the `homes` map's keys are literal, so nothing derives them

           They were derived by calling `home-tag` on each record, which
           dispatched a protocol at LOAD time and made `jar-aot` fail: the
           build's scratch dir is on the compile classpath, so a namespace
           loaded as source before its own compile pass leaves the record
           class bound to the first protocol interface while `defprotocol`
           re-runs and mints a second.

           A literal key can disagree with its record. This is the assertion
           that makes the disagreement loud instead of routing verbs into the
           wrong registry."
    (doseq [[k h] home/homes]
      (is (= k (home/home-tag h))
          (str "home under key " k " reports tag " (home/home-tag h))))
    (is (= home/routing-tags (set (keys home/homes))))
    (is (= 5 (count home/homes)) "a new home must be wired into `homes`")))
