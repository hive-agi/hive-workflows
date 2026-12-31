(ns hive-workflows.author-test
  "HWF2-M8 fail-loud authoring: unknown verb / method / predicate is REJECTED."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-workflows.ir :as ir]
            [hive-workflows.author :as author]))

(def ^:private known
  {:verbs #{:fx/log :method/saa} :predicates #{:tests-pass?}})

(deftest ast-refs-collects-verbs-and-predicates
  (let [ast  (ir/parse '(seq {} (call {:verb :fx/log})
                             (loop {:until :tests-pass?} (call {:verb :method/saa}))
                             (gate {:when :ready?} (pure {:value 1}) (pure {:value 2}))))
        refs (author/ast-refs ast)]
    (is (= #{:fx/log :method/saa} (:verbs refs)))
    (is (= #{:tests-pass? :ready?} (:predicates refs)))))

(deftest refs-fold-visits-both-gate-branches
  (testing "reference collection is STATIC: a gate contributes from both
            branches, unlike evaluation which takes one"
    (let [ast  (ir/parse '(gate {:when :ready?}
                                (call {:verb :fx/then})
                                (call {:verb :fx/else})))
          refs (author/ast-refs ast)]
      (is (= #{:fx/then :fx/else} (:verbs refs)))
      (is (= #{:ready?} (:predicates refs)))))
  (testing "an inline fn predicate is not a NAMED reference"
    (let [ast (ir/parse '(loop {:until :done?} (call {:verb :fx/tick})))]
      (is (= #{:done?} (:predicates (author/ast-refs ast)))))))

(deftest hot-registered-strategy-is-authorable
  (testing "a method only the LIVE registry knows is authorable — dispatch can
            resolve it, so authoring must not reject it for being absent from
            the closed method/strategies map"
    (let [known (author/live-known #{} #{:popper})]
      (is (contains? (:verbs known) :method/popper))
      (is (result/ok? (author/validate-ast (ir/parse '(call {:verb :method/popper}))
                                           known))))))

(deftest registry-key-that-cannot-round-trip-is-not-authorable
  (testing "dispatch strips :method/x to :x, so a NAMESPACED registry key has no
            addressable spelling and must not be admitted"
    (let [known (author/live-known #{} #{:wf/default})]
      (is (not (contains? (:verbs known) :method/default)))))
  (testing "the core set stays authorable with no host registry at all"
    (let [known (author/live-known #{} #{})]
      (is (every? (:verbs known) [:method/saa :method/dag-wave :method/forge-belt])))))

(deftest validate-accepts-known
  (is (result/ok? (author/validate-ast
                   (ir/parse '(seq {} (call {:verb :fx/log}) (call {:verb :method/saa}))) known))))

(deftest validate-rejects-unknown-verb
  (let [r (author/validate-ast (ir/parse '(seq {} (call {:verb :fx/bogus}))) known)]
    (is (result/err? r))
    (is (= :author/unknown-refs (:error r)))
    (is (= [:fx/bogus] (:unknown-verbs r)))))

(deftest validate-rejects-unknown-method
  (let [r (author/validate-ast (ir/parse '(seq {} (call {:verb :method/nope}))) known)]
    (is (result/err? r))
    (is (= [:method/nope] (:unknown-verbs r)))))

(deftest validate-rejects-unknown-predicate
  (let [r (author/validate-ast (ir/parse '(loop {:until :never?} (call {:verb :fx/log}))) known)]
    (is (result/err? r))
    (is (= [:never?] (:unknown-predicates r)))))

(deftest author-workflow-parses-then-validates
  (testing "valid EDN + known refs -> ok carrying ast + refs"
    (let [r (author/author-workflow
             (ir/->edn (ir/parse '(seq {} (call {:verb :fx/log})))) known)]
      (is (result/ok? r))
      (is (ir/valid? (get-in r [:ok :ast])))))
  (testing "unknown ref rejected loud"
    (let [r (author/author-workflow
             (ir/->edn (ir/parse '(seq {} (call {:verb :fx/ghost})))) known)]
      (is (result/err? r))
      (is (= :author/unknown-refs (:error r))))))

;; =============================================================================
;; live-known must agree with what the evaluator can dispatch AND resolve
;;
;; It previously unioned the raw home ids, which admitted 298 undispatchable
;; references (:bx/a and friends) and rejected every spelling that routes. An
;; authored AST is persisted and KG-recorded before evaluation, so a bad
;; reference admitted here surfaces long after it is cheap to catch.
;; =============================================================================

(deftest live-known-only-admits-dispatchable-namespaces
  (testing "every whitelisted verb is one eval/dispatch-verb can route"
    ;; dispatch-verb cases on (namespace verb): "fx" | "method" | else error.
    (let [verbs (:verbs (author/live-known))]
      (is (seq verbs) "the whitelist must not be empty")
      (is (every? #(contains? #{"fx" "method"} (namespace %)) verbs)
          (str "undispatchable namespaces admitted: "
               (vec (sort (remove #(contains? #{"fx" "method"} (namespace %)) verbs))))))))

(deftest live-known-admits-only-resolvable-fx
  (testing "an admitted :fx/* verb resolves to a registered effect handler"
    ;; default-dispatch-fx strips :fx/x back to :x, so only an fx id with no
    ;; namespace of its own round-trips. Admitting :fx/notify-done (from
    ;; :kanban/notify-done) would author a step that cannot run.
    (when-let [get-fx (try (requiring-resolve 'hive.events.fx/get-fx)
                           (catch Throwable _ nil))]
      (let [fx-verbs (filter #(= "fx" (namespace %)) (:verbs (author/live-known)))
            unresolvable (remove #(or (get-fx %) (get-fx (keyword (name %)))) fx-verbs)]
        (is (empty? unresolvable)
            (str "admitted fx verbs with no handler: " (vec (sort unresolvable))))))))

(deftest live-known-excludes-non-dispatchable-homes
  (testing ":forge-ext / :saa-port / :plan-field ids never reach the whitelist"
    (let [verbs (:verbs (author/live-known))]
      ;; :bx/a is a real hive-knowledge delegate key, but the evaluator has no
      ;; route for it — authoring must reject what running cannot honour.
      (is (not (contains? verbs :bx/a)))
      (is (not (contains? verbs :ag/tools)))
      ;; bare fx ids are what the home publishes, but they fail the ns check
      (is (not (contains? verbs :db))))))
