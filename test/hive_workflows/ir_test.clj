(ns hive-workflows.ir-test
  "Contract + property tests for the wf-IR catamorphism (HWF2-M2): the two
   round-trips (edn and sexp surfaces), DescribeAlgebra no-drift, the trivial
   EvalAlgebra run, method fail-loud, and defworkflow."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as result]
            [hive-workflows.ir :as ir]
            [hive-workflows.algebra.eval :as ev]
            [hive-workflows.algebra.describe :as desc]))

;; ---------------------------------------------------------------------------
;; Generators — bounded random wf-IR
;; ---------------------------------------------------------------------------

(defn- gen-node [depth]
  (let [leaf (gen/one-of
              [(gen/fmap (fn [v] (ir/call* {:verb :fx/log :v v})) gen/small-integer)
               (gen/fmap (fn [v] (ir/pure* {:value v})) gen/small-integer)])]
    (if (<= depth 0)
      leaf
      (gen/one-of
       [leaf
        (gen/fmap (fn [kids] (ir/seq* {} (vec kids)))
                  (gen/vector (gen-node (dec depth)) 0 2))
        (gen/fmap (fn [kids] (ir/par* {} (vec kids)))
                  (gen/vector (gen-node (dec depth)) 0 2))]))))

(defn- skeleton [node]
  {:op (:wf/op node) :id (:wf/id node)
   :children (mapv skeleton (:wf/children node))})

(defn- desc-skeleton [d]
  {:op (:op d) :id (:id d)
   :children (mapv desc-skeleton (:children d))})

;; ---------------------------------------------------------------------------
;; Round-trips
;; ---------------------------------------------------------------------------

(deftest edn-round-trip-example
  (let [ast (ir/seq* {} [(ir/call* {:verb :fx/log :text "hi"})
                         (ir/pure* {:value 1})])]
    (is (ir/valid? ast))
    (is (= ast (ir/edn->ast (ir/->edn ast))))))

(deftest sexp-round-trip-example
  (let [ast (ir/parse '(seq {} (par {} (call {:verb :fx/a}) (call {:verb :fx/b}))
                            (pure {:value 7})))]
    (is (ir/valid? ast))
    (is (= ast (ir/parse (ir/render ast))))))

(defspec edn-round-trip-prop 100
  (prop/for-all [ast (gen-node 3)]
    (= ast (ir/edn->ast (ir/->edn ast)))))

(defspec sexp-round-trip-prop 100
  (prop/for-all [ast (gen-node 3)]
    (= ast (ir/parse (ir/render ast)))))

;; ---------------------------------------------------------------------------
;; DescribeAlgebra — no drift
;; ---------------------------------------------------------------------------

(deftest describe-mirrors-ast
  (let [ast (ir/parse '(seq {} (par {} (call {:verb :fx/a}) (call {:verb :fx/b}))
                            (pure {:value 1})))]
    (is (= (skeleton ast) (desc-skeleton (desc/describe ast))))))

(defspec describe-no-drift-prop 100
  (prop/for-all [ast (gen-node 3)]
    (= (skeleton ast) (desc-skeleton (desc/describe ast)))))

;; ---------------------------------------------------------------------------
;; EvalAlgebra — trivial fx run + method fail-loud
;; ---------------------------------------------------------------------------

(deftest eval-trivial-fx
  (let [recorded (atom [])
        events   (atom [])
        ast      (ir/parse '(seq {} (call {:verb :fx/log :text "hi"})))
        dfx      (fn [verb args _ctx] (swap! recorded conj [verb args]) (result/ok :logged))
        r        (ev/run ast {:dispatch-fx dfx
                              :sink (fn [e] (swap! events conj (:adt/variant e)))})]
    (is (result/ok? r))
    (is (= [[:fx/log {:verb :fx/log :text "hi"}]] @recorded))
    (testing "boundary progress events reach the sink"
      (is (some #{:workflow/started} @events))
      (is (some #{:workflow/completed} @events))
      (is (some #{:workflow/step-completed} @events)))))

(deftest eval-pure-returns-value
  (let [ast (ir/parse '(seq {} (pure {:value 42})))
        r   (ev/run ast {})]
    (is (result/ok? r))
    (is (= 42 (get-in r [:ok :value])))))

(deftest method-verb-fails-loud-by-default
  (let [ast (ir/parse '(seq {} (call {:verb :method/forge})))
        r   (ev/run ast {})]
    (is (result/err? r))
    (is (= :wf/method-not-activated (:error r)))))

;; ---------------------------------------------------------------------------
;; Method combinators are derived sugar producing valid ASTs
;; ---------------------------------------------------------------------------

(deftest method-combinators-are-valid
  (is (ir/valid? (ir/forge-belt* {:target :x})))
  (is (ir/valid? (ir/dag-wave* [[{:id :a}] [{:id :b} {:id :c}]])))
  (is (ir/valid? (ir/saa* {:task "t"})))
  (testing "forge-belt lowers to a loop over a :method/forge-belt call (no new op)"
    (let [fb (ir/forge-belt* {:target :x})]
      (is (= :wf.op/loop (:wf/op fb)))
      (is (= :wf.op/call (get-in fb [:wf/children 0 :wf/op])))
      (is (= :method/forge-belt (get-in fb [:wf/children 0 :wf/args :verb]))))))

;; ---------------------------------------------------------------------------
;; EvalAlgebra — loop bounds, dispatch totality, default fx lowering (M2 review)
;; ---------------------------------------------------------------------------

(deftest eval-loop-max-iters-only-runs-body
  (testing "a :max-iters-only loop (no :until) runs its body max-iters times"
    (let [hits (atom 0)
          ast  (ir/loop* {:max-iters 3} [(ir/call* {:verb :fx/tick})])
          r    (ev/run ast {:dispatch-fx (fn [_ _ _] (swap! hits inc) (result/ok nil))})]
      (is (result/ok? r))
      (is (= 3 @hits)))))

(deftest eval-loop-until-stops-early
  (testing ":until short-circuits before max-iters"
    (let [hits (atom 0)
          ast  (ir/loop* {:until :done? :max-iters 10} [(ir/call* {:verb :fx/tick})])
          r    (ev/run ast {:predicates {:done? (fn [_] (>= @hits 2))}
                            :dispatch-fx (fn [_ _ _] (swap! hits inc) (result/ok nil))})]
      (is (result/ok? r))
      (is (= 2 @hits)))))

(deftest eval-non-result-dispatch-is-coerced-to-err
  (testing "a dispatch fn that breaks the Result contract yields an err Result"
    (let [r (ev/run (ir/call* {:verb :fx/log}) {:dispatch-fx (fn [_ _ _] :bare)})]
      (is (result/err? r))
      (is (= :wf/dispatch-non-result (:error r))))))

(deftest eval-default-fx-lowers-to-hive-events-fx
  (testing "default opts lower :fx/* into hive.events.fx/do-fx; handler gets payload sans :verb"
    (let [reg-fx (requiring-resolve 'hive.events.fx/reg-fx)
          unreg  (requiring-resolve 'hive.events.fx/unreg-fx)
          seen   (atom nil)]
      (try
        (reg-fx :fx/probe (fn [v] (reset! seen v)))
        (let [r (ev/run (ir/call* {:verb :fx/probe :text "hi"}) {})]
          (is (result/ok? r))
          (is (= {:text "hi"} @seen)))
        (finally (unreg :fx/probe))))))

(deftest eval-default-fx-resolves-the-raw-registry-id
  (testing ":fx/x reaches a handler registered under the RAW id :x"
    ;; The sibling test above registers its handler under :fx/probe — the
    ;; fx-NAMESPACED spelling — so the verb matched the registry key by
    ;; construction. Production does not: hive.events.fx is keyed by the raw
    ;; effect id (:db, :git-commit, :memory-write). Against that registry
    ;; :fx/db found no handler, do-fx merely LOGGED "no fx handler", and
    ;; dispatch still returned ok — every fx step reported success having run
    ;; nothing. This test pins the production spelling.
    (let [reg-fx (requiring-resolve 'hive.events.fx/reg-fx)
          unreg  (requiring-resolve 'hive.events.fx/unreg-fx)
          seen   (atom nil)]
      (try
        (reg-fx :wf-raw-probe (fn [v] (reset! seen v)))
        (let [r (ev/run (ir/call* {:verb :fx/wf-raw-probe :text "hi"}) {})]
          (is (result/ok? r))
          (is (= {:text "hi"} @seen)
              "the handler registered under the raw id must actually run"))
        (finally (unreg :wf-raw-probe))))))

(deftest eval-default-fx-missing-handler-fails-loud
  (testing "an fx verb with no handler is an error, not a silent ok"
    ;; A step that cannot run must not report success — that is what let the
    ;; spelling mismatch above go unnoticed.
    (let [r (ev/run (ir/call* {:verb :fx/definitely-not-registered-anywhere}) {})]
      (is (result/err? r))
      (is (= :wf/fx-handler-missing (:error r))
          (str "expected :wf/fx-handler-missing, got " (pr-str r))))))

;; ---------------------------------------------------------------------------
;; defworkflow
;; ---------------------------------------------------------------------------

(ir/defworkflow demo-wf
  (call {:verb :fx/log :text "x"})
  (pure {:value 9}))

(deftest defworkflow-builds-valid-ast
  (is (ir/valid? demo-wf))
  (is (= :wf.op/seq (:wf/op demo-wf)))
  (is (= :wf.op/call (get-in demo-wf [:wf/children 0 :wf/op])))
  (is (= :wf.op/pure (get-in demo-wf [:wf/children 1 :wf/op]))))

;; ---------------------------------------------------------------------------
;; M3-PRED — named predicate resolution is fail-loud (gate :when / loop :until)
;; ---------------------------------------------------------------------------

(deftest eval-gate-unknown-predicate-fails-loud
  (testing "a gate :when naming a predicate absent from :predicates AND :env fails loud"
    (let [ast (ir/parse '(gate {:when :never-registered?}
                               (pure {:value :then}) (pure {:value :else})))
          r   (ev/run ast {})]
      (is (result/err? r))
      (is (= :wf/unknown-predicate (:error r)))
      (is (= :never-registered? (:predicate r))))))

(deftest eval-gate-known-predicate-selects-branch
  (testing "a registered predicate selects the branch by its truth value"
    (let [ast (ir/parse '(gate {:when :flag?}
                               (pure {:value :then}) (pure {:value :else})))]
      (is (= :then (get-in (ev/run ast {:predicates {:flag? (fn [_] true)}})  [:ok :value])))
      (is (= :else (get-in (ev/run ast {:predicates {:flag? (fn [_] false)}}) [:ok :value]))))))

(deftest eval-gate-absent-when-takes-then-branch
  (testing "a gate with no :when defaults to true (first branch) and never errors"
    (let [ast (ir/parse '(gate {} (pure {:value :then}) (pure {:value :else})))
          r   (ev/run ast {})]
      (is (result/ok? r))
      (is (= :then (get-in r [:ok :value]))))))

(deftest eval-gate-inline-fn-predicate-still-works
  (testing "an inline fn :when is honored without touching :predicates"
    (let [ast (ir/gate* {:when (fn [_] false)}
                        [(ir/pure* {:value :then}) (ir/pure* {:value :else})])
          r   (ev/run ast {})]
      (is (result/ok? r))
      (is (= :else (get-in r [:ok :value]))))))

(deftest eval-loop-unknown-until-fails-loud
  (testing "a loop :until naming an unregistered predicate fails loud instead of spinning to max-iters"
    (let [hits (atom 0)
          ast  (ir/loop* {:until :never? :max-iters 5} [(ir/call* {:verb :fx/tick})])
          r    (ev/run ast {:dispatch-fx (fn [_ _ _] (swap! hits inc) (result/ok nil))})]
      (is (result/err? r))
      (is (= :wf/unknown-predicate (:error r)))
      (is (= :never? (:predicate r)))
      (testing "and it fails before executing the body even once"
        (is (= 0 @hits))))))

(deftest eval-forge-belt-unregistered-tests-pass-fails-loud
  (testing "forge-belt* lowers to a :until :tests-pass? loop; unregistered => fail loud, not a silent 1000x spin"
    (let [strikes (atom 0)
          r       (ev/run (ir/forge-belt* {:target :x})
                          {:dispatch-method (fn [_ _ _] (swap! strikes inc) (result/ok nil))})]
      (is (result/err? r))
      (is (= :wf/unknown-predicate (:error r)))
      (is (= :tests-pass? (:predicate r)))
      (is (= 0 @strikes)))))