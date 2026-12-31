(ns hive-workflows.belt.gate-lint-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as result]
            [hive-workflows.belt.core :as core]
            [hive-workflows.belt.gate-lint :as gate-lint]))

;; =============================================================================
;; Rule suite: rules are data, each has all three keys
;; =============================================================================

(deftest every-rule-has-all-three-keys
  (doseq [r gate-lint/rules]
    (is (= #{:rule/id :rule/pred :rule/hint} (set (keys r)))
        (str "rule missing key: " (:rule/id r)))))

;; =============================================================================
;; Real verify strings from run cache -- MUST BE REFUSED
;; =============================================================================

(def string-a
  "! LC_ALL=C.UTF-8 grep -qP '\\x{2014}' $f && clojure -M:test")

(def string-b
  "out=$(clj-kondo --lint src test); echo \"$out\" | grep -qE 'errors: 0'")

(def string-c
  "[ \"$(grep -cE '^ +\\(result/rescue nil' $f)\" = \"9\" ]")

(deftest refuses-whole-file-style
  (let [fs (gate-lint/findings string-a)]
    (is (some #(= :gate/whole-file-style (:rule/id %)) fs))
    (is (seq fs))))

(deftest refuses-whole-repo-assertion
  (let [fs (gate-lint/findings string-b)]
    (is (some #(= :gate/whole-repo-assertion (:rule/id %)) fs))
    (is (seq fs))))

(deftest refuses-hand-counted
  (let [fs (gate-lint/findings string-c)]
    (is (some #(= :gate/hand-counted (:rule/id %)) fs))
    (is (seq fs))))

;; =============================================================================
;; Real verify strings -- MUST PASS CLEAN
;; =============================================================================

(def string-d
  "! git diff $b..HEAD -- $f | grep '^+' | LC_ALL=C.UTF-8 grep -qP '\\x{2014}'")

(def string-e
  "{ out=$(clojure -X:test cognitect.test-runner.api/test :nses '[a.b-test]'); echo \"$out\" | grep -qE 'Ran [1-9][0-9]* tests' && echo \"$out\" | grep -q '0 failures, 0 errors'; }")

(def string-f
  "grep -q 'hive-ttracking' deps.edn")

(deftest passes-scoped-style-grep
  (is (empty? (gate-lint/findings string-d))))

(deftest passes-range-test-count
  (is (empty? (gate-lint/findings string-e))))

(deftest passes-unrelated-grep
  (is (empty? (gate-lint/findings string-f))))

;; =============================================================================
;; Edge cases
;; =============================================================================

(deftest nil-and-blank-return-empty
  (is (empty? (gate-lint/findings nil)))
  (is (empty? (gate-lint/findings "")))
  (is (empty? (gate-lint/findings "  "))))

(deftest string-tripping-two-rules-reports-both-in-order
  ;; A grep -c with a whole-file style marker taps both :gate/whole-file-style
  ;; and :gate/hand-counted.  We craft a synthetic verify string that exercises
  ;; the overlap to confirm ordered multi-report.
  (let [verify "grep -c '\\x{2014}' $f && [ \"$(grep -cE 'x' $f)\" = \"5\" ]"
        fs    (gate-lint/findings verify)
        ids   (mapv :rule/id fs)]
    (is (= 2 (count fs)) (str "expected 2 findings, got: " (pr-str fs)))
    (is (= :gate/whole-file-style (first ids)))
    (is (= :gate/hand-counted (second ids)))))

;; =============================================================================
;; Wiring test: validate-manifest refuses an unscoped gate
;; =============================================================================

(defn job
  "Short-hand job builder matching core_test.clj's shape."
  ([id] (job id []))
  ([id deps]
   {:job/id id :job/title (str "Title " id) :job/brief (str "Do " id)
    :job/repo "/repo/x" :job/verify "bb test" :job/provider "venice"
    :job/model "deepseek-v4-flash" :job/depends-on deps}))

(deftest validate-refuses-unscoped-gate
  (let [manifest {:jobs [(assoc (job "bad") :job/verify string-a)]}
        r       (core/validate-manifest manifest)]
    (is (= :belt/unscoped-gate (:error r)))
    (is (= "bad" (:job-id r)))
    (is (some? (:findings r)))
    (is (some #(= :gate/whole-file-style (:rule/id %)) (:findings r)))))

(deftest validate-passes-scoped-gate
  (let [manifest {:jobs [(assoc (job "good") :job/verify string-d)]}
        r       (core/validate-manifest manifest)]
    (is (result/ok? r))
    (is (some? (:ok r)))))
