(ns hive-workflows.cardflow.compile-test
  "C1 CARDFLOW (was TEAM-MANIFEST): the value objects, validate-manifest,
   compile-team -> wf-IR, verb resolvability (risk 3), phase spelling (risk 10),
   the first-cut gate as a card move (risk 4), the no-collision rule with the
   deliberating-team store (cardflows/ never teams/), per-member prompts, the
   sequential-waves shape, and the three section 5 examples golden-pinned
   through `ir/render`."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [malli.core :as m]
            [hive-dsl.result :as result]
            [hive-workflows.author :as author]
            [hive-workflows.ir :as ir]
            [hive-workflows.cardflow.compile :as cc]
            [hive-workflows.cardflow.schema :as cs]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private known
  "The resolvable verb set production passes: author/live-known's :verbs."
  (author/live-known #{} #{}))

(def ^:private profiles
  {:frontier-planner {:provider :anthropic :model "opus-4.7" :effort :high :tier :frontier}
   :cheap-builder    {:provider :venice :model "deepseek-v4.1" :effort :low :tier :cheap}
   :reviewer         {:provider :anthropic :model "sonnet-4.6" :effort :high}
   :adversary        {:provider :venice :model "deepseek-v4.1" :effort :high}})

(def ^:private card
  {:card/id "20261216193155-4424e0e6"
   :card/repo "/home/me/PP/hive-mcp"
   :card/verify "bb test"
   :card/title "Fix the thing"
   :card/type :feature})

;; =============================================================================
;; The section 5 examples, read from the classpath resources
;; =============================================================================

(def feature-card (cs/load-manifest :feature))
(def bugfix-card (cs/load-manifest :bugfix))
(def triage-card (cs/load-manifest :triage))

;; =============================================================================
;; Finding (0): no collision with the deliberating-team store
;; =============================================================================

(deftest cardflows-live-under-cardflows-never-teams
  (testing "a manifest path resolves inside hive_workflows/cardflows/"
    (is (= "hive_workflows/cardflows/feature.edn" (cs/manifest-path :feature)))
    (is (not (str/includes? (cs/manifest-path :feature) "/teams/")))
    (is (= "hive_workflows/cardflows" cs/dir)))
  (testing "a type that would escape the directory resolves to nil"
    (is (nil? (cs/manifest-path "../teams/feature")))
    (is (nil? (cs/manifest-path "teams/feature")))
    (is (nil? (cs/manifest-path "a.b"))))
  (testing "the three manifests are resources under cardflows/"
    (is (= ["bugfix" "feature" "triage"] (cs/manifest-types)))
    (is (every? some? [feature-card bugfix-card triage-card])))
  (testing "no cardflow is readable from the team store's teams/ directory"
    (is (nil? (io/resource "hive_workflows/teams/feature.edn")))
    (is (= {:error :cardflow/not-found :path "hive_workflows/cardflows/ghost.edn"}
           (cs/read-manifest :ghost)))
    (is (= "hive_workflows/teams" cs/teams-dir))
    (is (not= cs/dir cs/teams-dir)))
  (testing "a manifest read for :feature is the cardflow, not a deliberating team"
    (is (= :feature (:flow/type feature-card)))
    (is (not (contains? feature-card :team/members)))))

(deftest the-deliberating-team-namespace-is-untouched
  (let [text (slurp (io/file "src/hive_workflows/team/schema.clj"))]
    (is (not (str/includes? text ":flow/type")) "cardflow keys never enter team/schema.clj")
    (is (not (str/includes? text "Cardflow")) "cardflow objects never enter team/schema.clj")))

;; =============================================================================
;; Schema value objects
;; =============================================================================

(deftest schema-accepts-the-three-examples
  (doseq [m [feature-card bugfix-card triage-card]]
    (is (cs/valid m) (str "manifest " (:flow/type m) " must validate"))))

(deftest schema-refuses-closed-map-strays-and-version-drift
  (is (not (cs/valid (assoc feature-card :flow/bogus 1))))
  (is (not (cs/valid (assoc bugfix-card :flow/version 2))))
  (is (not (cs/valid (assoc-in bugfix-card [:flow/steps 0 :step/bogus] 1))))
  (testing ":step/team keys are unqualified, never the :team/* vocabulary"
    (is (not (cs/valid (assoc-in bugfix-card [:flow/steps 0 :step/team :team/size] 1))))))

(deftest member-must-name-a-provider-a-model-or-a-ref
  (is (not (m/validate cs/Member {:effort :high})))
  (is (m/validate cs/Member {:profile/ref :cheap-builder}))
  (is (m/validate cs/Member {:provider :venice :model "deepseek-v4.1"})))

(deftest member-fields-and-action-args-are-edn-printable-data
  ;; finding (10): a fn or a symbol must not reach :wf/args
  (is (not (m/validate cs/Member {:profile/ref :x :turn-budget {:judge (fn [_] true)}})))
  (is (not (m/validate cs/Member {:profile/ref :x :turn-budget {:judge 'some-sym}})))
  (is (m/validate cs/Member {:profile/ref :x :turn-budget {:initial 40 :judge :vitals}}))
  (is (not (m/validate cs/EdnValue (fn [x] x))))
  (is (not (m/validate cs/EdnValue (symbol "x"))))
  (is (m/validate cs/EdnValue {:a [1 "s" :kw nil true]})))

(defspec ednv-printable-refuses-fns-and-symbols 40
  (prop/for-all [v (gen/elements [(fn [x] x) (symbol "a") (re-pattern "x") (Object.)])]
    (not (m/validate cs/EdnValue v))))

(deftest gate-ports-are-keyword-keyed
  ;; finding (5): {:gate/ports {nil :land}} used to reach (name nil) and throw
  (is (not (cs/valid (assoc-in feature-card [:flow/steps 3 :step/gate :gate/ports] {nil :land}))))
  (is (not (cs/valid (assoc-in feature-card [:flow/steps 3 :step/gate :gate/ports] {"ok" :land}))))
  (is (m/validate cs/Gate {:gate/kind :human :gate/ports {:approved :land}})))

;; =============================================================================
;; validate-manifest
;; =============================================================================

(defn- errors-of [manifest & [opts]]
  (set (map :error (:errors (cc/validate-manifest manifest (merge {:card card} opts))))))

(defn- valid?* [manifest opts]
  (:valid? (cc/validate-manifest manifest (merge {:card card :known-verbs known} opts))))

(deftest validate-refuses-each-structural-invariant-it-names
  (testing "unique step ids"
    (is (contains? (errors-of (update feature-card :flow/steps
                                        conj (first (:flow/steps feature-card))))
                   :step/duplicate-id)))
  (testing "known needs"
    (is (contains? (errors-of (assoc-in feature-card [:flow/steps 1 :step/needs] [:ghost]))
                   :step/unknown-need)))
  (testing "acyclic"
    (is (contains? (errors-of (-> feature-card
                                  (assoc-in [:flow/steps 0 :step/needs] [:land])
                                  (assoc-in [:flow/steps 4 :step/needs] [:gate])))
                   :step/cycle)))
  (testing "providers x count == :size"
    (is (contains? (errors-of (assoc-in feature-card [:flow/steps 1 :step/team :size] 2))
                   :team/size-mismatch)))
  (testing "gate ports name a real step or :hold"
    (is (contains? (errors-of (assoc-in feature-card
                                        [:flow/steps 3 :step/gate :gate/ports :approved] :nowhere))
                   :gate/unknown-port)))
  (testing ":flow/limits is required"
    (is (contains? (errors-of (dissoc feature-card :flow/limits)) :flow/limits-missing)))
  (testing ":flow/limits must name at least one ceiling (finding 7)"
    (is (false? (valid?* (assoc feature-card :flow/limits {}) {})))
    (is (false? (valid?* (assoc feature-card :flow/limits {:max-concurrent 1}) {})))
    (is (true? (valid?* (assoc feature-card :flow/limits {:max-budget-usd 5}) {}))))
  (testing "a belt-run template supplies :job/repo and :job/verify after interpolation"
    (is (contains? (errors-of (assoc-in bugfix-card [:flow/steps 0 :step/action :job/template]
                                        {:job/repo "{card.repo}"}))
                   :step/missing-job-key)))
  (testing "an undeclared :step/when predicate"
    (is (contains? (errors-of (assoc-in bugfix-card [:flow/steps 0 :step/when] :ship?))
                   :step/unknown-predicate)))
  (testing "every :profile/ref resolves when a table is given"
    (is (contains? (errors-of feature-card {:profiles {:cheap-builder {:provider :venice}}})
                   :flow/unknown-profile)))
  (testing "a cron trigger carries :trigger/tz"
    (is (contains? (errors-of (update-in triage-card [:flow/triggers 0] dissoc :trigger/tz))
                   :trigger/missing-tz)))
  (testing "a :team-dispatch step needs a :step/team (finding 6)"
    (is (contains? (errors-of (update-in feature-card [:flow/steps 0] dissoc :step/team))
                   :step/missing-team))
    (is (contains? (errors-of (assoc feature-card :flow/steps
                                     [{:step/id :x :step/phase :x
                                       :step/action {:action/kind :team-dispatch}}]))
                   :step/missing-team)))
  (testing "a :step/consume names a real step"
    (is (contains? (errors-of (assoc-in bugfix-card [:flow/steps 0 :step/consume] [[:ghost :verdict]]))
                   :step/unknown-consumed-step))))

(deftest validate-passes-the-examples-with-no-errors
  (doseq [m [feature-card bugfix-card triage-card]]
    (let [v (cc/validate-manifest m {:card card :known-verbs known})]
      (is (:valid? v) (pr-str (:errors v)))
      (is (empty? (:warnings v))))))

(deftest a-wave-wider-than-max-lings-is-refused-and-named
  (let [v (cc/validate-manifest (assoc-in feature-card [:flow/limits :max-lings] 2)
                                {:card card :known-verbs known})]
    (is (not (:valid? v)))
    (is (some #(= :flow/max-lings-exceeded (:error %)) (:errors v)))))

(deftest an-uninterpolated-repo-is-a-missing-key-not-a-value
  (let [v (cc/validate-manifest bugfix-card {:card (dissoc card :card/repo)
                                            :known-verbs known})]
    (is (not (:valid? v)))
    (is (some #(and (= :step/missing-job-key (:error %))
                    (str/includes? (:message %) ":job/repo"))
              (:errors v)))))

(deftest a-literal-brace-in-a-card-value-is-not-a-missing-key
  ;; finding (10): the card's :card/repo of "{card.verify}" must stay a literal,
  ;; and the template's {card.repo} it fills is a SUPPLIED key.
  (let [c (assoc card :card/repo "{card.verify}")
        v (cc/validate-manifest bugfix-card {:card c :known-verbs known})]
    (is (:valid? v) (pr-str (:errors v)))
    (let [ast (:ok (cc/compile-team bugfix-card c {:known-verbs known}))
          job (-> ast :wf/children first :wf/children first :wf/args :job)]
      (is (= "{card.verify}" (:job/repo job)) "one pass: the card value is not re-expanded")
      (is (= "bb test" (:job/verify job))))))

;; =============================================================================
;; Finding (1): verb resolvability
;; =============================================================================

(deftest validate-refuses-an-fx-verb-live-known-cannot-resolve
  (let [m (assoc-in bugfix-card [:flow/steps 0 :step/action]
                   {:action/kind :fx :verb :gate.human})]
    (testing "with the production known set :gate.human is unresolvable"
      (is (contains? (errors-of m {:known-verbs known}) :step/unknown-verb))
      (is (contains? (errors-of m {:known-verbs (:verbs known)}) :step/unknown-verb)))
    (testing "with a known set that names it, it passes"
      (is (not (contains? (errors-of m {:known-verbs (conj (:verbs known) :fx/gate.human)})
                          :step/unknown-verb))))
    (testing "without any known set, no :fx verb is admitted (fail-closed)"
      (is (contains? (errors-of m) :step/unknown-verb)))
    (testing "a namespaced fx verb has no addressable spelling"
      (is (contains? (errors-of (assoc-in bugfix-card [:flow/steps 0 :step/action]
                                           {:action/kind :fx :verb :kanban/notify-done})
                                {:known-verbs (conj (:verbs known) :fx/notify-done)})
                     :step/bad-fx-verb)))
    (testing "compile refuses it too"
      (let [r (cc/compile-team m card {:known-verbs known})]
        (is (result/err? r))
        (is (= :flow/invalid-manifest (:error r)))))))

(deftest the-gate-first-cut-is-the-card-move-not-an-fx-verb
  (let [ast (:ok (cc/compile-team feature-card card {:known-verbs known}))
        gargs (->> (:wf/children ast) (mapv #(get-in % [:wf/children 0 :wf/args]))
                   (filter #(= :gate (:step/id %))) first)]
    (is (= :card-move (:gate/interim gargs)))
    (is (= :method/forge-belt (:verb gargs)))
    (is (= "inreview" (:card/move gargs)))
    (is (= :human (:gate/kind gargs)))
    (is (= {:approved :land :rejected :implement :timeout :hold} (:gate/ports gargs)))
    (is (not (contains? gargs :await/awaiter-id)))
    (is (not= "fx" (namespace (:verb gargs))))))

;; =============================================================================
;; Finding (2): per-member prompts and roles
;; =============================================================================

(deftest every-member-gets-its-own-prompt-and-role
  (let [ast (:ok (cc/compile-team feature-card card {:known-verbs known}))
        by-step (into {} (map (fn [par] (let [a (get-in par [:wf/children 0 :wf/args])]
                                          [(:step/id a) a])))
                      (:wf/children ast))
        review (get by-step :review)]
    (is (= "zip" (:strategy review)) "a panel whose members differ is zip")
    (is (= 2 (count (:tasks review))))
    (is (str/includes? (first (:tasks review)) "the reviewer"))
    (is (str/includes? (second (:tasks review)) "the adversary")
        "the adversary must not run the reviewer's prompt")
    (is (= [:reviewer :adversary] (mapv :role (:providers review))))))

(deftest a-uniform-multi-member-replicate-team-is-refused
  ;; replicate carries ONE task; a 2-member uniform panel would be zip
  (let [m (assoc-in bugfix-card [:flow/steps 0 :step/team]
                   {:size 2 :strategy :wave/replicate :roles [:builder]
                    :providers [{:profile/ref :cheap-builder :count 2}]})]
    (is (contains? (errors-of m {:known-verbs known}) :team/replicate-single-task))
    (testing "the same team as zip compiles to one task per member"
      (let [m2  (assoc-in m [:flow/steps 0 :step/team :strategy] :wave/zip)
            ast (:ok (cc/compile-team m2 card {:known-verbs known}))
            args (-> ast :wf/children first :wf/children first :wf/args)]
        (is (= "zip" (:strategy args)))
        (is (= 2 (count (:tasks args))))))))

(deftest a-single-member-replicate-team-carries-one-task
  (let [ast (:ok (cc/compile-team bugfix-card card {:known-verbs known}))
        args (-> ast :wf/children first :wf/children first :wf/args)]
    (is (= "replicate" (:strategy args)))
    (is (string? (:task args)))
    (is (nil? (:tasks args)))
    (is (= [:builder] (mapv :role (:providers args))))))

;; =============================================================================
;; Finding (3): :step/when is emitted; :step/out, :step/consume, :step/retry too
;; =============================================================================

(deftest a-step-when-compiles-to-a-gate-op
  (let [m    (-> bugfix-card
                 (assoc :flow/predicates [:ship?])
                 (assoc-in [:flow/steps 0 :step/when] :ship?))
        r    (cc/compile-team m card {:known-verbs known})
        ast  (:ok r)
        node (-> ast :wf/children first :wf/children first)]
    (is (result/ok? r) (pr-str (when-not (result/ok? r) (:errors r))))
    (is (ir/valid? ast))
    (is (= :wf.op/gate (:wf/op node)) "the branch is a gate, never a silent no-op")
    (is (= :ship? (get-in node [:wf/args :when])))
    (is (= 1 (count (:wf/children node))) "then-branch only: else is absent (ok nil)")
    (is (= :fix (get-in node [:wf/children 0 :wf/args :step/id])))))

(deftest step-out-is-carried-and-interpolated-never-dropped
  (let [m    (-> bugfix-card
                 (assoc-in [:flow/steps 0 :step/out]
                           {:claim "team/{card-id}.md" :artifact "plans/{card-id}-fix.md"})
                 (assoc-in [:flow/steps 0 :step/retry] {:max 2 :on [:timeout]}))
        ast  (:ok (cc/compile-team m card {:known-verbs known}))
        args (-> ast :wf/children first :wf/children first :wf/args)]
    (is (= {:claim "team/20261216193155-4424e0e6.md"
            :artifact "plans/20261216193155-4424e0e6-fix.md"}
           (:step/out args)))
    (is (= {:max 2 :on [:timeout]} (:step/retry args)))))

(deftest step-consume-is-carried-never-dropped
  (let [m (-> bugfix-card
              (assoc :flow/steps
                     [{:step/id :plan :step/phase :plan
                       :step/team {:size 1 :strategy :wave/replicate
                                   :providers [{:profile/ref :cheap-builder}]}
                       :step/action {:action/kind :team-dispatch}}
                      (assoc (first (:flow/steps bugfix-card))
                             :step/needs [:plan]
                             :step/consume [[:plan :verdict]])]))
        r (cc/compile-team m card {:known-verbs known})]
    (is (result/ok? r) (pr-str (when-not (result/ok? r) (:errors r))))
    (is (some #(= [[:plan :verdict]] (get-in % [:wf/children 0 :wf/args :step/consume]))
              (:wf/children (:ok r))))))

;; =============================================================================
;; Finding (4): never a par holding more than one dispatch call
;; =============================================================================

(defn- leaf-counts [ast] (mapv (comp count :wf/children) (:wf/children ast)))

(def ^:private two-independent-steps
  [{:step/id :a :step/phase :a
    :step/team {:size 1 :strategy :wave/replicate :providers [{:profile/ref :cheap-builder}]}
    :step/action {:action/kind :team-dispatch}}
   {:step/id :b :step/phase :b
    :step/team {:size 1 :strategy :wave/replicate :providers [{:profile/ref :cheap-builder}]}
    :step/action {:action/kind :team-dispatch}}
   {:step/id :c :step/needs [:a :b]
    :step/team {:size 1 :strategy :wave/replicate :providers [{:profile/ref :cheap-builder}]}
    :step/action {:action/kind :team-dispatch}}])

(deftest a-non-linear-dag-emits-one-call-per-wave
  (let [m   (assoc bugfix-card :flow/steps two-independent-steps)
        r   (cc/compile-team m card {:known-verbs known})
        ast (:ok r)]
    (is (result/ok? r) (pr-str (when-not (result/ok? r) (:errors r))))
    (is (ir/valid? ast))
    (is (= 3 (count (:wf/children ast))) "three waves, not two")
    (is (every? #(= 1 %) (leaf-counts ast))
        "a-par is sequential: no wave holds two dispatch calls")
    (is (every? #(= :wf.op/par (:wf/op %)) (:wf/children ast)))
    (is (= {:waves 3
            :steps [[{:step/id :a :verb :method/ling-wave :phase :a}]
                    [{:step/id :b :verb :method/ling-wave :phase :b}]
                    [{:step/id :c :verb :method/ling-wave}]]}
           (cc/compiled-summary ast)))))

(deftest the-feature-example-is-five-waves-of-one-call
  (let [ast (:ok (cc/compile-team feature-card card {:known-verbs known}))]
    (is (= 5 (count (:wf/children ast))))
    (is (every? #(= 1 %) (leaf-counts ast)))))

;; =============================================================================
;; Finding (5): validate-manifest is total
;; =============================================================================

(deftest validate-manifest-never-throws-on-a-malformed-gate-port
  (doseq [ports [{nil :land} {"ok" :land} {1 :land} [:approved :land] "x" nil
                 {:approved nil} {:approved :ghost}]]
    (let [m (assoc-in feature-card [:flow/steps 3 :step/gate :gate/ports] ports)]
      (is (map? (cc/validate-manifest m {:card card :known-verbs known}))
          (pr-str ports)))))

(def gen-junk
  (gen/one-of [(gen/elements [nil 1 "x" :kw [] {} true false])
               (gen/vector (gen/elements [nil 1 "x" :kw]) 0 3)
               (gen/map (gen/elements [nil :a "b" 1]) gen/any)]))

(defspec validate-manifest-never-throws 200
  (prop/for-all [junk gen-junk]
    (let [m (-> feature-card
                (assoc-in [:flow/steps 3 :step/gate :gate/ports :approved] junk)
                (assoc-in [:flow/steps 1 :step/team :size] junk)
                (assoc :flow/limits junk))]
      (map? (cc/validate-manifest m {:card card :known-verbs known})))))

(defspec compile-team-never-throws 120
  (prop/for-all [junk gen-junk]
    (let [m (-> bugfix-card
                (assoc :flow/limits junk)
                (assoc-in [:flow/steps 0 :step/action :job/template] junk))
          r (cc/compile-team m card {:known-verbs known})]
      (or (result/ok? r) (result/err? r)))))

;; =============================================================================
;; Finding (8): the :wave/zip rule; finding (9): manifest-hash
;; =============================================================================

(deftest zip-needs-one-task-per-member
  (testing ":size 0 is refused by the schema"
    (is (not (cs/valid (assoc-in bugfix-card [:flow/steps 0 :step/team]
                                {:size 0 :strategy :wave/zip
                                 :providers [{:profile/ref :cheap-builder}]})))))
  (testing "zip with no providers is refused"
    (let [m (assoc-in bugfix-card [:flow/steps 0 :step/team :providers] [])
          v (cc/validate-manifest m {:card card :known-verbs known})]
      (is (not (:valid? v)))
      (is (some #(contains? #{:flow/schema :team/zip-needs-member} (:error %)) (:errors v)))))
  (testing "zip with one task per member passes and compiles one prompt each"
    (let [m  (assoc-in bugfix-card [:flow/steps 0 :step/team]
                       {:size 2 :strategy :wave/zip :roles [:builder]
                        :providers [{:profile/ref :cheap-builder :count 2}]})
          r  (cc/compile-team m card {:known-verbs known})
          args (-> (:ok r) :wf/children first :wf/children first :wf/args)]
      (is (result/ok? r) (pr-str (when-not (result/ok? r) (:errors r))))
      (is (= 2 (count (:tasks args))))
      (is (= 2 (count (:providers args)))))))

(deftest manifest-hash-is-a-function-of-value
  (let [m1 (cs/load-manifest :bugfix)
        m2 (into (array-map) (reverse (seq m1)))
        m3 (assoc m1 :flow/title "A different title")]
    (is (= (cc/manifest-hash m1) (cc/manifest-hash m2))
        "two equal manifests in different key order hash the same")
    (is (not= (cc/manifest-hash m1) (cc/manifest-hash m3)))))

;; =============================================================================
;; Phase normalisation and phase-agents precedence
;; =============================================================================

(deftest phase-is-normalised-to-a-lower-case-keyword
  (testing "risk 10: \"IMPLEMENT\" and :implement are one phase"
    (let [m (-> feature-card
                (assoc-in [:flow/steps 1 :step/phase] "IMPLEMENT")
                (update :flow/agents #(into {} (map (fn [[k v]]
                                                      [(keyword (str/upper-case (name k))) v])) %)))]
      (is (:valid? (cc/validate-manifest m {:profiles profiles :card card :known-verbs known}))
          "an upper-case phase in :flow/agents must not miss the step's phase")
      (let [ast (:ok (cc/compile-team m card {:profiles profiles :known-verbs known}))]
        (is (= :implement (-> ast :wf/children second :wf/children first :wf/args :phase)))))))

(deftest a-card-phase-agent-steers-the-team-without-editing-the-manifest
  (let [card'    (assoc card :card/phase-agents
                        {:implement {:provider :anthropic :model "sonnet-4.6" :effort :high}})
        ast      (:ok (cc/compile-team feature-card card' {:profiles profiles :known-verbs known}))
        providers (get-in (second (:wf/children ast)) [:wf/children 0 :wf/args :providers])]
    (is (= 3 (count providers)))
    (is (every? #(= :anthropic (:provider %)) providers) "the card beat the profile")
    (is (every? #(= "sonnet-4.6" (:model %)) providers))
    (testing "without the card override the profile resolves"
      (let [ast2 (:ok (cc/compile-team feature-card card {:profiles profiles :known-verbs known}))]
        (is (every? #(= :venice (:provider %))
                    (get-in (second (:wf/children ast2)) [:wf/children 0 :wf/args :providers]))))))
  (testing "an inline member on the step beats the card"
    (let [m (assoc-in bugfix-card [:flow/steps 0 :step/team :providers]
                      [{:profile/ref :cheap-builder :provider :moonshot :model "kimi-k3"}])
          card' (assoc card :card/phase-agents {:fix {:provider :venice :model "x"}})
          ast (:ok (cc/compile-team m card' {:known-verbs known}))]
      (is (= :moonshot (-> ast :wf/children first :wf/children first :wf/args :providers first :provider))))))

;; =============================================================================
;; Generative: every emitted verb resolvable + round-trip
;; =============================================================================

(def gen-phase (gen/elements [:plan :implement :review :qa :land :triage]))

(def gen-step
  (gen/fmap
   (fn [[id phase size strategy team?]]
     (if team?
       {:step/id id :step/phase phase
        :step/team {:size size :strategy strategy
                    :providers [{:profile/ref :cheap-builder :count size}]}
        :step/action {:action/kind :team-dispatch}}
       {:step/id id :step/phase phase :step/action {:action/kind :fx :verb :db}}))
   (gen/tuple (gen/elements [:a :b :c :d]) gen-phase (gen/choose 1 3)
              (gen/elements [:wave/replicate :wave/spread :wave/zip]) gen/boolean)))

(def gen-manifest
  (gen/fmap (fn [[type steps]]
              {:flow/type type :flow/version 1
               :flow/limits {:max-lings 40}
               :flow/predicates [:ok?]
               :flow/steps steps})
            (gen/tuple (gen/elements [:feature :bugfix :triage])
                       (gen/vector gen-step 1 5))))

(defn- uniq-ids
  "Give every step a distinct id (no needs), whatever the generator produced."
  [m]
  (update m :flow/steps
          (fn [steps]
            (vec (map-indexed
                  (fn [i st] (-> st
                                 (assoc :step/id (keyword (str (name (:step/id st)) i)))
                                 (dissoc :step/needs)))
                  steps)))))

(defspec every-emitted-verb-is-resolvable-by-live-known 150
  ;; risk 3, generative: whatever a manifest declares, the compiled AST's verbs
  ;; pass author/validate-ast against the production live-known set, and the AST
  ;; renders through parse unchanged.
  (prop/for-all [m gen-manifest]
    (let [r   (cc/compile-team (uniq-ids m) card {:known-verbs known})
          ast (:ok r)]
      (if (result/err? r)
        true
        (and (ir/valid? ast)
             (result/ok? (author/validate-ast ast known))
             (= (ir/render ast) (ir/render (ir/parse (ir/render ast))))
             (every? #(= 1 (count (:wf/children %))) (:wf/children ast)))))))

(defspec a-compiled-manifest-always-has-a-verb-the-known-set-admits 150
  (prop/for-all [m gen-manifest]
    (let [r   (cc/compile-team (uniq-ids m) card {:known-verbs known})]
      (if (result/ok? r)
        (let [verbs (:verbs (author/ast-refs (:ok r)))]
          (and (every? #(contains? (:verbs known) %) verbs)
               (not-any? #(= :fx/gate.human %) verbs)))
        true))))

;; =============================================================================
;; Goldens — the three section 5 examples, render()ed
;; =============================================================================

(def ^:private golden-dir "test/hive_workflows/cardflow/golden")

(def ^:dynamic *update-golden*
  "Bind true (or set CARDFLOW_UPDATE_GOLDEN=1) to rewrite golden files from the
   current output. Review the diff: the golden is the spec."
  false)

(defn- golden
  [name actual]
  (let [f (io/file golden-dir name)]
    (when (or *update-golden* (= "1" (System/getenv "CARDFLOW_UPDATE_GOLDEN")))
      (io/make-parents f)
      (spit f actual))
    (is (.isFile f) (str "golden file missing: " f " (run with CARDFLOW_UPDATE_GOLDEN=1)"))
    (when (.isFile f)
      (is (= (slurp f) actual) (str "golden mismatch: " name)))))

(defn- render-example [manifest]
  (pr-str (ir/render (:ok (cc/compile-team manifest card {:known-verbs known})))))

(deftest feature-example-golden
  (golden "feature_card.edn" (render-example feature-card)))

(deftest bugfix-example-golden
  (golden "bugfix_card.edn" (render-example bugfix-card)))

(deftest triage-example-golden
  (golden "triage_card.edn" (render-example triage-card)))
