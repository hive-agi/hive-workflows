(ns hive-workflows.cardflow.schema
  "Value objects of a CARDFLOW: the one EDN document per card type that says
   what happens on a card of that type (steps, per-step teams, gates, artifacts,
   card-triple evidence, triggers).

   WHY `cardflow` AND NOT `team`. hive-workflows already owns a deliberating
   TEAM addon (hive.workflows.team: ballot, decide, deliberate, host, prompt,
   report, schema, store, tally; the `team` command group; teams under
   resources/hive_workflows/teams/*.edn) whose :team/* keys mean personas,
   rounds and a voting rule. A cardflow's step team is a wave of ling members.
   The two objects share nothing, so they share no namespace, no key prefix and
   no directory: a cardflow's keys are :flow/* (and :step/* for a step), its
   manifests live under resources/hive_workflows/cardflows/<type>.edn, and this
   namespace never reads or writes teams/ (the existing team store never reads
   cardflows/ either — `load-manifest` reads ONLY the cardflows directory).

   Shape (see `resources/hive_workflows/cardflows/feature.edn`):

     {:flow/type :feature :flow/version 1 :flow/title \"Feature card\"
      :flow/match {:tags [\"feature\"]}
      :flow/card {:move {:review :inreview} :establishes [\"tests-green\"]}
      :flow/agents {:plan {:profile/ref :frontier-planner}}
      :flow/limits {:max-lings 8 :max-budget-usd 40}
      :flow/steps [{:step/id :plan :step/phase :plan
                    :step/team {:size 1 :strategy :wave/replicate
                                :providers [{:profile/ref :frontier-planner}]}
                    :step/action {:action/kind :team-dispatch}}]}

   Every map the design calls closed is closed here: an unknown key is a schema
   error, not data that quietly rides along. The cross-field invariants (unique
   step ids, known needs, acyclic, providers x count == :size, gate ports,
   :flow/limits, verb resolvability) live in hive-workflows.cardflow.compile's
   validate-manifest."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; EDN-printable values
;;; ===========================================================================
;;; :wf/args must be EDN-printable: no bare symbols, no fns (a fn prints as
;;; #function[...] and the AST stops being data a reviewer can read). Everything
;;; these schemas accept is a value, never code.

(defn edn-printable?
  "True when `x` is plain EDN data: nil, a boolean, a number, a string, a
   keyword, a char, or a collection of those. A symbol, a fn, a regex, a class
   or any other object is not."
  [x]
  (cond
    (nil? x)     true
    (boolean? x) true
    (number? x)  true
    (string? x)  true
    (keyword? x) true
    (char? x)    true
    (map? x)     (every? (fn [[k v]] (and (edn-printable? k) (edn-printable? v))) x)
    (coll? x)    (every? edn-printable? x)
    :else        false))

(def EdnValue
  "A value that survives an EDN round-trip: a symbol, a fn or any other object
   with no EDN printing is refused."
  [:fn {:error/message "must be EDN-printable (no symbols, no fns)"} edn-printable?])

;;; ===========================================================================
;;; Scalars
;;; ===========================================================================

(def Phase
  "An OPEN phase keyword: the join key with a card's :phase-agents. A non-blank
   string is accepted too and normalised to a lower-case keyword by
   hive-workflows.cardflow.compile/normalise-phase."
  [:or [:keyword {:gen/elements [:plan :implement :review :qa :land :triage]}]
   [:string {:min 1}]])

(def StepId [:keyword])

(def ProfileRef
  "A reference to a named profile kept elsewhere (a memory entry, config)."
  [:map {:closed true}
   [:profile/ref [:or :keyword [:string {:min 1}]]]])

(def ArtifactPath
  [:string {:min 1 :gen/elements ["plans/{card-id}-plan.md"]}])

(def Role [:enum :planner :builder :reviewer :adversary :triage :landing])

;;; ===========================================================================
;;; One wave member (the ling-wave provider spec + the team-only :role)
;;; ===========================================================================

(def Member
  "One wave member. The shape hive-agent.swarm.wave-params coerces, plus the
   team-only :role. A :profile/ref resolves to a Member before compile; an
   inline member overrides every profile field it names."
  [:and
   [:map {:closed false}
    [:profile/ref     {:optional true} [:or :keyword [:string {:min 1}]]]
    [:provider        {:optional true} [:or :keyword [:tuple :keyword :keyword]]]
    [:model           {:optional true} :string]
    [:auth            {:optional true} [:enum :oauth :api-key]]
    [:profile         {:optional true} :string]
    [:tier            {:optional true} [:enum :cheap :frontier]]
    [:effort          {:optional true} :keyword]
    [:presets         {:optional true} [:vector :string]]
    [:role            {:optional true} Role]
    [:title           {:optional true} :string]
    [:context         {:optional true} [:enum :fresh :resume :handover]]
    [:count           {:optional true} [:int {:min 1 :max 16}]]
    [:turn-budget     {:optional true} [:map-of :keyword EdnValue]]
    [:token-budget    {:optional true} [:int {:min 0}]]
    [:fallback-models {:optional true} [:vector :string]]
    [:max-budget-usd  {:optional true} [:or :int :double]]
    [:cwd             {:optional true} :string]]
   [:fn {:error/message "a member must name a provider, a model, or a profile ref"}
    (fn [m] (or (:profile/ref m) (:provider m) (:model m)))]])

;;; ===========================================================================
;;; Fan-in
;;; ===========================================================================

(def FanIn
  [:multi {:dispatch :fan-in/kind}
   [:collect-all [:map {:closed true} [:fan-in/kind [:= :collect-all]]]]
   [:any         [:map {:closed true} [:fan-in/kind [:= :any]]]]
   [:quorum      [:map {:closed true}
                  [:fan-in/kind [:= :quorum]]
                  [:fan-in/quorum [:or [:int {:min 1}] [:enum :majority :unanimous]]]]]
   [:consensus   [:map {:closed true}
                  [:fan-in/kind [:= :consensus]]
                  [:fan-in/quorum [:or [:int {:min 1}] [:enum :majority :unanimous]]]
                  [:fan-in/signal {:optional true} [:enum :agora :tags :report]]
                  [:fan-in/verdict-tags {:optional true} [:map-of :keyword :string]]]]])

;;; ===========================================================================
;;; A step's TEAM: N wave members
;;; ===========================================================================
;;; Keys inside :step/team are UNQUALIFIED on purpose: :team/size and friends
;;; would read as the deliberating-team vocabulary (hive-workflows.team.schema)
;;; and mean something else. Inside a :step/team map there is no ambiguity.

(def StepTeam
  "The step's wave: N members. The expanded :providers (each entry repeated
   :count times) must number :size when :size is given — a cross-field
   invariant checked by validate-manifest."
  [:map {:closed true}
   [:size       {:optional true} [:int {:min 1 :max 16}]]
   [:strategy   {:optional true} [:enum :wave/replicate :wave/spread :wave/zip]]
   [:providers  [:vector {:min 1} Member]]
   [:roles      {:optional true} [:vector Role]]
   [:fan-in     {:optional true} FanIn]
   [:from-analysis {:optional true} :boolean]
   [:deadline   {:optional true} [:map
                                  [:timeout-ms {:optional true} :int]
                                  [:deadline-policy {:optional true} [:enum :fixed :sliding]]
                                  [:max-wall-ms {:optional true} :int]]]
   [:allow-shared-profile {:optional true} :boolean]])

;;; ===========================================================================
;;; A gate
;;; ===========================================================================

(def Gate
  "A step's gate. :gate/ports is KEYWORD-keyed (a port name is a keyword, never
   nil: a nil port used to reach (name port) and throw); a port TARGET is a step
   id or :hold."
  [:multi {:dispatch :gate/kind}
   [:human
    [:map {:closed true}
     [:gate/kind [:= :human]]
     [:gate/question {:optional true} :string]
     [:gate/ports {:optional true} [:map-of :keyword [:or :keyword [:string {:min 1}]]]]
     [:gate/approvers {:optional true} [:map
                                        [:users {:optional true} [:vector :string]]
                                        [:roles {:optional true} [:vector :keyword]]]]
     [:gate/policy  {:optional true} [:or [:enum :any :all] [:map [:min :int]]]]
     [:gate/timeout-ms {:optional true} :int]
     [:gate/notify {:optional true} [:map
                                     [:channel [:enum :inbox :slack :telegram :email]]
                                     [:target {:optional true} :string]]]]]
   [:evidence
    [:map {:closed true}
     [:gate/kind [:= :evidence]]
     [:gate/establishes [:vector [:map
                                  [:check :string]
                                  [:kind {:optional true} :keyword]
                                  [:level {:optional true} :keyword]]]]
     [:gate/on-fail {:optional true} [:enum :hold :todo :rerun]]]]
   [:verdict
    [:map {:closed true}
     [:gate/kind [:= :verdict]]
     [:gate/check :string]
     [:gate/ports {:optional true} [:map-of :keyword [:or :keyword [:string {:min 1}]]]]]]])

;;; ===========================================================================
;;; One step
;;; ===========================================================================

(def Action
  "What the step runs. :verb of :fx is a BARE keyword: `default-dispatch-fx`
   strips `:fx/x` back to `:x`, so only an fx id with no namespace of its own
   round-trips. Whether that id is actually registered is checked against the
   known-verb set by validate-manifest (a schema cannot know the registry)."
  [:multi {:dispatch :action/kind}
   [:team-dispatch [:map {:closed true} [:action/kind [:= :team-dispatch]]]]
   [:belt-run  [:map {:closed true}
                [:action/kind [:= :belt-run]]
                [:job/template [:map-of :keyword EdnValue]]
                [:job/files {:optional true} [:vector :string]]]]
   [:belt-land [:map {:closed true}
                [:action/kind [:= :belt-land]]
                [:auto {:optional true} [:map-of :keyword :int]]]]
   [:dag-wave  [:map {:closed true}
                [:action/kind [:= :dag-wave]]
                [:board-wide? {:optional true} :boolean]]]
   [:goal      [:map {:closed true}
                [:action/kind [:= :goal]]
                [:materialize? {:optional true} :boolean]]]
   [:fx        [:map {:closed true}
                [:action/kind [:= :fx]]
                [:verb [:keyword]]
                [:args {:optional true} [:map-of :keyword EdnValue]]]]])

(def Step
  [:map {:closed true}
   [:step/id        StepId]
   [:step/phase     {:optional true} Phase]
   [:step/needs     {:optional true} [:vector StepId]]
   [:step/team      {:optional true} StepTeam]
   [:step/gate      {:optional true} Gate]
   [:step/action    {:optional true} Action]
   [:step/context   {:optional true} [:enum :fresh :resume :handover]]
   [:step/consume   {:optional true} [:vector [:tuple StepId :keyword]]]
   [:step/out       {:optional true} [:map
                                      [:claim {:optional true} :string]
                                      [:artifact {:optional true} ArtifactPath]
                                      [:keys {:optional true} [:vector EdnValue]]]]
   [:step/retry     {:optional true} [:map
                                      [:max [:int {:min 0}]]
                                      [:on [:vector :keyword]]]]
   [:step/when      {:optional true} [:keyword]]])

;;; ===========================================================================
;;; A trigger: what CREATES a card of this type
;;; ===========================================================================

(def Trigger
  "A :cron trigger's due-ness is computed in its own zone, so :trigger/tz is
   required (checked by validate-manifest), never assumed server-local."
  [:map {:closed true}
   [:trigger/id :keyword]
   [:trigger/kind [:enum :cron :webhook :pr :rss :await-source]]
   [:trigger/cron {:optional true} [:string {:min 1}]]
   [:trigger/tz {:optional true} [:string {:min 1}]]
   [:trigger/card [:map-of :keyword EdnValue]]
   [:trigger/dedup {:optional true} [:map [:key {:optional true} :string]]]
   [:trigger/limit {:optional true} [:map
                                     [:max-concurrent {:optional true} [:int {:min 1}]]
                                     [:on-miss {:optional true} [:enum :skip :catch-up]]]]
   [:trigger/enabled {:optional true} :boolean]
   [:trigger/repo {:optional true} :string]
   [:trigger/on {:optional true} [:vector :keyword]]
   [:trigger/when {:optional true} [:map-of :keyword EdnValue]]
   [:trigger/secret-ref {:optional true} :string]])

;;; ===========================================================================
;;; The manifest
;;; ===========================================================================

(def Limits
  "The spend ceiling. At least one of :max-lings or :max-budget-usd must be
   named: `{}` is not a ceiling and is refused by validate-manifest."
  [:and
   [:map {:closed true}
    [:max-lings {:optional true} [:int {:min 1}]]
    [:max-budget-usd {:optional true} [:or :int :double]]
    [:max-concurrent {:optional true} [:int {:min 1}]]]
   [:fn {:error/message ":flow/limits must name at least one ceiling (:max-lings or :max-budget-usd)"}
    (fn [l] (and (map? l) (or (some? (:max-lings l)) (some? (:max-budget-usd l)))))]])

(def Cardflow
  "One EDN document per card type. :flow/limits is optional in the schema and
   REQUIRED by validate-manifest (a manifest without a spend ceiling is
   refused)."
  [:map {:closed true}
   [:flow/type :keyword]
   [:flow/version [:= 1]]
   [:flow/title {:optional true} :string]
   [:flow/description {:optional true} :string]
   [:flow/match {:optional true} [:map
                                  [:tags {:optional true} [:vector :string]]
                                  [:task-type {:optional true} :string]]]
   [:flow/card {:optional true} [:map
                                 [:move {:optional true} [:map-of :keyword [:or :keyword :string]]]
                                 [:requires {:optional true} [:vector EdnValue]]
                                 [:establishes {:optional true} [:vector EdnValue]]
                                 [:sha {:optional true} EdnValue]]]
   [:flow/artifacts {:optional true} [:map-of :keyword ArtifactPath]]
   [:flow/agents {:optional true} [:map-of Phase Member]]
   [:flow/predicates {:optional true} [:vector :keyword]]
   [:flow/ontology {:optional true} [:map-of :keyword EdnValue]]
   [:flow/steps [:vector {:min 1} Step]]
   [:flow/triggers {:optional true} [:vector Trigger]]
   [:flow/limits {:optional true} Limits]])

(defn valid
  "True when `manifest` conforms to the Cardflow value objects (the structural
   value objects; the cross-field invariants live in
   hive-workflows.cardflow.compile/validate-manifest)."
  [manifest]
  (m/validate Cardflow manifest))

(defn explain
  "malli's explain of an invalid Cardflow, nil when it conforms."
  [manifest]
  (m/explain Cardflow manifest))

;;; ===========================================================================
;;; Where a manifest lives: resources/hive_workflows/cardflows/<type>.edn
;;; ===========================================================================
;;; NEVER teams/. The existing team store (hive-workflows.team.store) owns
;;; resources/hive_workflows/teams/ and would read a manifest written there as a
;;; deliberating team — list-teams answers a garbage entry and load-team errors.
;;; This namespace resolves ONE directory, and `manifest-path` refuses any type
;;; that would land outside it.

(def dir
  "The ONE directory a cardflow manifest is read from: a resource path, never
   teams/."
  "hive_workflows/cardflows")

(def teams-dir
  "The directory the deliberating-team store owns. Named here only so a test can
   assert a cardflow never lands in it."
  "hive_workflows/teams")

(defn- safe-type
  "`type` as a file stem: nil when it is not a plain keyword name (no slash, no
   dots, nothing that could escape the directory)."
  [type]
  (when-let [t (cond (keyword? type) (name type)
                     (string? type)  type
                     :else           nil)]
    (when (re-matches #"[a-z0-9][a-z0-9_-]*" (str t))
      (str t))))

(defn manifest-path
  "The resource path of the manifest for `type`: hive_workflows/cardflows/<type>.edn.
   Returns nil when `type` is not a plain name (a type of `../teams/feature`
   never resolves). Pure."
  [type]
  (when-let [t (safe-type type)]
    (str dir "/" t ".edn")))

(defn read-manifest
  "Read the manifest for `type` from the classpath (resources/hive_workflows/
   cardflows/<type>.edn). A map on your filesystem is NOT read: the file has to
   be on the classpath to count as a manifest. Returns {:ok manifest} or
   {:error :cardflow/not-found|:cardflow/unreadable} (never a throw)."
  [type]
  (let [p (manifest-path type)]
    (if-not p
      {:error :cardflow/bad-type :type type}
      (if-let [url (io/resource p)]
        (if-let [m (try (edn/read-string (slurp url))
                        (catch Throwable _ ::unreadable))]
          (if (= ::unreadable m)
            {:error :cardflow/unreadable :path p}
            (if (valid m)
              {:ok m}
              {:error :cardflow/invalid :path p :explain (explain m)}))
          {:error :cardflow/unreadable :path p})
        {:error :cardflow/not-found :path p}))))

(defn load-manifest
  "The validated manifest for `type`, or nil when it is absent or invalid.
   `read-manifest` carries the reason."
  [type]
  (:ok (read-manifest type)))

(defn manifest-types
  "The type names whose manifest resource the classpath holds, sorted. Reads the
   cardflows directory only."
  []
  (let [url (io/resource dir)]
    (if-not url
      []
      (let [f (io/file url)]
        (if (.isDirectory f)
          (->> (.listFiles f)
               (keep (fn [x] (let [n (.getName x)]
                               (when (str/ends-with? n ".edn") (subs n 0 (- (count n) 4))))))
               sort
               vec)
          [])))))

(def keepalive
  "Shapes this namespace publishes for other namespaces and tests to name."
  {:cardflow Cardflow :step Step :step-team StepTeam :member Member :gate Gate
   :action Action :trigger Trigger :limits Limits :fan-in FanIn :edn-value EdnValue})
