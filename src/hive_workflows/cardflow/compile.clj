(ns hive-workflows.cardflow.compile
  "Cardflow -> wf-IR. PURE: no dispatch, no store read, no spawn, no throw.

   A cardflow is the one EDN document per card type (hive-workflows.cardflow.schema;
   manifests under resources/hive_workflows/cardflows/<type>.edn, NEVER teams/).
   `compile-team` lowers it for a card onto the hive-contracts.workflow.ast smart
   constructors:

     (seq {} [ (par {} (call …)) (par {} (call …)) … ])

   SHAPE, and why. Kahn waves over :step/needs (hive-workflows.dag/kahn-waves)
   order the steps, and EVERY step becomes its OWN sequential wave holding ONE
   call. `a-par` in algebra.eval is `(mapv #(descend % ctx) children)` —
   sequential, and siblings share the incoming ctx — so a par holding two
   dispatch calls is a lie about concurrency. Fan-out lives inside the one
   :method/* call (three providers in one :method/ling-wave), which is where the
   concurrency actually is.

   A step with :step/when compiles to a :wf.op/gate wrapping its call: the
   predicate branches then-branch = the call, else-branch = absent (a skipped
   step is ok nil, and the following steps still see the run's ctx).

   ACTION KIND -> VERB (the closed set of core method keys):

     :team-dispatch -> :method/ling-wave   (a step/team is required)
     :belt-run      -> :method/forge-belt
     :belt-land     -> :method/forge-belt
     :dag-wave      -> :method/dag-wave
     :goal          -> :method/saa
     :fx            -> :fx/<the action's bare :verb>

   WHICH VERBS ARE ALLOWED is not assumed: `validate-manifest` takes the
   resolvable verb set (`:known-verbs`; author/live-known's `:verbs` in
   production) and refuses any verb outside it. The core method keys are always
   admitted because the compiler emits them and they are core. Absent a
   `:known-verbs` set, NO :fx verb is admitted — fail-closed, so a compiled AST
   can never contain a reference `author/validate-ast` would reject.

   THE HUMAN GATE, first cut (Q3): the card's `inreview` status plus the belt's
   approve/reject. A gate step compiles to ONE :method/forge-belt leaf carrying
   the gate's data and :gate/interim :card-move, not to a parked awaiter that
   nothing fires and not to an :fx verb (no gate fx id is registered yet).

   INTERPOLATION is a pure single-pass string substitution over `{card.*}`
   placeholders, done at compile time from the card's read fields. A
   placeholder the card cannot supply is LEFT VERBATIM (`{review.verdict}` is a
   RUN-time value the fan-in publishes); a card VALUE containing a brace is
   never re-expanded (one pass). `:wf/args` stays EDN-printable: the schema
   refuses symbols and fns, and nothing here introduces one.

   WHAT THE ARGS ARE FOR. There is no runtime consumer for the compiled args in
   this card: ForgeBeltStrategy dispatches (:resources opts) and ignores the
   plan, and :fan-in / :phase / :gate/* are read nowhere outside this namespace.
   That is EXPECTED at this stage — C2 (TEAM-DISPATCH) is the adapter that reads
   them — and is recorded here so nobody mistakes the data shape for a wired
   dispatch."
  (:require [clojure.string :as str]
            [hive-dsl.result :as result]
            [malli.core :as m]
            [hive-workflows.dag :as dag]
            [hive-workflows.ir :as ir]
            [hive-workflows.cardflow.schema :as s]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; Phase keyword — ONE spelling (risk 10)
;;; ===========================================================================

(defn normalise-phase
  "`p` as a lower-case keyword: :Plan, \"PLAN\" and :plan all read :plan. nil
   stays nil; anything else is returned unchanged so the schema refuses it."
  [p]
  (cond
    (nil? p)                  nil
    (keyword? p)              (keyword (str/lower-case (name p)))
    (and (string? p)
         (not (str/blank? p))) (keyword (str/lower-case p))
    :else                     p))

;;; ===========================================================================
;;; Card fields and single-pass {placeholder} interpolation
;;; ===========================================================================

(def ^:private placeholder-re
  #"\{([^{}]+)\}")

(defn placeholders
  "The placeholder keys `s` names: (placeholders \"a{b}c{d}\") -> #{\"b\" \"d\"}."
  [s]
  (if (string? s) (set (map second (re-seq placeholder-re s))) #{}))

(defn interpolation-env
  "The compile-time substitution table for `card` and `manifest`. Only keys the
   card actually supplies are present."
  [manifest card]
  (let [v (fn [k] (let [x (get card k)]
                    (when (some? x)
                      (let [s (str x)] (when-not (str/blank? s) s)))))]
    (into {}
          (remove (comp nil? val))
          {"card-id"     (v :card/id)
           "card.id"     (v :card/id)
           "card.repo"   (v :card/repo)
           "card.verify" (v :card/verify)
           "card.title"  (v :card/title)
           "card.branch" (v :card/branch)
           "card.status" (v :card/status)
           "card.type"   (v :card/type)
           "card.date"   (v :card/date)
           "date"        (v :card/date)
           "project"     (v :card/project)
           "flow.type"   (some-> (:flow/type manifest) name)
           "team.type"   (some-> (:flow/type manifest) name)})))

(defn interpolate-string
  "Substitute every `{key}` in `s` from `env` in ONE pass. A key absent from
   `env` is left as written, and a substituted VALUE is never scanned again —
   a card whose :card/repo is \"{card.verify}\" keeps that brace verbatim rather
   than becoming the verify command. Pure."
  [s env]
  (if (str/includes? s "{")
    (str/replace s placeholder-re
                 (fn [[whole k]] (if-let [v (get env k)] v whole)))
    s))

(defn interpolate
  "Substitute `{key}` through any nested EDN value: strings, vectors, sets and
   map VALUES (map keys are structure, never interpolated). Everything else is
   returned as it is. Pure."
  [x env]
  (cond
    (string? x) (interpolate-string x env)
    (map? x)    (into (empty x) (map (fn [[k v]] [k (interpolate v env)])) x)
    (vector? x) (mapv #(interpolate % env) x)
    (list? x)   (apply list (map #(interpolate % env) x))
    (set? x)    (into #{} (map #(interpolate % env)) x)
    :else       x))

;;; ===========================================================================
;;; Member resolution — §3.3 precedence
;;; ===========================================================================
;;; A card is MORE specific than the manifest and LESS specific than an inline
;;; member on the step. Least specific first, each layer overriding the rest:
;;;
;;;   manifest :flow/agents[phase]     the manifest's default for the phase
;;;   the step's :profile/ref          the manifest's default for THIS step
;;;   the card's :phase-agents[phase]  the operator steered THIS card
;;;   the member's own inline fields   hard-coded on the step
;;;
;;; `profiles` is the caller's resolution table {ref -> Member}. Absent a
;;; profile store an unresolved :profile/ref is kept verbatim (compile is total);
;;; validate-manifest is where an unknown profile is loud.

(defn- keyword-keys [m]
  (if (map? m) (into {} (map (fn [[k v]] [(if (string? k) (keyword k) k) v])) m) m))

(defn card-phase-agent
  "The card's :phase-agents entry for `phase`, keys normalised, or nil."
  [card phase]
  (let [pa (keyword-keys (or (:card/phase-agents card) (:phase-agents card)))]
    (when (and phase (map? pa))
      (get (into {} (map (fn [[k v]] [(normalise-phase k) v])) pa)
           (normalise-phase phase)))))

(defn manifest-agents
  "The manifest's :flow/agents with phase keys normalised to lower-case."
  [manifest]
  (into {} (map (fn [[k v]] [(normalise-phase k) v])) (:flow/agents manifest)))

(def ^:private identity-keys
  "The keys that say WHO a member is. A layer naming a :provider or a :model is
   a complete member spec and replaces a less specific member's identity keys."
  [:provider :model :auth :profile :tier :effort :presets
   :turn-budget :token-budget :fallback-models :max-budget-usd])

(defn- merge-layer
  [acc layer]
  (cond
    (nil? layer) acc
    (or (:provider layer) (:model layer))
    (merge (apply dissoc acc identity-keys) layer)
    :else (merge acc layer)))

(defn- layer-of
  "One precedence layer with its :profile/ref resolved against `profiles` when
   known. An unresolved ref stays in the map: it is the only identity it has."
  [m profiles]
  (when (map? m)
    (let [ref    (get m :profile/ref)
          base   (when (and ref (contains? profiles ref)) (get profiles ref))
          inline (dissoc m :profile/ref :count)]
      (cond
        base         (merge (dissoc base :profile/ref :count) inline)
        (seq inline) (merge m inline)
        ref          m
        :else        nil))))

(defn resolve-member
  "One wave member resolved to a concrete provider map by the §3.3 precedence.
   `:count` is dropped. Pure."
  [manifest card phase member profiles]
  (let [profiles (or profiles {})
        agent    (get (manifest-agents manifest) (normalise-phase phase))
        layers   [(layer-of agent profiles)
                  (when (get member :profile/ref) (layer-of member profiles))
                  (layer-of (card-phase-agent card phase) profiles)
                  (let [inline (dissoc member :profile/ref :count)]
                    (when (seq inline) inline))]
        m        (reduce merge-layer {} (remove nil? layers))
        ref      (get m :profile/ref)]
    (cond-> m
      (and ref (contains? profiles ref)) (dissoc :profile/ref))))

(defn expand-providers
  "The team's providers expanded by :count: each entry repeated its :count
   times (default 1)."
  [providers]
  (vec (mapcat (fn [p] (repeat (or (:count p) 1) (dissoc p :count))) providers)))

(defn- member-role
  "The Role keyword for member index `i`: the member's own :role, else the
   team's :roles cycled, else nil (a member with no declared role)."
  [team i member]
  (let [roles (vec (:roles team))]
    (or (:role member)
        (when (seq roles) (nth roles (mod i (count roles)))))))

(defn- role-name [role]
  (if role (name role) "member"))

;;; ===========================================================================
;;; Structural validation — total, pure, named rules
;;; ===========================================================================

(defn- explain-leaves
  "The leaf errors of a malli explain tree: [{:in [...] :value v}] flattened."
  [expl]
  (letfn [(walk [in node]
            (if-let [kids (seq (:errors node))]
              (mapcat #(walk (into in (:in %)) %) kids)
              [{:in in :value (:value node)}]))]
    (walk [] expl)))

(defn- schema-errors
  [manifest]
  (when-let [expl (m/explain s/Cardflow manifest)]
    (for [{:keys [in value]} (explain-leaves expl)]
      {:path    [:manifest (vec in)]
       :error   :flow/schema
       :message (str "invalid manifest at " (pr-str (vec in))
                     (when (some? value) (str ": " (pr-str value))))})))

(defn kahn-waves-of
  "Kahn waves over :step/needs as a vector of vectors of steps; nil on a cycle."
  [steps]
  (try
    (let [by-id (into {} (map (juxt :step/id identity)) steps)
          shaped (mapv (fn [st] {:id (:step/id st)
                                 :depends-on (vec (filter keyword? (:step/needs st)))})
                       steps)]
      (mapv (fn [w] (vec (keep (comp by-id :id) w))) (dag/kahn-waves shaped)))
    (catch Throwable _ nil)))

(defn- duplicate-id-errors [steps]
  (->> (map :step/id steps)
       frequencies
       (keep (fn [[id n]] (when (> n 1)
                            {:path [:flow/steps] :error :step/duplicate-id
                             :message (str "duplicate step id " id)})))))

(defn- step-ids [steps] (set (keep :step/id steps)))

(defn- unknown-need-errors [steps]
  (let [ids (step-ids steps)]
    (for [st steps, n (:step/needs st) :when (not (ids n))]
      {:path [:step (:step/id st) :step/needs] :error :step/unknown-need
       :message (str "step " (:step/id st) " needs unknown step " n)})))

(defn- consume-errors [steps]
  (let [ids (step-ids steps)]
    (for [st steps, [sid _k] (or (:step/consume st) []), :when (not (ids sid))]
      {:path [:step (:step/id st) :step/consume] :error :step/unknown-consumed-step
       :message (str "step " (:step/id st) " consumes unknown step " sid)})))

(defn- cycle-errors [steps]
  (when (and (seq steps) (nil? (kahn-waves-of steps)))
    [{:path [:flow/steps] :error :step/cycle
      :message "step graph has a dependency cycle"}]))

(defn- action-kind [st] (some-> st :step/action :action/kind))

(defn- action-errors [steps]
  (mapcat
   (fn [st]
     (let [a     (:step/action st)
           gate  (:step/gate st)
           kind  (some-> a :action/kind)]
       (cond-> []
         (and (nil? a) (nil? gate))
         (conj {:path [:step (:step/id st)] :error :step/missing-action
                :message (str "step " (:step/id st) " has neither :step/action nor :step/gate")})
         (and (= :team-dispatch kind) (nil? (:step/team st)))
         (conj {:path [:step (:step/id st) :step/team] :error :step/missing-team
                :message (str "step " (:step/id st)
                              " is :team-dispatch but declares no :step/team")}))))
   steps))

(defn- team-member-count
  "Members a step's team expands to."
  [team]
  (if (:providers team)
    (count (expand-providers (:providers team)))
    (:size team)))

(defn- team-errors
  "Invariants on a step's team: providers x count == :size when :size is given;
   :wave/zip (one task per member) requires exactly one task per member, which
   is the expanded member count; a team needs at least one resolvable member."
  [steps]
  (mapcat
   (fn [st]
     (if-let [t (:step/team st)]
       (let [n  (team-member-count t)
             sz (:size t)
             strategy (:strategy t)]
         (cond-> []
           (and sz n (not= n sz))
           (conj {:path [:step (:step/id st) :step/team :size]
                  :error :team/size-mismatch
                  :message (str "step " (:step/id st) ": providers x count = " n
                                " but :size = " sz)})
           (and (= strategy :wave/zip) (zero? (or n 0)))
           (conj {:path [:step (:step/id st) :step/team :strategy]
                  :error :team/zip-needs-member
                  :message (str "step " (:step/id st) ": :wave/zip needs one task per member")})
           (and (= strategy :wave/replicate) (> (or n 0) 1))
           (conj {:path [:step (:step/id st) :step/team :strategy]
                  :error :team/replicate-single-task
                  :message (str "step " (:step/id st) ": :wave/replicate carries ONE task for all "
                                n " members; a panel whose members differ is :wave/zip, and a "
                                "panel of identical members is :wave/replicate with :size 1 or "
                                ":wave/zip")})))
       []))
   steps))

(defn- gate-port-targets
  "Every [port target] pair of a gate's ports, total: a malformed port map yields
   nothing rather than throwing (the schema already refuses non-keyword ports)."
  [g]
  (let [ports (:gate/ports g)]
    (if (map? ports)
      (for [[p t] ports
            :when (and (keyword? p) (some? t))
            :let [target (if (string? t) (keyword t) t)]]
        [p target])
      [])))

(defn- gate-errors [steps]
  (let [ids (step-ids steps)
        ok? (fn [t] (or (= t :hold) (ids t)))]
    (mapcat
     (fn [st]
       (if-let [g (:step/gate st)]
         (for [[port target] (gate-port-targets g)
               :when (not (ok? target))]
           {:path [:step (:step/id st) :step/gate :gate/ports port]
            :error :gate/unknown-port
            :message (str "step " (:step/id st) ": gate port " (name port) " targets "
                          target ", which is neither a step nor :hold")})
         []))
     steps)))

(def core-verbs
  "The core method keys the compiler emits. Always resolvable (method/strategies)."
  #{:method/ling-wave :method/forge-belt :method/dag-wave :method/saa})

(defn- known-verbs
  "The resolvable verb set validation checks against: the caller's
   :known-verbs plus the core method keys. :known-verbs is a set of verbs, a
   MAP carrying :verbs (what author/live-known answers), or a fn answering
   either. Absent it no :fx verb is admitted (fail-closed)."
  [opts]
  (let [k (:known-verbs opts)
        ;; a map AND a set are both IFn, so resolve them before ever calling k
        k (cond (map? k) (:verbs k)
                (set? k) k
                (ifn? k) (k)
                :else    k)
        k (cond (map? k) (:verbs k)
                (set? k) k
                (ifn? k) (set (k))
                :else    k)]
    (if (set? k) (into core-verbs k) core-verbs)))

(defn- step-verb-of
  "The verb a step compiles to, or nil when it has none to name."
  [st]
  (let [k (action-kind st)
        v (some-> st :step/action :verb)]
    (cond
      (= k :fx)          (when (keyword? v) (keyword "fx" (name v)))
      k                  (get {:team-dispatch :method/ling-wave
                               :belt-run      :method/forge-belt
                               :belt-land     :method/forge-belt
                               :dag-wave      :method/dag-wave
                               :goal          :method/saa} k)
      (:step/gate st)    :method/forge-belt
      :else              nil)))

(defn- verb-errors
  "Every emitted verb must be resolvable: the compiled AST is persisted and
   authored, and an unresolvable reference dies at author time long after it was
   cheap to catch (risk 3)."
  [steps known]
  (mapcat
   (fn [st]
     (let [v (step-verb-of st)]
       (cond
         (and (= :fx (action-kind st)) (not (and (keyword? (:verb (:step/action st)))
                                                 (nil? (namespace (:verb (:step/action st)))))))
         [{:path [:step (:step/id st) :step/action :verb]
           :error :step/bad-fx-verb
           :message (str "step " (:step/id st) ": an :fx action's :verb must be a bare keyword "
                         "(e.g. :db); " (pr-str (:verb (:step/action st)))
                         " has no addressable spelling")}]
         (and v (not (known v)))
         [{:path [:step (:step/id st) :step/action]
           :error :step/unknown-verb
           :message (str "step " (:step/id st) ": verb " v " is not resolvable by the known-verb "
                         "set (supply :known-verbs, or register the action's fx id)")}]
         :else [])))
   steps))

(defn- limits-errors
  "Q10: a manifest without :flow/limits is refused, :flow/limits must name a
   ceiling (:max-lings or :max-budget-usd), and no wave may exceed :max-lings."
  [manifest waves]
  (let [limits (:flow/limits manifest)
        max-l  (:max-lings limits)]
    (concat
     (when (nil? limits)
       [{:path [:flow/limits] :error :flow/limits-missing
         :message "a manifest must declare :flow/limits (a manifest without a spend ceiling is refused)"}])
     (when (and (some? limits)
                (nil? (:max-lings limits))
                (nil? (:max-budget-usd limits)))
       [{:path [:flow/limits] :error :flow/limits-no-ceiling
         :message ":flow/limits must name at least one ceiling (:max-lings or :max-budget-usd)"}])
     (when (and max-l waves)
       (for [[i wave] (map-indexed vector waves)
             :let [total (apply + (map #(or (team-member-count (:step/team %)) 0) wave))]
             :when (> total max-l)]
         {:path [:flow/steps (mapv :step/id wave)] :error :flow/max-lings-exceeded
          :message (str "wave " i " declares " total " members, which exceeds "
                        ":flow/limits :max-lings " max-l)})))))

(defn- profile-errors
  "Every :profile/ref resolves when a resolution table is supplied (the same
   fail-loud rule author/live-known applies to verbs)."
  [manifest card opts]
  (let [profiles (:profiles opts)
        resolve-fn (:resolve-profile opts)]
    (when (or (seq profiles) (ifn? resolve-fn))
      (let [known? (fn [ref] (or (contains? profiles ref)
                                 (when (ifn? resolve-fn) (resolve-fn ref))))
            refs   (concat
                    (for [[phase m] (manifest-agents manifest)
                          :when (:profile/ref m)]
                      {:at [:flow/agents phase] :ref (:profile/ref m) :phase phase})
                    (for [st (:flow/steps manifest)
                          :let [phase (normalise-phase (:step/phase st))]
                          m (:providers (:step/team st))
                          :when (:profile/ref m)]
                      {:at [:step (:step/id st) :step/team :providers]
                       :ref (:profile/ref m) :phase phase})
                    (for [[phase m] (keyword-keys (or (:card/phase-agents card)
                                                      (:phase-agents card)))
                          :when (:profile/ref m)]
                      {:at [:card :phase-agents (normalise-phase phase)]
                       :ref (:profile/ref m) :phase (normalise-phase phase)}))]
        (for [{:keys [at ref phase]} refs
              :when (not (known? ref))]
          {:path at :error :flow/unknown-profile
           :message (str "unknown profile " ref " (phase " phase ")")})))))

(defn- unresolved-placeholders
  "Placeholders of VALUE that `env` cannot supply. A value that is not a string,
   or names no placeholder, yields none."
  [value env]
  (if (string? value)
    (set (remove env (placeholders value)))
    #{}))

(defn- job-template-errors
  "A :belt-run step's template must supply :job/repo and :job/verify after
   interpolating from the card. A placeholder the card cannot supply is an
   unresolved key (not a value), so a job is never dispatched with `{card.repo}`
   in it."
  [card env steps]
  (let [bad-key? (fn [tmpl k]
                   (let [v (get tmpl k)]
                     (or (not (string? v))
                         (str/blank? v)
                         (seq (unresolved-placeholders v env)))))]
    (mapcat
     (fn [st]
       (let [a (:step/action st)]
         (if (and (= :belt-run (:action/kind a)) (map? (:job/template a)))
           (let [tmpl    (:job/template a)
                 missing (vec (filter #(bad-key? tmpl %) [:job/repo :job/verify]))]
             (if (seq missing)
               [{:path [:step (:step/id st) :step/action :job/template]
                 :error :step/missing-job-key
                 :message (str "step " (:step/id st) ": belt-run template does not supply "
                               missing " for card " (:card/id card)
                               " (uninterpolated placeholder or blank)")}]
               []))
           [])))
     steps)))

(defn- predicate-errors [manifest opts steps]
  (let [known (into (set (map normalise-phase (:flow/predicates manifest)))
                    (:predicates opts))]
    (for [st steps
          :let [p (:step/when st)]
          :when (and p (not (known p)))]
      {:path [:step (:step/id st) :step/when] :error :step/unknown-predicate
       :message (str "step " (:step/id st) " branches on undeclared predicate " p)})))

(defn- trigger-errors [manifest]
  (for [t (:flow/triggers manifest)
        :when (and (map? t) (= :cron (:trigger/kind t)) (str/blank? (:trigger/tz t)))]
    {:path [:flow/triggers (:trigger/id t) :trigger/tz] :error :trigger/missing-tz
     :message (str "cron trigger " (:trigger/id t) " must declare :trigger/tz")}))

(defn- run-all
  "Apply each rule with a try/catch so a surprise in one rule is reported as a
   validation error rather than thrown out of a fn documented as never throwing."
  [rules]
  (mapcat (fn [rule] (try (vec (rule)) (catch Throwable e
                                         [{:path [] :error :flow/validation-failed
                                           :message (str "validation rule threw: " (.getMessage e))}])))
          rules))

(defn validate-manifest
  "The structural invariants of a Cardflow. Returns
   {:valid? bool :errors [{:path :error :message}] :warnings []}. Pure; never
   throws (each rule is guarded, and the schema is checked first).

   `opts`: :known-verbs (a set, or a fn answering one — author/live-known's
   :verbs), :profiles {ref Member}, :resolve-profile fn, :predicates #{kw},
   :card (the card fields interpolation reads)."
  ([manifest] (validate-manifest manifest {}))
  ([manifest opts]
   (let [schema (try (vec (schema-errors manifest))
                     (catch Throwable e
                       [{:path [:manifest] :error :flow/schema
                         :message (str "schema check threw: " (.getMessage e))}]))]
     (if (seq schema)
       {:valid? false :errors schema :warnings []}
       (let [steps  (:flow/steps manifest)
             waves  (kahn-waves-of steps)
             env    (interpolation-env manifest (:card opts))
             known  (known-verbs opts)
             errors (run-all
                     [(fn [] (duplicate-id-errors steps))
                      (fn [] (unknown-need-errors steps))
                      (fn [] (consume-errors steps))
                      (fn [] (cycle-errors steps))
                      (fn [] (action-errors steps))
                      (fn [] (team-errors steps))
                      (fn [] (gate-errors steps))
                      (fn [] (verb-errors steps known))
                      (fn [] (limits-errors manifest waves))
                      (fn [] (profile-errors manifest (:card opts) opts))
                      (fn [] (job-template-errors (:card opts) env steps))
                      (fn [] (predicate-errors manifest opts steps))
                      (fn [] (trigger-errors manifest))])]
         {:valid?   (empty? errors)
          :errors   errors
          :warnings []})))))

;;; ===========================================================================
;;; Compilation
;;; ===========================================================================

(def action->verb
  "The five action kinds onto the core method keys. :fx carries its own bare
   verb; a gate with no action compiles to the belt's card-move shape."
  {:team-dispatch :method/ling-wave
   :belt-run      :method/forge-belt
   :belt-land     :method/forge-belt
   :dag-wave      :method/dag-wave
   :goal          :method/saa})

(defn step-verb
  "The verb a step compiles to, or a Result err."
  [step]
  (let [a (:step/action step)
        k (:action/kind a)]
    (cond
      (= k :fx)  (if-let [v (:verb a)]
                   (keyword "fx" (name v))
                   (result/err :flow/missing-fx-verb {:step/id (:step/id step)}))
      k          (if-let [v (action->verb k)]
                   v
                   (result/err :flow/unknown-action {:step/id (:step/id step) :action k}))
      (:step/gate step) :method/forge-belt
      :else      (result/err :flow/missing-action {:step/id (:step/id step)}))))

(defn member-prompt
  "The task text one member receives. Deterministic, and it names the role the
   member holds: an adversary must not be told it is the reviewer."
  [manifest card step team i member]
  (str "You are the " (role-name (member-role team i member))
       " for card " (or (:card/id card) "?")
       (let [t (:card/title card)]
         (if (and (string? t) (not (str/blank? t))) (str " (" t ")") ""))
       ". Step " (name (:step/id step)) " of the " (name (:flow/type manifest)) " cardflow. "
       "Read the card brief, do the work, and report what you verified."))

(defn- team-args
  "A :team-dispatch step's :wf/args: the resolved, interpolation-substituted
   team in the ling-wave spelling.

   TASKS PER MEMBER. Every member gets its OWN prompt, built from its own role,
   and each resolved provider carries its :role. :wave/zip carries one :tasks
   entry per member (1:1). :wave/replicate carries ONE :task every member runs —
   allowed only when the prompts are identical (a uniform panel, refused for a
   multi-member panel by validate-manifest's :team/replicate-single-task); if a
   replicate team somehow produced differing prompts the compiler emits :tasks
   (zip) rather than silently running the first member's prompt on the rest."
  [manifest card step env opts]
  (let [team      (:step/team step)
        phase     (normalise-phase (:step/phase step))
        profiles  (or (:profiles opts) {})
        expanded  (expand-providers (:providers team))
        providers (mapv (fn [i m]
                          (let [r (resolve-member manifest card phase m profiles)]
                            (if-let [role (member-role team i m)]
                              (assoc r :role role)
                              r)))
                        (range) expanded)
        prompts   (mapv (fn [i m] (member-prompt manifest card step team i m))
                        (range) expanded)
        declared  (or (:strategy team) :wave/replicate)
        uniform?  (or (empty? prompts) (apply = prompts))
        emit      (if (and (= declared :wave/replicate) uniform?) "replicate" "zip")
        fans-in   (:fan-in team)
        d         (:deadline team)
        raw       (cond-> {:step/id   (:step/id step)
                           :strategy  emit
                           :providers providers
                           :context   (or (:step/context step) :fresh)}
                    phase                        (assoc :phase phase)
                    (= emit "replicate")         (assoc :task (first prompts))
                    (not= emit "replicate")      (assoc :tasks prompts)
                    fans-in                      (assoc :fan-in fans-in)
                    (:deadline-policy d)         (assoc :deadline-policy (:deadline-policy d))
                    (:timeout-ms d)              (assoc :timeout-ms (:timeout-ms d))
                    (:max-wall-ms d)             (assoc :max-wall-ms (:max-wall-ms d))
                    (:allow-shared-profile team) (assoc :allow-shared-profile? true))]
    (interpolate raw env)))

(defn- belt-job
  [card step env]
  (let [a    (:step/action step)
        tmpl (interpolate (or (:job/template a) {}) env)]
    (cond-> tmpl
      (:card/id card) (assoc :job/id (:card/id card))
      (:job/files a)  (assoc :job/files (vec (:job/files a))))))

(defn- land-job
  "A :belt-land step's job: :job/repo and :job/verify come from the card, read
   verbatim (STRING, one pass of interpolation — a card value is a value)."
  [card env]
  (cond-> (when (:card/id card) {:job/id (:card/id card)})
    (:card/repo card)   (assoc :job/repo (interpolate-string (str (:card/repo card)) env))
    (:card/verify card) (assoc :job/verify (interpolate-string (str (:card/verify card)) env))))

(defn- gate-args
  "A gate step's args: the gate data plus the first-cut interim shape
   (:gate/interim :card-move — the card's inreview status and the belt's
   approve/reject ARE the gate; no awaiter is created, Q3)."
  [manifest card step env]
  (let [g     (:step/gate step)
        phase (normalise-phase (:step/phase step))
        moves (:move (:flow/card manifest))
        move  (or (when (map? moves)
                    (or (get moves (:step/id step))
                        (get moves (:step/phase step))
                        (when phase (get moves phase))
                        (when (and (= 1 (count (filter #(= "inreview" (name %)) (vals moves)))))
                          "inreview")))
                  "inreview")]
    (cond-> {:step/id      (:step/id step)
             :gate/kind    (:gate/kind g)
             :gate/interim :card-move
             :card/move    (name move)}
      phase                 (assoc :phase phase)
      (:gate/question g)    (assoc :gate/question (:gate/question g))
      (:gate/ports g)       (assoc :gate/ports (:gate/ports g))
      (:gate/approvers g)   (assoc :gate/approvers (:gate/approvers g))
      (:gate/policy g)      (assoc :gate/policy (:gate/policy g))
      (:gate/timeout-ms g)  (assoc :gate/timeout-ms (:gate/timeout-ms g))
      (:gate/notify g)      (assoc :gate/notify (:gate/notify g))
      (:gate/check g)       (assoc :gate/check (:gate/check g))
      (:gate/establishes g) (assoc :gate/establishes (:gate/establishes g))
      (:gate/on-fail g)     (assoc :gate/on-fail (:gate/on-fail g)))))

(defn- action-body
  "The kind-specific part of a step's :wf/args. A step carrying a :step/team
   puts its team into the args whatever its action kind — a multi-builder
   :belt-run step is one belt job per builder."
  [manifest card step env opts]
  (let [a    (:step/action step)
        team (when (:step/team step) (team-args manifest card step env opts))]
    (case (:action/kind a)
      :team-dispatch team
      :belt-run       (merge (dissoc team :step/id :context)
                             {:job (belt-job card step env)}
                             (when-let [f (:job/files a)] {:job/files (vec f)}))
      :belt-land      (cond-> {}
                        (:auto a) (assoc :auto (interpolate (:auto a) env))
                        (seq (land-job card env)) (assoc :job (land-job card env)))
      :dag-wave       (cond-> {} (:board-wide? a) (assoc :board-wide? true))
      :goal           (cond-> {} (:materialize? a) (assoc :materialize? true))
      :fx             (interpolate (or (:args a) {}) env)
      nil             (if (:step/gate step) {} {})
      (result/err :flow/unknown-action {:step/id (:step/id step) :action (:action/kind a)}))))

(defn- carried-args
  "The step data that is emitted, never dropped: :step/out, :step/consume and
   :step/retry travel in the call's args (interpolated), so a reader of the
   compiled AST sees every declaration the manifest made."
  [step env]
  (cond-> {}
    (:step/out step)     (assoc :step/out (interpolate (:step/out step) env))
    (:step/consume step) (assoc :step/consume (:step/consume step))
    (:step/retry step)   (assoc :step/retry (:step/retry step))))

(defn- step-args [manifest card step env opts]
  (let [verb (step-verb step)
        a    (:step/action step)]
    (if (result/err? verb)
      verb
      (let [body  (action-body manifest card step env opts)
            phase (normalise-phase (:step/phase step))
            gate  (when (and (:step/gate step) (not= (:action/kind a) :fx))
                    (gate-args manifest card step env))]
        (if (result/err? body)
          body
          (merge (cond-> {:verb verb :step/id (:step/id step)}
                   phase (assoc :phase phase)
                   (:step/context step) (assoc :context (:step/context step)))
                 body
                 gate
                 (carried-args step env)))))))

(defn- step-node
  "One step -> its wf-IR node: a :call leaf, or a :gate wrapping the call when
   the step declares :step/when (the predicate branches then = the call, else =
   absent: a skipped step answers ok nil)."
  [manifest card env opts step]
  (let [args (step-args manifest card step env opts)]
    (if (result/err? args)
      args
      (let [call (ir/call* args)]
        (if-let [p (:step/when step)]
          (ir/gate* {:when p :step/id (:step/id step)} [call] {})
          call)))))

(defn- canonical
  "`x` as a canonical value: map keys sorted, sets sorted, everything recursive.
   Two EQUAL manifests built in different key insertion order canonicalise
   identically."
  [x]
  (cond
    (map? x)    (into (sorted-map-by #(compare (pr-str %1) (pr-str %2)))
                      (map (fn [[k v]] [(canonical k) (canonical v)])) x)
    (vector? x) (mapv canonical x)
    (list? x)   (apply list (map canonical x))
    (set? x)    (into (sorted-set-by #(compare (pr-str %1) (pr-str %2)))
                      (map canonical x))
    :else       x))

(defn manifest-hash
  "Stable hex digest of a manifest: a function of its VALUE (a canonical sorted
   form), so :wf/meta provenance names the manifest revision and two equal
   manifests hash the same regardless of key order."
  [manifest]
  (let [md (java.security.MessageDigest/getInstance "SHA-256")]
    (->> (.digest md (.getBytes (pr-str (canonical manifest)) "UTF-8"))
         (map #(format "%02x" %))
         (apply str))))

(defn compile-team
  "Compile the Cardflow `manifest` for `card` to wf-IR.

   A hive-dsl Result: ok <wf-IR node>, or err :flow/invalid-manifest
   {:errors [...]} / :flow/missing-action / :flow/unknown-action /
   :flow/missing-fx-verb. TOTAL: never throws, no dispatch, no store read.

   Waves: Kahn over :step/needs; EVERY step is its own par holding one node
   (never a par of two dispatch calls — a-par is sequential). A :step/when step
   is a :gate around its call. Root :wf/meta {:plan/source :cardflow
   :flow/type :flow/version :card/id :manifest/hash}.

   `card`: :card/id :card/title :card/repo :card/verify :card/branch
   :card/status :card/type :card/date :card/phase-agents.

   `opts`: :known-verbs (set or fn; author/live-known :verbs),
   :profiles {ref Member}, :resolve-profile fn, :predicates #{kw},
   :manifest-hash override."
  ([manifest card] (compile-team manifest card {}))
  ([manifest card opts]
   (let [opts' (assoc opts :card card)
         v     (validate-manifest manifest opts')]
     (if-not (:valid? v)
       (result/err :flow/invalid-manifest {:errors (:errors v)})
       (let [env   (interpolation-env manifest card)
             waves (or (kahn-waves-of (:flow/steps manifest)) [])
             nodes (mapv (fn [wave]
                           ;; one par per step: a-par is sequential, so a par of
                           ;; two dispatch calls would be a lie about concurrency
                           (mapv (fn [step] (ir/par* {} [(step-node manifest card env opts' step)]))
                                 wave))
                         waves)
             flat  (vec (apply concat nodes))
             bad   (first (filter (fn [par]
                                    (result/err? (first (:wf/children par))))
                                  flat))]
         (if bad
           (first (:wf/children bad))
           (result/ok
            (ir/seq* {}
                     flat
                     (cond-> {:plan/source  :cardflow
                              :flow/type    (:flow/type manifest)
                              :flow/version (:flow/version manifest)
                              :card/id      (:card/id card)
                              :manifest/hash (or (:manifest-hash opts)
                                                 (manifest-hash manifest))}
                       (:card/type card) (assoc :card/type (:card/type card)))))))))))

(defn compiled-summary
  "A small pure projection of a compiled AST: per wave, per leaf, its verb and
   phase (or :gate for a conditional step)."
  [ast]
  (let [leaf (fn [n]
               (cond
                 (= :wf.op/gate (:wf/op n)) (assoc (select-keys (get-in n [:wf/children 0 :wf/args])
                                                                [:step/id :verb :phase])
                                                   :when (get-in n [:wf/args :when]))
                 :else (select-keys (:wf/args n) [:step/id :verb :phase])))
        waves (mapv (fn [par] (mapv leaf (:wf/children par))) (:wf/children ast))]
    {:waves (count waves) :steps waves}))
