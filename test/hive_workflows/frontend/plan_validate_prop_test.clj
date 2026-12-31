(ns hive-workflows.frontend.plan-validate-prop-test
  "Differential oracle for validate-plan*: the rules-as-data version against
   the single-body version it replaced, copied verbatim from a4b89bb, over
   generated plans that carry duplicates, dangling deps, cycles and every
   soundness outcome. Laws on the report shape ride on the same generator.

   Mutants killed by hand before this was trusted (each fails the oracle):
   duplicate threshold (> n 1) -> (>= n 1); cycle-errors dropped from
   structural-rules; soundness error appended with :path [:steps] only."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as result]
            [hive-workflows.verify.soundness :as soundness]
            [hive-workflows.frontend.plan :as plan]))

;;; ===========================================================================
;;; The legacy body, verbatim (a4b89bb src/hive_workflows/frontend/plan.clj)
;;; ===========================================================================

(defn- legacy-validate-plan*
  ([plan] (legacy-validate-plan* plan nil))
  ([{:keys [steps]} {:keys [check-soundness? verb-index init opaque]}]
   (let [ids      (map :id steps)
         id-set   (set ids)
         dups     (->> ids frequencies (keep (fn [[k v]] (when (> v 1) k))))
         dangling (for [s steps, d (:depends-on s) :when (not (id-set d))]
                    {:path [:steps (:id s) :depends-on] :message (str "unknown dependency " d)})
         cycle    (try (plan/kahn-waves steps) nil
                       (catch clojure.lang.ExceptionInfo e
                         (when (= :graph/cycle (:error (ex-data e)))
                           {:path [:steps] :message "dependency cycle"})))
         base     {:valid?   (and (empty? dups) (empty? dangling) (nil? cycle))
                   :errors   (vec (concat (map (fn [k] {:path [:steps] :message (str "duplicate step id " k)}) dups)
                                          dangling
                                          (when cycle [cycle])))
                   :warnings []}]
     (if (and check-soundness? (:valid? base))
       (let [res (soundness/check-soundness steps (or init #{}) verb-index {:opaque (or opaque :skip)})]
         (if (result/ok? res)
           base
           (-> base
               (assoc :valid? false)
               (update :errors conj
                       {:path    [:steps (:step-id res)]
                        :message (case (:error res)
                                   :plan/unsound     (str "unsound: step " (:step-id res)
                                                          " requires unmet " (:missing res)
                                                          " (wave " (:wave-idx res) ")")
                                   :plan/opaque-verb (str "opaque verb " (:verb res)
                                                          " at step " (:step-id res)
                                                          " (wave " (:wave-idx res) ")")
                                   (str (:error res)))}))))
       base))))

;;; ===========================================================================
;;; Generators — a small id pool so duplicates, dangling deps and cycles are
;;; all frequent; a verb-index in which every soundness verdict is reachable.
;;; ===========================================================================

(def ^:private vi
  {:v/scan  {:requires #{} :provides #{[:c/scanned]} :deletes #{} :cost 1}
   :v/test  {:requires #{[:c/scanned]} :provides #{[:t/green]} :deletes #{} :cost 1}
   :v/wipe  {:requires #{} :provides #{} :deletes #{[:c/scanned]} :cost 1}
   :v/build {:requires #{} :provides #{[:b/built]} :deletes #{} :cost 1}})

(def ^:private id-pool [:a :b :c :d :e])

(def ^:private gen-step
  (gen/let [id   (gen/elements id-pool)
            deps (gen/vector (gen/elements (conj id-pool :ghost)) 0 3)
            verb (gen/elements [:v/scan :v/test :v/wipe :v/build :v/opaque nil])]
    (cond-> {:id id}
      (seq deps) (assoc :depends-on (vec (distinct deps)))
      verb       (assoc :verb verb))))

(def ^:private gen-plan
  (gen/fmap (fn [steps] {:id :p :steps steps})
            (gen/vector gen-step 0 6)))

(def ^:private gen-opts
  (gen/one-of [(gen/return nil)
               (gen/let [opaque (gen/elements [nil :skip :reject])
                         init   (gen/elements [nil #{} #{[:c/scanned]}])]
                 {:check-soundness? true :verb-index vi :init init :opaque opaque})]))

;;; ===========================================================================
;;; Oracle + laws
;;; ===========================================================================

(defspec validate-plan-agrees-with-the-body-it-replaced 500
  (prop/for-all [plan gen-plan, opts gen-opts]
    (= (legacy-validate-plan* plan opts)
       (plan/validate-plan* plan opts))))

(defspec valid-is-exactly-no-errors 500
  (prop/for-all [plan gen-plan, opts gen-opts]
    (let [{:keys [valid? errors warnings]} (plan/validate-plan* plan opts)]
      (and (= valid? (empty? errors))
           (vector? errors)
           (= [] warnings)
           (every? #(and (vector? (:path %)) (string? (:message %))) errors)))))

(defspec the-structural-verdict-is-independent-of-opts 500
  (prop/for-all [plan gen-plan, opts gen-opts]
    (let [structural (plan/validate-plan* plan)
          full       (plan/validate-plan* plan opts)]
      (if (:valid? structural)
        (= (:errors structural) (take (count (:errors structural)) (:errors full)))
        (= structural full)))))

(deftest every-soundness-outcome-is-reachable-by-the-generator
  (let [outcomes (->> (range 1000)
                      (map #(gen/generate (gen/tuple gen-plan gen-opts) 30 %))
                      (keep (fn [[plan opts]]
                              (when opts
                                (let [v (plan/validate-plan* plan opts)]
                                  (some->> (:errors v) last :message
                                           (re-find #"^unsound|^opaque"))))))
                      set)]
    (is (= #{"unsound" "opaque"} outcomes)
        "the generator must exercise both soundness error renderings")))
