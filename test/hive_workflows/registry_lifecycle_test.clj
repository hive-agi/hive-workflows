(ns hive-workflows.registry-lifecycle-test
  "Authoring, describing and evaluating follow the strategy registry as a
   method is hot-registered and removed. The registry is the test stub, bound
   through the port; no host, server or persistent workflow store is used."
  (:require [clojure.test.check.generators :as gen]
            [hive-contracts.workflow.ports :as ports]
            [hive-dsl.result :as result]
            [hive-spi.workflow.strategy :as strategy]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-workflows.algebra.eval :as eval]
            [hive-workflows.mcp :as mcp]
            [hive-workflows.strategy-registry :as port]
            [hive-workflows.stub.strategy-registry :as stub]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private owner :hive-workflows/registry-lifecycle-proof)

(defn exercise-registry-lifecycle
  "Author and evaluate one wf-IR call across a hot registration and its removal,
   against a fresh stub registry bound through the port."
  [method]
  (let [verb (keyword "method" (name method))
        ast {:wf/op :wf.op/call :wf/args {:verb verb :payload 7}
             :wf/children [] :wf/id [] :wf/meta {}}
        calls (atom [])
        handler (reify strategy/IDispatchStrategy
                  (dispatch [_ plan opts]
                    (swap! calls conj [plan opts])
                    (result/ok :handled))
                  ports/IIntrospectable
                  (describe [_] {:id verb :title "Proof stub" :doc "Records dispatch"
                                 :tags #{:test}}))
        {:keys [register! deregister-by-owner! lookup all-methods] :as registry} (stub/make)
        listed (fn [] (into {} (map (juxt :method identity))
                            (:methods (mcp/describe-method))))]
    (binding [port/*registry* registry]
      (let [before (listed)
            registered (register! owner method {:strategy handler})
            during (listed)
            authored (mcp/author ast {})
            described (mcp/describe-method (name method))
            executed (when (result/ok? authored)
                       (eval/run (get-in authored [:ok :ast]) {:run-id "registry-proof"}))
            calls-while @calls
            removed (deregister-by-owner! owner)
            after (listed)
            rejected (mcp/author ast {})
            unknown (mcp/describe-method (name method))
            post-run (when (result/ok? authored)
                       (eval/run (get-in authored [:ok :ast]) {:run-id "registry-proof"}))]
        {:registration registered
         :authored? (result/ok? authored)
         :refs (get-in authored [:ok :refs :verbs])
         :described-source (:source described)
         :described-owner (:owner described)
         :listed-before? (contains? before method)
         :listed-during (select-keys (get during method) [:source :owner])
         :listed-after? (contains? after method)
         :listing-others-stable? (= before (dissoc during method) (dissoc after method))
         :executed? (result/ok? executed)
         :value (get-in executed [:ok :value])
         :calls calls-while
         :post-calls-unchanged? (= calls-while @calls)
         :post-run-error (:error post-run)
         :removed removed
         :rejection (:error rejected)
         :missing-verbs (:unknown-verbs rejected)
         :unknown-error (:error unknown)
         :known-after (contains? (set (:known unknown)) method)
         :residue? (or (some? (lookup method))
                       (contains? (set (all-methods)) method))}))))

(defn- expected [method]
  {:registration :ok :authored? true :refs #{(keyword "method" (name method))}
   :described-source :registry :described-owner owner
   :listed-before? false :listed-during {:source :registry :owner owner}
   :listed-after? false :listing-others-stable? true
   :executed? true :value :handled
   :calls [[{:payload 7} {:resources nil :run-id "registry-proof"}]]
   :post-calls-unchanged? true :post-run-error :wf/no-strategy
   :removed #{method} :rejection :author/unknown-refs
   :missing-verbs [(keyword "method" (name method))]
   :unknown-error :method/unknown :known-after false :residue? false})

(defn- model-defect
  "Independent in-memory registry/author/lookup model; each mutant changes one operation.
   Never invokes the live lifecycle subject or uses its output as an oracle."
  [method defect]
  (let [verb (keyword "method" (name method))
        entries (atom {})
        snapshot (atom {})
        calls (atom [])
        handler (reify strategy/IDispatchStrategy
                  (dispatch [_ plan opts]
                    (swap! calls conj [plan opts])
                    (result/ok :handled)))
        listing (fn [] (into {} (map (fn [[k v]] [k {:source :registry :owner (:owner v)}])) @entries))
        author (fn [] (if (contains? (if (= defect :stale-author) @snapshot @entries) method)
                        {:ok {:refs {:verbs #{verb}}}}
                        {:error :author/unknown-refs :unknown-verbs [verb]}))
        lookup (fn [] (or (get @entries method)
                          (when (= defect :fallback-lookup)
                            {:strategy (reify strategy/IDispatchStrategy
                                         (dispatch [_ _ _] (result/ok :default)))})))]
    (let [before (listing)
          _ (swap! entries assoc method {:owner owner :strategy handler})
          during (listing)
          _ (reset! snapshot @entries)
          authored (author)
          executed (when (:ok authored)
                     (strategy/dispatch (:strategy (lookup)) {:payload 7}
                                        {:resources nil :run-id "registry-proof"}))
          calls-while @calls
          removed (if (= defect :leaky-deregister)
                    #{}
                    (do (swap! entries dissoc method) #{method}))
          after (listing)
          rejected (author)
          post-run (when-let [entry (lookup)]
                     (strategy/dispatch (:strategy entry) {:payload 7}
                                        {:resources nil :run-id "registry-proof"}))
          unknown (if (contains? @entries method) nil :method/unknown)]
      {:registration :ok
       :authored? (boolean (:ok authored))
       :refs (get-in authored [:ok :refs :verbs])
       :described-source :registry :described-owner owner
       :listed-before? (contains? before method)
       :listed-during (get during method)
       :listed-after? (contains? after method)
       :listing-others-stable? (= before (dissoc during method) (dissoc after method))
       :executed? (result/ok? executed)
       :value (get-in executed [:ok :value])
       :calls calls-while
       :post-calls-unchanged? (= calls-while @calls)
       :post-run-error (:error post-run)
       :removed removed
       :rejection (:error rejected)
       :missing-verbs (:unknown-verbs rejected)
       :unknown-error unknown
       :known-after (contains? @entries method)
       :residue? (contains? @entries method)})))

(deftrifecta hot-register-author-execute-deregister-reject
  hive-workflows.registry-lifecycle-test/exercise-registry-lifecycle
  {:golden-path "test/hive_workflows/golden/registry_lifecycle.edn"
   :cases {:popper :proof-popper :other :proof-other}
   :gen (gen/elements [:proof-popper :proof-other])
   :pred (fn [outcome] (= (expected (keyword (name (first (:refs outcome))))) outcome))
   :num-tests 12
   :mutations [["leaky-deregister" (fn [method] (model-defect method :leaky-deregister))]
               ["fallback-lookup" (fn [method] (model-defect method :fallback-lookup))]
               ["stale-author" (fn [method] (model-defect method :stale-author))]]})
