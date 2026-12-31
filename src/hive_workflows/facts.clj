(ns hive-workflows.facts
  "IFactSource implementations — the boundary seam that collects a live init
   FactSet for goal compilation.

   Impls: `static-source` (explicit set), `fn-probe-source` (behaviour-as-data:
   a map Fact -> (fn [ctx] -> boolean); a throwing probe degrades to fact-absent
   plus a warning and never escapes), and `merge-sources` (union fanout over
   sources). Every `current-facts` impl is total at the boundary: it returns a
   Result and never throws."
  (:require [hive-dsl.result :as r]
            [hive-contracts.workflow.facts :as facts]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defrecord StaticFactSource [factset]
  facts/IFactSource
  (current-facts [_ _ctx] (r/ok factset)))

(defn static-source
  "IFactSource returning the fixed FactSet `factset`, canonicalised + validated
   via `facts/edn->fact-set` (fail-loud on a malformed literal). Test/default."
  [factset]
  (->StaticFactSource (facts/edn->fact-set factset)))

(defrecord FnProbeFactSource [probes]
  facts/IFactSource
  (current-facts [_ ctx]
    (r/ok
     (reduce-kv
      (fn [acc fact pred]
        (if (r/rescue-log "hive-workflows.facts/fn-probe" false
                          (boolean (pred ctx)))
          (conj acc fact)
          acc))
      #{}
      probes))))

(defn fn-probe-source
  "IFactSource from behaviour-as-data `probes` = map Fact -> (fn [ctx] -> boolean).
   A fact is present iff its probe returns truthy for `ctx`. A throwing probe
   degrades to fact-absent plus a logged warning — the boundary never throws.
   Probe keys are canonicalised to Facts via `facts/edn->fact` (fail-loud)."
  [probes]
  (->FnProbeFactSource
   (reduce-kv (fn [m f pred] (assoc m (facts/edn->fact f) pred)) {} probes)))

(defrecord MergedFactSource [sources]
  facts/IFactSource
  (current-facts [_ ctx]
    (reduce
     (fn [acc src]
       (r/bind acc
               (fn [acc-set]
                 (r/map-ok (facts/current-facts src ctx)
                           (fn [fs] (into acc-set fs))))))
     (r/ok #{})
     sources)))

(defn merge-sources
  "Union fanout: an IFactSource whose `current-facts` is the set-union of every
   source in `sources` under one ctx. Short-circuits to the first err Result."
  [sources]
  (->MergedFactSource (vec sources)))

(defn collect
  "Resolve `sources` (a coll of IFactSource) to a Result FactSet under `ctx`:
   (current-facts (merge-sources sources) ctx). The seam compile-goal uses when
   a GoalSpec :init is {:sources [IFactSource ...]}."
  [sources ctx]
  (facts/current-facts (merge-sources sources) ctx))
