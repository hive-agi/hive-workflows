(ns hive-workflows.addon-manifest-test
  "Every hive-workflows addon manifest must declare an :addon/maturity the host
   schema accepts. The engine manifest once shipped :alpha, the host rejected it
   at discovery, and nothing failed; this namespace makes that a red test."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def accepted-maturities
  "The :addon/maturity values the host's manifest schema admits."
  #{:beta :dormant :experimental :stable})

(def manifest-dir "resources/META-INF/hive-addons")

(defn manifest-files
  "Every *.edn under `manifest-dir`, sorted by name."
  []
  (->> (file-seq (io/file manifest-dir))
       (filter #(and (.isFile ^java.io.File %)
                     (.endsWith (.getName ^java.io.File %) ".edn")))
       (sort-by #(.getName ^java.io.File %))))

(defn maturity-verdict
  "Subject: :accepted when a manifest map declares an accepted maturity,
   :missing when it declares none, :rejected otherwise."
  [manifest]
  (let [m (:addon/maturity manifest)]
    (cond
      (nil? m)                  :missing
      (accepted-maturities m)   :accepted
      :else                     :rejected)))

(def maturity-cases
  {:beta         {:addon/maturity :beta}
   :stable       {:addon/maturity :stable}
   :experimental {:addon/maturity :experimental}
   :dormant      {:addon/maturity :dormant}
   :alpha        {:addon/maturity :alpha}
   :string       {:addon/maturity "beta"}
   :absent       {}})

(defn- mutant-anything-goes [manifest]
  (if (contains? manifest :addon/maturity) :accepted :missing))

(defn- mutant-alpha-is-fine [manifest]
  (let [m (:addon/maturity manifest)]
    (cond (nil? m) :missing
          ((conj accepted-maturities :alpha) m) :accepted
          :else :rejected)))

(deftrifecta manifest-maturity-verdict
  hive-workflows.addon-manifest-test/maturity-verdict
  {:golden-path "test/hive_workflows/golden/addon_manifest_maturity.edn"
   :cases maturity-cases
   :gen (gen/one-of [(gen/return {})
                     (gen/fmap (fn [k] {:addon/maturity k})
                               (gen/elements [:beta :stable :experimental :dormant
                                              :alpha :ga "beta" nil]))])
   :pred #{:accepted :rejected :missing}
   :num-tests 100
   :mutations [["anything-goes" mutant-anything-goes]
               ["alpha-is-fine" mutant-alpha-is-fine]]})

(deftest every-shipped-manifest-declares-an-accepted-maturity
  (let [files (manifest-files)]
    (is (seq files)
        (str "no manifests found under " manifest-dir
             "; a wrong working directory must not pass vacuously"))
    (doseq [f files]
      (testing (.getName ^java.io.File f)
        (let [manifest (edn/read-string (slurp f))]
          (is (= :accepted (maturity-verdict manifest))
              (str (.getName ^java.io.File f) " declares :addon/maturity "
                   (pr-str (:addon/maturity manifest))
                   ", expected one of " accepted-maturities)))))))
