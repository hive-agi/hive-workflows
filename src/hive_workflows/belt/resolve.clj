(ns hive-workflows.belt.resolve
  "Form-level resolution of git merge conflicts in Clojure sources.

   git conflicts on LINES: two branches that edit two different top-level forms
   sitting next to each other collide although nothing they mean collides. Here
   each side of a conflicted file (base, ours, theirs) is cut into its top-level
   forms, each keyed by a qualified name (ns/name for a def-like form), and the
   three qn->source maps go through a form-level three-way merge with the
   hive-carto.merge/merge-forms contract. A file resolves only when no form
   conflicts; then it is re-assembled in ours' order, with forms only theirs
   added placed after their nearest predecessor.

   Pure: text in, text out. The merge itself is a PORT: hive-carto's
   merge-forms is soft-resolved (hive-carto is not a dependency of this
   library), and without it nothing resolves, which is the behaviour the belt
   had before this namespace existed."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; =============================================================================
;; The merge port
;; =============================================================================

(defn merge-port
  "The form-level merge fn to use: `configured` when it is a fn, nil when it is
   :none, else hive-carto.merge/merge-forms when that is on the classpath."
  [configured]
  (cond
    (fn? configured)     configured
    (= :none configured) nil
    :else                (rescue nil (some-> (requiring-resolve 'hive-carto.merge/merge-forms) deref))))

(def clojure-extensions
  "The files resolved form by form. EDN is data without qualified names, so a
   conflict there stays a conflict."
  #{"clj" "cljc" "cljs"})

(defn clojure-path? [path]
  (contains? clojure-extensions (some-> (re-find #"\.([^./]+)$" (str path)) second)))

;; =============================================================================
;; Reader-free scanner: top-level form boundaries
;; =============================================================================

(defn- at [^String s i] (when (< i (count s)) (.charAt s (int i))))

(defn- blank-char? [c] (and c (or (Character/isWhitespace (char c)) (= c \,))))

(def ^:private terminators #{\( \) \[ \] \{ \} \" \;})

(defn- unparseable [s i why]
  (throw (ex-info (str "unparseable source: " why) {::unparseable true :at i :why why})))

(defn- skip-trivia
  "Index of the first character at or after `i` that is not whitespace, a comma
   or inside a ; comment."
  [^String s i]
  (loop [i i]
    (let [c (at s i)]
      (cond
        (nil? c)         i
        (blank-char? c)  (recur (inc i))
        (= c \;)         (let [n (.indexOf s "\n" (int i))] (if (neg? n) (count s) (recur (inc n))))
        :else            i))))

(defn- token-end [s i]
  (loop [i i]
    (let [c (at s i)]
      (if (or (nil? c) (blank-char? c) (terminators c)) i (recur (inc i))))))

(defn- string-end [s i]
  (loop [j (inc i)]
    (case (at s j)
      nil (unparseable s i "unterminated string")
      \\  (recur (+ j 2))
      \"  (inc j)
      (recur (inc j)))))

(def ^:private closer {\( \) \[ \] \{ \}})

(declare form-end)

(defn- coll-end [s i close]
  (loop [j (skip-trivia s i)]
    (let [c (at s j)]
      (cond
        (nil? c)    (unparseable s i "unbalanced collection")
        (= c close) (inc j)
        :else       (recur (skip-trivia s (form-end s j)))))))

(defn form-end
  "Index just past the form that starts at `i` in `s`."
  [s i]
  (let [c (at s i)
        next-form (fn [j] (form-end s (skip-trivia s j)))]
    (case c
      nil              (unparseable s i "expected a form")
      (\( \[ \{)       (coll-end s (inc i) (closer c))
      (\) \] \})       (unparseable s i "unexpected closing delimiter")
      \"               (string-end s i)
      \\               (token-end s (min (count s) (+ i 2)))
      (\' \` \@)       (next-form (inc i))
      \~               (next-form (if (= \@ (at s (inc i))) (+ i 2) (inc i)))
      \^               (next-form (next-form (inc i)))
      \#               (let [d (at s (inc i))]
                         (case d
                           (\( \{)    (coll-end s (+ i 2) (closer d))
                           \"         (string-end s (inc i))
                           (\_ \' \=) (next-form (+ i 2))
                           \?         (next-form (if (= \@ (at s (+ i 2))) (+ i 3) (+ i 2)))
                           \#         (token-end s (+ i 2))
                           (next-form (token-end s (inc i)))))
      (token-end s i))))

(defn- elements
  "Texts of the elements of the list form `form` (which starts with `(`)."
  [^String form]
  (loop [j (skip-trivia form 1) acc []]
    (let [c (at form j)]
      (if (or (nil? c) (= c \)))
        acc
        (let [e (form-end form j)]
          (recur (skip-trivia form e) (conj acc (subs form j e))))))))

(defn- strip-meta
  "`^:private foo` -> `foo`: the element without its leading metadata."
  [^String el]
  (if (str/starts-with? el "^")
    (let [m (form-end el (skip-trivia el 1))]
      (strip-meta (subs el (skip-trivia el m))))
    el))

(defn- squash [s]
  (let [t (str/replace (str/trim s) #"\s+" " ")]
    (if (> (count t) 80) (subs t 0 80) t)))

;; =============================================================================
;; Segmenting a file into keyed forms
;; =============================================================================

(defn- chunks
  "[{:form text :text leading-trivia+text}] of the top-level forms of `s`, and
   the trailing trivia."
  [^String s]
  (loop [i 0 acc []]
    (let [j (skip-trivia s i)]
      (if (>= j (count s))
        {:chunks acc :trailer (subs s i)}
        (let [e (form-end s j)]
          (recur e (conj acc {:form (subs s j e) :text (subs s i e)})))))))

(defn- form-key
  "The address of one top-level form: `ns/name` for a def-like form, `ns` for
   the ns form, `ns/name dispatch` for a defmethod, else its head and first
   argument."
  [ns-name ^String form]
  (if-not (str/starts-with? form "(")
    (str "#top " (squash (subs form 0 (min 40 (count form)))))
    (let [[head a b] (map strip-meta (elements form))]
      (cond
        (nil? head)                                   "()"
        (= head "ns")                                 "ns"
        (and a (= head "defmethod"))                  (str ns-name "/" a " " (squash (str b)))
        (and a (re-find #"^def" head))                (str ns-name "/" a)
        (and a (re-find #"^[^/]+/def" head))          (str head " " a)
        :else                                         (str head (when a (str " " (squash a))))))))

(defn- ns-name-of [chunks]
  (or (some (fn [{:keys [form]}]
              (when (str/starts-with? form "(")
                (let [[head nm] (map strip-meta (elements form))]
                  (when (= "ns" head) nm))))
            chunks)
      "user"))

(defn segment
  "Cut Clojure source `text` into keyed top-level forms:
     {:order [key] :forms {key text} :trailer text}
   Each form's text carries the comments and blank lines above it. Keys repeat
   only for repeated forms (two `(comment ...)`), which get a #n suffix.
   Throws ex-info ::unparseable on source the scanner cannot delimit."
  [text]
  (let [{:keys [chunks trailer]} (chunks (str text))
        nsn   (ns-name-of chunks)
        keyed (loop [[c & more] chunks seen {} acc []]
                (if-not c
                  acc
                  (let [k0 (form-key nsn (:form c))
                        n  (inc (get seen k0 0))
                        k  (if (= 1 n) k0 (str k0 " #" n))]
                    (recur more (assoc seen k0 n) (conj acc [k (:text c)])))))]
    {:order (mapv first keyed) :forms (into {} keyed) :trailer trailer}))

;; =============================================================================
;; Re-assembly
;; =============================================================================

(defn- place
  "Insert `k` into `spine` right after the nearest key before it in `order`
   that the spine already holds, or at the front."
  [spine order k]
  (let [before (take-while #(not= k %) order)
        anchor (last (filter (set spine) before))
        idx    (if anchor (inc (.indexOf ^java.util.List spine anchor)) 0)]
    (vec (concat (subvec spine 0 idx) [k] (subvec spine idx)))))

(defn render
  "Text of the merged forms `merged` {key text}: ours' order, then each key
   only theirs has placed after its nearest predecessor, then `trailer`."
  [merged ours-order theirs-order trailer]
  (let [spine (filterv #(contains? merged %) ours-order)
        spine (reduce (fn [sp k]
                        (if (or (not (contains? merged k)) (some #{k} sp)) sp (place sp theirs-order k)))
                      spine theirs-order)
        spine (reduce (fn [sp k] (if (some #{k} sp) sp (conj sp k))) spine (sort (keys merged)))]
    (str (apply str (map merged spine)) trailer)))

(defn- keep-trivia
  "merge-forms compares forms by MEANING, so a side that changed only comments
   or layout resolves to base. Take that side's text instead, so the edit is
   not lost."
  [merged resolutions b o t]
  (reduce-kv (fn [m k res]
               (if (and (= :unchanged res) (contains? m k))
                 (let [bt (get b k) ot (get o k) tt (get t k)]
                   (assoc m k (cond (and ot (not= ot bt)) ot
                                    (and tt (not= tt bt)) tt
                                    :else (get m k))))
                 m))
             merged resolutions))

(defn merge-file
  "Three-way merge of one Clojure file's texts (`base` may be nil: added on
   both sides) through `merge-forms`.
     {:clean? true :text merged-text}
     {:clean? false :conflicts [key]}          forms changed differently on both sides
     {:clean? false :reason :unparseable}      a side the scanner cannot delimit"
  [merge-forms base ours theirs]
  (let [sides (rescue nil (mapv segment [(or base "") ours theirs]))]
    (if (nil? sides)
      {:clean? false :conflicts [] :reason :unparseable}
      (let [[b o t] sides
            r (merge-forms (:forms b) (:forms o) (:forms t))]
        (if-not (:clean? r)
          {:clean? false :conflicts (vec (sort (keys (:conflicts r))))}
          (let [merged (keep-trivia (:merged r) (:resolutions r) (:forms b) (:forms o) (:forms t))
                text   (render merged (:order o) (:order t) (:trailer o))]
            (if (nil? (rescue nil (segment text)))
              {:clean? false :conflicts [] :reason :render-failed}
              {:clean? true :text text})))))))

(defn resolve-files
  "Resolve every conflicted file in `sides` {path {:base :ours :theirs}} with
   `merge-forms` (nil: no resolver). All or nothing:
     {:clean? true  :files {path text}}
     {:clean? false :conflicts [qn] :unresolved [{:path :reason :conflicts}]}
   A file is unresolved when it is not Clojure, when a side deleted it, when no
   resolver is available, or when a form conflicts."
  [merge-forms sides]
  (let [results (for [[path {:keys [base ours theirs]}] (sort-by key sides)]
                  (assoc (cond
                           (nil? merge-forms)          {:clean? false :conflicts [] :reason :resolver-unavailable}
                           (not (clojure-path? path))  {:clean? false :conflicts [] :reason :not-clojure}
                           (or (nil? ours) (nil? theirs)) {:clean? false :conflicts [] :reason :deleted-on-one-side}
                           :else (merge {:reason :form-conflict} (merge-file merge-forms base ours theirs)))
                         :path path))
        bad (remove :clean? results)]
    (if (empty? bad)
      {:clean? true :files (into {} (map (juxt :path :text)) results)}
      {:clean?     false
       :conflicts  (vec (mapcat :conflicts bad))
       :unresolved (mapv #(select-keys % [:path :reason :conflicts]) bad)})))
