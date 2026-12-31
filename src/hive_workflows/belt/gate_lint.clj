(ns hive-workflows.belt.gate-lint
  "Pure manifest lint: checks that a :job/verify string does not aim at a
   subject wider than the job itself.  No I/O, no shelling, string in, data out.

   Rules are data -- see `rules`.  New rules are a new map in that vector and
   nothing else changes."
  (:require [clojure.string :as str]))

(def rules
  "Vector of lint rules.  Each is
     {:rule/id   <keyword>
      :rule/pred <fn of the verify string>
      :rule/hint <string naming the correct form>}

   Order matters: `findings` returns results in this order."
  [{:rule/id :gate/whole-file-style
    :rule/pred (fn [v]
                 (and (string? v)
                      (not (str/blank? v))
                      ;; grep targets $f or a bare path directly
                      (re-find #"grep.*\$f\b" v)
                      ;; style markers
                      (re-find #"(?i)\\x\{2014\}|with-redefs|TODO|\t" v)
                      ;; NOT downstream of git diff | grep '^+'
                      (not (re-find #"git diff.*grep '\^\+'" v))))
    :rule/hint "read only the added lines: `! git diff $b..HEAD -- $f | grep '^+' | grep -qP <pattern>`"}

   {:rule/id :gate/whole-repo-assertion
    :rule/pred (fn [v]
                 (and (string? v)
                      (not (str/blank? v))
                      ;; absolute claim about the whole tree: errors: 0 etc.
                      (re-find #"errors:\s+0" v)))
    :rule/hint "assert the delta, e.g. lint only the files the job changed, or compare against the base revision"}

   {:rule/id :gate/hand-counted
    :rule/pred (fn [v]
                 (and (string? v)
                      (not (str/blank? v))
                      ;; grep -c with a literal number comparison
                      (re-find #"grep\s+-c" v)
                      (re-find #"(=\s*['\"]?\d+['\"]?|-eq\s+\d+)" v)
                      ;; NOT a character-class range (e.g. [1-9]) used as a quantifier
                      (not (re-find #"\[[0-9]-[0-9]\]" v))))
    :rule/hint "derive the number from the pre-image in the gate itself (`git show $b:$f | grep -c ...`) instead of typing it"}])

(defn findings
  "Returns a vector of {:rule/id <kw> :rule/hint <string>} for every rule
   whose pred is true, in `rules` order.  Empty vector when the string is
   clean.  Nil or blank input returns empty -- never an error."
  [verify]
  (if (and (string? verify) (not (str/blank? verify)))
    (vec (for [r rules
               :when ((:rule/pred r) verify)]
           (select-keys r [:rule/id :rule/hint])))
    []))
