(ns hive-workflows.belt.keep
  "The hive-keep mark a belt branch carries.

   A belt job's branch waits for review and is not merged in the session that
   made it, so the unfinished-branches Stop guard (hive-knowledge
   guard.branch-lifecycle) would block on it. That guard already skips any
   branch whose git config branch.<name>.hive-keep is nonblank; the belt sets
   that value when it creates the branch. The guard stays decoupled from the
   belt ledger, and a branch the belt did not create is still enforced.")

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def config-key
  "The key under branch.<name> that the Stop guard reads."
  "hive-keep")

(defn mark
  "The nonblank hive-keep value for `job`'s branch. It names the job, so a
   reader can tell whose branch it is and why it outlives the session."
  [job]
  (str "belt job " (or (:job/id job) "?")))

(defn config-args
  "git arguments (after `git`) that set `branch`'s hive-keep mark for `job`."
  [branch job]
  ["config" (str "branch." branch "." config-key) (mark job)])
