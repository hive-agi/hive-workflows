(ns hive-workflows.belt.workspace-test
  "GitWorkspace against real repositories: nothing here is stubbed."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as result]
            [hive-workflows.belt.fixture :as fx]
            [hive-workflows.belt.workspace :as ws]))

(deftest prepare-creates-a-worktree-on-a-fresh-branch-and-carries-local-config
  (let [root (fx/temp-dir "belt-ws")
        repo (fx/git-repo! root "lib" {"a.txt" "a\n" ".gitignore" "local.deps.edn\n"})
        _    (spit (io/file repo "local.deps.edn") "{:deps {x/y {:local/root \"../sibling\"} z/w {:local/root \"/abs/p\"}}}")
        w    (ws/git-workspace {:root (str root "/wt")})
        r    (ws/prepare! w (fx/job repo "card-1") {})
        wsp  (:ok r)]
    (is (result/ok? r))
    (is (= (str root "/wt/lib/card-1") (:path wsp)))
    (is (= "belt/card-1" (:branch wsp)))
    (is (= (:base-sha wsp) (:start-sha wsp)))
    (is (str/includes? (fx/sh! repo "git" "worktree" "list") (:path wsp)))
    (testing "relative :local/root is rewritten to the sibling of the REPOSITORY, absolute left alone"
      (let [carried (slurp (io/file (:path wsp) "local.deps.edn"))]
        (is (str/includes? carried (str ":local/root \"" (.getCanonicalPath (io/file root "sibling")) "\"")))
        (is (str/includes? carried ":local/root \"/abs/p\""))))
    (testing "a fresh worktree has no commits and is clean, carried config notwithstanding"
      (is (= {:commits 0 :dirty? false}
             (select-keys (ws/inspect w wsp) [:commits :dirty?]))))
    (testing "a second prepare of the same job is refused, never silently reused"
      (is (= :belt/branch-exists (:error (ws/prepare! w (fx/job repo "card-1") {})))))))

(deftest a-carried-file-the-repository-does-not-ignore-is-still-not-dirt
  (let [root (fx/temp-dir "belt-ws")
        repo (fx/git-repo! root "lib" {"a.txt" "a\n"})
        _    (spit (io/file repo "local.deps.edn") "{:deps {}}")
        w    (ws/git-workspace {:root (str root "/wt")})
        wsp  (:ok (ws/prepare! w (fx/job repo "c") {}))]
    (is (= ["local.deps.edn"] (:carried wsp)))
    (is (str/includes? (fx/sh! (:path wsp) "git" "status" "--porcelain") "?? local.deps.edn")
        "precondition: git itself reports the carried file as untracked")
    (is (false? (:dirty? (ws/inspect w wsp))))
    (spit (io/file (:path wsp) "stray.txt") "x")
    (is (= ["?? stray.txt"] (:dirty (ws/inspect w wsp))) "a real untracked file still is")))

(deftest prepare-refuses-bad-inputs
  (let [root (fx/temp-dir "belt-ws")
        repo (fx/git-repo! root "lib" {"a.txt" "a\n"})
        w    (ws/git-workspace {:root (str root "/wt")})]
    (is (= :belt/not-a-repository (:error (ws/prepare! w (fx/job (str root "/nope") "c") {}))))
    (is (= :belt/unknown-base (:error (ws/prepare! w (fx/job repo "c" :job/base "no-such-branch") {}))))
    (.mkdirs (io/file root "wt/lib/c"))
    (is (= :belt/worktree-exists (:error (ws/prepare! w (fx/job repo "c") {}))))))

(deftest inspect-counts-only-the-workers-commits-and-sees-dirt
  (let [root (fx/temp-dir "belt-ws")
        repo (fx/git-repo! root "lib" {"a.txt" "a\n"})
        w    (ws/git-workspace {:root (str root "/wt")})
        wsp  (:ok (ws/prepare! w (fx/job repo "c") {}))
        p    (:path wsp)]
    (spit (io/file p "c.txt") "x\n")
    (is (= {:commits 0 :dirty? true} (select-keys (ws/inspect w wsp) [:commits :dirty?])))
    (fx/sh! p "git" "add" "-A")
    (fx/sh! p "git" "-c" "user.email=w@w" "-c" "user.name=w" "commit" "-qm" "w")
    (let [i (ws/inspect w wsp)]
      (is (= 1 (:commits i)))
      (is (false? (:dirty? i)))
      (is (str/includes? (:diffstat i) "c.txt")))))

(deftest verify-runs-in-the-worktree-and-reports-the-exit
  (let [root (fx/temp-dir "belt-ws")
        repo (fx/git-repo! root "lib" {"a.txt" "a\n"})
        w    (ws/git-workspace {:root (str root "/wt")})
        wsp  (:ok (ws/prepare! w (fx/job repo "c") {}))]
    (is (= 1 (:exit (ws/verify! w (fx/job repo "c") wsp))) "c.txt is not there yet")
    (spit (io/file (:path wsp) "c.txt") "x\n")
    (is (= 0 (:exit (ws/verify! w (fx/job repo "c") wsp))))
    (is (str/includes? (:out (ws/verify! w (fx/job repo "c" :job/verify "pwd") wsp)) (:path wsp)))))

(deftest run-kills-a-command-that-outlives-its-timeout
  (let [t0 (System/currentTimeMillis)
        r  (ws/run {:timeout-ms 500} ["bash" "-c" "sleep 30"])]
    (is (:timed-out? r))
    (is (= -1 (:exit r)))
    (is (< (- (System/currentTimeMillis) t0) 10000))))

(deftest run-reports-a-command-that-cannot-start
  (is (= -2 (:exit (ws/run {} ["/no/such/binary-belt"])))))

(deftest dependency-branches-are-merged-before-the-worker-starts
  (let [root (fx/temp-dir "belt-ws")
        repo (fx/git-repo! root "lib" {"a.txt" "a\n"})
        w    (ws/git-workspace {:root (str root "/wt")})
        commit-in (fn [wsp f]
                    (spit (io/file (:path wsp) f) (str f "\n"))
                    (fx/sh! (:path wsp) "git" "add" "-A")
                    (fx/sh! (:path wsp) "git" "-c" "user.email=w@w" "-c" "user.name=w" "commit" "-qm" f))
        d1 (:ok (ws/prepare! w (fx/job repo "d1") {}))
        d2 (:ok (ws/prepare! w (fx/job repo "d2") {}))]
    (commit-in d1 "d1.txt")
    (commit-in d2 "d2.txt")
    (let [r (ws/prepare! w (fx/job repo "child") {:base-ref (:branch d1) :merge-refs [(:branch d2)]})
          c (:ok r)]
      (is (result/ok? r))
      (is (.isFile (io/file (:path c) "d1.txt")))
      (is (.isFile (io/file (:path c) "d2.txt")))
      (is (= 0 (:commits (ws/inspect w c))) "the merge commit is the start, not the worker's work"))))

(deftest a-conflicting-dependency-merge-refuses-and-cleans-up
  (let [root (fx/temp-dir "belt-ws")
        repo (fx/git-repo! root "lib" {"a.txt" "a\n"})
        w    (ws/git-workspace {:root (str root "/wt")})
        edit (fn [wsp content]
               (spit (io/file (:path wsp) "a.txt") content)
               (fx/sh! (:path wsp) "git" "add" "-A")
               (fx/sh! (:path wsp) "git" "-c" "user.email=w@w" "-c" "user.name=w" "commit" "-qm" "edit"))
        d1 (:ok (ws/prepare! w (fx/job repo "d1") {}))
        d2 (:ok (ws/prepare! w (fx/job repo "d2") {}))]
    (edit d1 "one\n")
    (edit d2 "two\n")
    (let [r (ws/prepare! w (fx/job repo "child") {:base-ref (:branch d1) :merge-refs [(:branch d2)]})]
      (is (= :belt/dependency-merge-conflict (:error r)))
      (is (not (.exists (io/file root "wt/lib/child"))))
      (is (not (str/includes? (fx/sh! repo "git" "branch") "belt/child"))))))

(deftest merge-and-discard
  (let [root (fx/temp-dir "belt-ws")
        repo (fx/git-repo! root "lib" {"a.txt" "a\n"})
        w    (ws/git-workspace {:root (str root "/wt")})
        j    (fx/job repo "c")
        wsp  (:ok (ws/prepare! w j {}))]
    (spit (io/file (:path wsp) "c.txt") "x\n")
    (fx/sh! (:path wsp) "git" "add" "-A")
    (fx/sh! (:path wsp) "git" "-c" "user.email=w@w" "-c" "user.name=w" "commit" "-qm" "w")
    (let [m (ws/merge! w j wsp)]
      (is (result/ok? m))
      (is (.isFile (io/file repo "c.txt")))
      (is (str/includes? (fx/sh! repo "git" "log" "-1" "--format=%s") "belt: Title c (c)")))
    (let [d (ws/discard! w wsp)]
      (is (result/ok? d))
      (is (not (.exists (io/file (:path wsp)))))
      (is (not (str/includes? (fx/sh! repo "git" "branch") "belt/c"))))))

(deftest a-conflicting-approval-merge-is-aborted-and-leaves-the-checkout-clean
  (let [root (fx/temp-dir "belt-ws")
        repo (fx/git-repo! root "lib" {"a.txt" "a\n"})
        w    (ws/git-workspace {:root (str root "/wt")})
        j    (fx/job repo "c")
        wsp  (:ok (ws/prepare! w j {}))]
    (spit (io/file (:path wsp) "a.txt") "worker\n")
    (fx/sh! (:path wsp) "git" "-c" "user.email=w@w" "-c" "user.name=w" "commit" "-qam" "w")
    (spit (io/file repo "a.txt") "human\n")
    (fx/sh! repo "git" "commit" "-qam" "h")
    (let [m (ws/merge! w j wsp)]
      (is (= :belt/merge-failed (:error m)))
      (is (= "" (str/trim (fx/sh! repo "git" "status" "--porcelain"))))
      (is (= "human\n" (slurp (io/file repo "a.txt")))))))

(deftest merges-pass-S-unless-signing-is-left-to-config
  (is (= ["merge" "-S" "--no-ff" "-m" "msg" "belt/c"]
         (ws/merge-args :required "--no-ff" "-m" "msg" "belt/c")))
  (is (= ["merge" "--no-ff" "belt/c"] (ws/merge-args :config "--no-ff" "belt/c")))
  (is (= ["merge" "-S" "--no-edit" "--no-ff" "belt/d"]
         (ws/dependency-merge-args :required "belt/d"))
      "a signed dependency merge keeps the configured identity the signature must match")
  (is (= ["-c" "user.name=hive-belt" "-c" "user.email=belt@hive.local"
          "merge" "--no-edit" "--no-ff" "belt/d"]
         (ws/dependency-merge-args :config "belt/d")))
  (is (= :required (:signing (ws/git-workspace))) "signing is required unless the caller opts out"))

(deftest unsigned-shas-reads-the-signature-header-not-the-message
  (let [raw (str "commit aaa\ntree t\nparent p\nauthor a <a> 1 +0000\ncommitter a <a> 1 +0000\n"
                 "gpgsig -----BEGIN PGP SIGNATURE-----\n \n ZmFrZQ==\n -----END PGP SIGNATURE-----\n\n    signed\n"
                 "commit bbb\ntree t\nauthor a <a> 1 +0000\ncommitter a <a> 1 +0000\n\n"
                 "    unsigned, although\n    gpgsig in the message\n"
                 "commit ccc\ntree t\ncommitter a <a> 1 +0000\ngpgsig-sha256 -----BEGIN SSH SIGNATURE-----\n\n    sha256\n")]
    (is (= ["bbb"] (ws/unsigned-shas raw)))
    (is (= [] (ws/unsigned-shas "")))))

(defn- unsigned-config-repo!
  "A fixture repo whose own config does NOT ask for signing, and a workspace on it."
  [root]
  (let [repo (fx/git-repo! root "lib" {"a.txt" "a\n"})]
    (fx/sh! repo "git" "config" "commit.gpgsign" "false")
    repo))

(defn- worker-commit! [wsp f & flags]
  (spit (io/file (:path wsp) f) "x\n")
  (fx/sh! (:path wsp) "git" "add" "-A")
  (apply fx/sh! (:path wsp) (concat ["git" "-c" "user.email=w@w" "-c" "user.name=w" "commit" "-qm" f] flags)))

(deftest the-approval-merge-commit-is-signed-even-when-git-config-does-not-ask
  (let [root (fx/temp-dir "belt-ws")
        repo (unsigned-config-repo! root)
        w    (ws/git-workspace {:root (str root "/wt")})
        j    (fx/job repo "c")
        wsp  (:ok (ws/prepare! w j {}))]
    (worker-commit! wsp "c.txt" "-S")
    (let [m (ws/merge! w j wsp)]
      (is (result/ok? m))
      (is (= (get-in m [:ok :merge-sha]) (str/trim (fx/sh! repo "git" "rev-parse" "HEAD"))))
      (is (fx/signed? repo "HEAD") "merge! signed its merge commit"))
    (testing "under :config the same merge is unsigned, so -S is what signs it"
      (let [w2  (ws/git-workspace {:root (str root "/wt2") :signing :config})
            j2  (fx/job repo "e")
            ws2 (:ok (ws/prepare! w2 j2 {}))]
        (worker-commit! ws2 "e.txt" "-S")
        (is (result/ok? (ws/merge! w2 j2 ws2)))
        (is (not (fx/signed? repo "HEAD")))))))

(deftest a-dependency-merge-commit-is-signed-by-the-configured-identity
  (let [root (fx/temp-dir "belt-ws")
        repo (unsigned-config-repo! root)
        w    (ws/git-workspace {:root (str root "/wt")})
        d1   (:ok (ws/prepare! w (fx/job repo "d1") {}))
        d2   (:ok (ws/prepare! w (fx/job repo "d2") {}))]
    (worker-commit! d1 "d1.txt" "-S")
    (worker-commit! d2 "d2.txt" "-S")
    (let [c (:ok (ws/prepare! w (fx/job repo "child") {:base-ref (:branch d1) :merge-refs [(:branch d2)]}))]
      (is (some? c))
      (is (fx/signed? (:path c) "HEAD"))
      (is (= "belt test <test@belt>" (str/trim (fx/sh! (:path c) "git" "log" "-1" "--format=%cn <%ce>")))))))

(deftest merge-refuses-a-branch-that-would-bring-an-unsigned-commit
  (let [root (fx/temp-dir "belt-ws")
        repo (unsigned-config-repo! root)
        w    (ws/git-workspace {:root (str root "/wt")})
        j    (fx/job repo "c")
        wsp  (:ok (ws/prepare! w j {}))
        head (str/trim (fx/sh! repo "git" "rev-parse" "HEAD"))]
    (worker-commit! wsp "c.txt")
    (let [sha (str/trim (fx/sh! (:path wsp) "git" "rev-parse" "HEAD"))
          m   (ws/merge! w j wsp)]
      (is (= :belt/unsigned-commits (:error m)))
      (is (= [sha] (:commits m)))
      (is (= head (str/trim (fx/sh! repo "git" "rev-parse" "HEAD"))) "nothing was merged")
      (is (not (.exists (io/file repo "c.txt")))))))

(deftest a-real-ssh-signature-on-the-merge-commit-verifies
  (let [root (fx/temp-dir "belt-ws")
        key  (str root "/signing-key")
        gen  (ws/run {:dir root :timeout-ms 30000}
                     ["ssh-keygen" "-q" "-t" "ed25519" "-N" "" "-C" "test@belt" "-f" key])]
    (if-not (zero? (:exit gen))
      (println "SKIP a-real-ssh-signature-on-the-merge-commit-verifies: ssh-keygen unavailable:" (:out gen))
      (let [repo (unsigned-config-repo! root)
            _    (spit (io/file root "allowed_signers")
                       (str "test@belt,w@w " (str/trim (slurp (str key ".pub"))) "\n"))
            _    (doseq [[k v] {"gpg.format" "ssh" "user.signingkey" key
                                "gpg.ssh.allowedSignersFile" (str root "/allowed_signers")}]
                   (fx/sh! repo "git" "config" k v))
            w    (ws/git-workspace {:root (str root "/wt")})
            j    (fx/job repo "c")
            wsp  (:ok (ws/prepare! w j {}))]
        (worker-commit! wsp "c.txt" "-S")
        (is (result/ok? (ws/merge! w j wsp)))
        (is (= "G" (str/trim (fx/sh! repo "git" "log" "-1" "--format=%G?"))))))))

(defspec absolutize-rewrites-exactly-the-relative-local-roots 200
  (prop/for-all [paths (gen/vector (gen/tuple gen/boolean
                                              (gen/fmap #(apply str %) (gen/vector gen/char-alphanumeric 1 8)))
                                   0 5)]
    (let [text (str "{:deps {"
                    (str/join " " (map-indexed (fn [i [abs? p]]
                                                 (str "a/l" i " {:local/root \"" (if abs? (str "/" p) (str "../" p)) "\"}"))
                                               paths))
                    "}}")
          out  (ws/absolutize-local-roots text "/base/repo")
          roots (map second (re-seq #":local/root \"([^\"]+)\"" out))]
      (and (= (count paths) (count roots))
           (every? #(str/starts-with? % "/") roots)
           (every? true? (map (fn [[abs? p] r] (if abs? (= r (str "/" p)) (= r (str "/base/" p))))
                              paths roots))))))
