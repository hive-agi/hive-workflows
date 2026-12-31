(ns hive-workflows.belt.fixture
  "Real git repositories in a temp dir, and a scripted wave whose members act
   like workers: they write files and commit inside the cwd they were given."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-workflows.belt.workspace :as ws]))

(defn temp-dir [prefix]
  (str (java.nio.file.Files/createTempDirectory
        prefix (make-array java.nio.file.attribute.FileAttribute 0))))

(defn sh! [dir & args]
  (let [r (ws/run {:dir dir :timeout-ms 60000} (vec args))]
    (when-not (zero? (:exit r))
      (throw (ex-info (str "command failed: " (str/join " " args)) r)))
    (:out r)))

(def ^:private fake-signer-script
  (str "#!/bin/sh\n"
       "for a in \"$@\"; do [ \"$a\" = --verify ] && exit 1; done\n"
       "cat >/dev/null\n"
       "echo '[GNUPG:] SIG_CREATED D 1 8 00 0 FAKE' >&2\n"
       "printf '%s\\n' '-----BEGIN PGP SIGNATURE-----' '' 'ZmFrZQ==' '-----END PGP SIGNATURE-----'\n"))

(defn fake-signer!
  "Write an executable stand-in for gpg under `root` that signs anything with a
   constant armoured block and verifies nothing. Returns its path."
  [root]
  (let [f (io/file root "fake-gpg")]
    (spit f fake-signer-script)
    (.setExecutable f true)
    (str f)))

(defn signed?
  "Whether commit `rev` in `repo` carries a signature header."
  [repo rev]
  (empty? (ws/unsigned-shas (sh! repo "git" "rev-list" "--format=raw" "-n" "1" rev))))

(defn git-repo!
  "A fresh repository at <root>/<name> on branch main with one commit holding
   `files` {relative-path content}. Returns its path. Its local config pins
   signing to a fake signer under <root> with commit.gpgsign true, so commits
   sign the same way on every host and never reach a real key."
  [root name files]
  (let [repo (str root "/" name)]
    (.mkdirs (io/file repo))
    (sh! repo "git" "init" "-q" "-b" "main")
    (sh! repo "git" "config" "user.email" "test@belt")
    (sh! repo "git" "config" "user.name" "belt test")
    (sh! repo "git" "config" "gpg.format" "openpgp")
    (sh! repo "git" "config" "gpg.program" (fake-signer! root))
    (sh! repo "git" "config" "commit.gpgsign" "true")
    (doseq [[f c] files]
      (io/make-parents (io/file repo f))
      (spit (io/file repo f) c))
    (sh! repo "git" "add" "-A")
    (sh! repo "git" "commit" "-qm" "init")
    repo))

(defn job [repo id & {:as extra}]
  (merge {:job/id id :job/title (str "Title " id) :job/brief (str "Do " id)
          :job/repo repo :job/verify (str "test -f " id ".txt")
          :job/provider "venice" :job/model "deepseek-v4-flash"}
         extra))

(defn- job-id-of-task [task]
  (second (re-find #"(?m)^id: (.+)$" task)))

(defn scripted-wave
  "A :wave-fn. `script` maps job id -> behaviour, default :commit.
     :commit       write <id>.txt, commit
     :no-commit    write <id>.txt, do not commit
     :bad-commit   commit a file that does not satisfy the verification
     :nothing      complete without touching anything
     [:escape dir] write escaped.txt into `dir` (the main checkout), then commit normally
     :fail         report a failed member
     :pending      report a pending member (timed-out wave)
   Records every step it received in `calls`."
  ([script] (scripted-wave script (atom [])))
  ([script calls]
   (fn [step run-id]
     (swap! calls conj {:step step :run-id run-id})
     {:outcomes
      (mapv (fn [task {:keys [cwd]}]
              (let [id (job-id-of-task task)
                    commit! #(do (sh! cwd "git" "add" "-A")
                                 (sh! cwd "git" "-c" "user.email=w@belt" "-c" "user.name=worker"
                                      "commit" "-qm" (str "work " id)))]
                (case (let [b (get script id :commit)] (if (vector? b) (first b) b))
                  :commit     (do (spit (io/file cwd (str id ".txt")) "done\n") (commit!)
                                  {:status :completed :result {:result (str "did " id)}})
                  :no-commit  (do (spit (io/file cwd (str id ".txt")) "done\n")
                                  {:status :completed :result {:result "done, trust me"}})
                  :bad-commit (do (spit (io/file cwd "other.txt") "nope\n") (commit!)
                                  {:status :completed :result {:result "all tests pass"}})
                  :nothing    {:status :completed :result {:result "nothing needed changing"}}
                  :escape     (do (spit (io/file (second (get script id)) "escaped.txt") "oops\n")
                                  (spit (io/file cwd (str id ".txt")) "done\n") (commit!)
                                  {:status :completed :result {:result "done"}})
                  :fail       {:status :failed :error-message "venice API error: 500"}
                  :pending    {:status :pending})))
            (:tasks step) (:providers step))})))
