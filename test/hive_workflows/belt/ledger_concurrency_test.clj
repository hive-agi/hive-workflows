(ns hive-workflows.belt.ledger-concurrency-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-workflows.belt-addon :as addon]
            [hive-workflows.belt.fixture :as fx]
            [hive-workflows.belt.run :as run]
            [hive-workflows.belt.workspace :as ws]))

(defn- seed-run [ledger n]
  (run/save-run! ledger {:run-id "r" :records (into {} (for [i (range n)] [(str "j" i) {:verdict :belt/no-commit}]))}))

(defn- hammer!
  "n concurrent update-run! calls, each marking its own job. Returns the run as persisted."
  [ledger n]
  (seed-run ledger n)
  (let [start (promise)
        fs    (doall (for [i (range n)]
                       (future @start
                               (run/update-run! ledger "r" #(assoc-in % [:records (str "j" i) :review] {:decision :rejected :i i})))))]
    (deliver start true)
    (run! deref fs)
    (run/load-run ledger "r")))

(deftest concurrent-updates-to-one-run-all-persist
  (testing "file ledger"
    (let [persisted (hammer! (run/file-ledger (fx/temp-dir "belt-ledger")) 32)]
      (is (= 32 (count (keep :review (vals (:records persisted))))))))
  (testing "memory ledger"
    (let [persisted (hammer! (run/memory-ledger) 32)]
      (is (= 32 (count (keep :review (vals (:records persisted)))))))))

(defspec every-file-ledger-update-persists 25
  (prop/for-all [n (gen/choose 1 24)]
    (let [persisted (hammer! (run/file-ledger (fx/temp-dir "belt-ledger")) n)]
      (= (set (range n)) (set (keep (comp :i :review) (vals (:records persisted))))))))

(deftest update-of-an-absent-run-is-nil-and-writes-nothing
  (let [dir (fx/temp-dir "belt-ledger")
        l   (run/file-ledger dir)]
    (is (nil? (run/update-run! l "ghost" identity)))
    (is (empty? (run/list-runs l)))
    (is (nil? (run/update-run! (run/memory-ledger) "ghost" identity)))))

(deftest a-ledger-file-is-never-seen-half-written
  (let [dir (fx/temp-dir "belt-ledger")
        l   (run/file-ledger dir)
        big {:run-id "big" :records (into {} (for [i (range 400)] [(str "j" i) {:note (apply str (repeat 200 "x"))}]))}
        _   (run/save-run! l big)
        stop (atom false)
        reads (future (loop [bad 0] (if @stop bad
                                        (recur (+ bad (try (edn/read-string (slurp (io/file dir "big.edn"))) 0
                                                           (catch Exception _ 1)))))))]
    (dotimes [_ 30] (run/save-run! l big))
    (reset! stop true)
    (is (zero? @reads) "every concurrent read parsed")))

(deftest the-process-runner-reports-an-interrupt-for-what-it-is
  (let [result (promise)
        t (Thread. #(deliver result (ws/run {:timeout-ms 60000} ["bash" "-c" "sleep 5"])))]
    (.start t)
    (Thread/sleep 300)
    (.interrupt t)
    (let [r (deref result 10000 nil)]
      (is (true? (:interrupted? r)))
      (is (= -3 (:exit r))))))

(deftest a-slow-approve-answers-pending-and-still-completes
  (let [root (fx/temp-dir "belt-detached")
        repo (fx/git-repo! root "lib" {"a.txt" "a\n"})
        ctx  {:ledger    (run/file-ledger (str root "/ledger"))
              :workspace (ws/git-workspace {:root (str root "/wt")})
              :board     nil
              :wave-fn   (fx/scripted-wave {})}
        _    (run/run-belt! {:jobs [(fx/job repo "slow" :job/verify "sleep 1 && test -f slow.txt")]}
                            (assoc ctx :run-id "belt-slow"))
        approve (get-in addon/contribution ["belt" :handler :approve])]
    (binding [addon/*ctx* ctx
              addon/*detached-wait-ms* 50]
      (let [resp (edn/read-string (:text (approve {:run_id "belt-slow" :job_id "slow"})))]
        (is (true? (:pending resp)))
        (is (str/includes? (:hint resp) "belt status"))))
    (let [deadline (+ (System/currentTimeMillis) 30000)]
      (while (and (nil? (get-in (run/load-run (:ledger ctx) "belt-slow") [:records "slow" :review]))
                  (< (System/currentTimeMillis) deadline))
        (Thread/sleep 100)))
    (is (= :approved (get-in (run/load-run (:ledger ctx) "belt-slow") [:records "slow" :review :decision])))
    (is (.isFile (io/file repo "slow.txt")) "the detached approve merged")))
