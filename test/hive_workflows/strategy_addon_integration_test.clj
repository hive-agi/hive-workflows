(ns hive-workflows.strategy-addon-integration-test
  "Exercise the IAddon lifecycle against isolated host registry ports. The
   addon supplies real hooks, normalization and validation; no hive-mcp host
   concretion is required on the hive-workflows test classpath."
  (:require [clojure.test.check.generators :as gen]
            [hive-addon.protocol :as addon]
            [hive-spi.workflow.strategy :as spi]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-workflows.strategy-addon :as workflow]))

(def ^:private owner "hive.workflows.strategy")
(def ^:private methods #{:dag-wave :saa :forge-belt :ling-wave})
(def ^:private witness-owner "strategy-integration-witness")

(defn- fixture-addon []
  (reify addon/IAddon
    (addon-id [_] owner)
    (addon-type [_] :native)
    (capabilities [_] #{:workflow-method})
    (initialize! [_ _] {:success? true :metadata (workflow/install!)})
    (shutdown! [_] (workflow/stop!) {:success? true})
    (tools [_] [])
    (schema-extensions [_] [])
    (excluded-tools [_] #{})
    (hooks [_] (workflow/hooks))
    (health [_] {:status :ok})))

(defn- install-ports!
  "Bind the names the addon resolves to an isolated in-memory host, not globals."
  [registry]
  (let [strategy-ns (create-ns 'hive-mcp.workflows.strategy-registry)
        field-ns (create-ns 'hive-mcp.plan.field-registry)]
    (intern strategy-ns 'all-methods (fn [] (keys (:methods @registry))))
    (intern strategy-ns 'register-by-key!
            (fn [owner _ entries]
              (swap! registry update :methods into
                     (map (fn [entry] [(:method entry) (assoc entry :owner (keyword owner))]) entries))
              (mapv :method entries)))
    (intern strategy-ns 'deregister-by-owner!
            (fn [owner]
              (swap! registry update :methods
                     (fn [entries] (into {} (remove (fn [[_ e]] (= (keyword owner) (:owner e))) entries))))))
    (intern field-ns 'register-by-key!
            (fn [owner _ spec]
              (swap! registry assoc-in [:fields (:key spec)] (assoc spec :owner (keyword owner)))))
    (intern field-ns 'deregister-by-owner!
            (fn [owner]
              (swap! registry update :fields
                     (fn [entries] (into {} (remove (fn [[_ e]] (= (keyword owner) (:owner e))) entries))))))))

(defn- validate-plan [registry method]
  (let [fields (:fields @registry)
        default-spec (:default-method fields)
        step-spec (:method fields)
        default ((:normalize default-spec) "saa")
        explicit ((:normalize step-spec) method)
        inherited ((:normalize step-spec) default)
        validation ((:validate step-spec) explicit)]
    (if validation
      {:valid? false :phase :fields :unknown? (= :plan/unknown-method (:error validation))
       :inherited nil :explicit nil :default nil}
      {:valid? true :phase nil :unknown? false
       :inherited inherited :explicit explicit :default default})))

(defn exercise-strategy-addon
  "Install via IAddon, apply contributed field gate, and stop by owner."
  [method]
  (let [stub (fixture-addon)
        registry (atom {:methods {} :fields {:witness {:owner witness-owner}}})]
    (install-ports! registry)
    (try
      (let [registered? (= owner (addon/addon-id stub))
            initialized? (:success? (addon/initialize! stub {}))
            installed (set (keys (:methods @registry)))
            owned? (every? #(and (spi/workflow-strategy-entry? (get-in @registry [:methods %]))
                                 (= (keyword owner) (get-in @registry [:methods % :owner]))) methods)
            step-spec (get-in @registry [:fields :method])
            plan-spec (get-in @registry [:fields :default-method])
            validated (validate-plan registry method)
            shutdown? (:success? (addon/shutdown! stub))]
        (merge {:requested method
                :registered? registered? :initialized? initialized?
                :methods (select-keys (zipmap installed (repeat true)) methods)
                :owned? owned?
                :step-owner (some-> step-spec :owner str (subs 1))
                :plan-owner (some-> plan-spec :owner str (subs 1))
                :shutdown? shutdown?
                :removed? (and (every? #(nil? (get-in @registry [:methods %])) methods)
                               (nil? (get-in @registry [:fields :method]))
                               (nil? (get-in @registry [:fields :default-method])))
                :witness? (= witness-owner (get-in @registry [:fields :witness :owner]))}
               validated))
      (finally
        (workflow/stop!)
        (remove-ns 'hive-mcp.workflows.strategy-registry)
        (remove-ns 'hive-mcp.plan.field-registry)))))

(defn- expected [method]
  {:requested method
   :registered? true :initialized? true
   :methods {:dag-wave true :saa true :forge-belt true :ling-wave true}
   :owned? true :step-owner owner :plan-owner owner
   :valid? (contains? methods method)
   :phase (when-not (contains? methods method) :fields)
   :unknown? (not (contains? methods method))
   :inherited (when (contains? methods method) :saa)
   :explicit (when (contains? methods method) method)
   :default (when (contains? methods method) :saa)
   :shutdown? true :removed? true :witness? true})

(deftrifecta strategy-addon-port-contract
  hive-workflows.strategy-addon-integration-test/exercise-strategy-addon
  {:golden-path "test/golden/hive-workflows/strategy-addon.edn"
   :cases {:dag-wave :dag-wave :saa :saa :forge-belt :forge-belt
           :ling-wave :ling-wave :unknown :not-installed}
   :gen (gen/elements [:dag-wave :saa :forge-belt :ling-wave :not-installed])
   :pred (fn [result] (= (expected (:requested result)) result))
   :num-tests 12
   :mutations [["reject-all" (fn [method] (assoc (expected method) :valid? false))]
               ["accept-all" (fn [method] (assoc (expected method) :valid? true))]]})

(defn exercise-rollback
  "Fail at the second plan field after strategies and one field are installed.
   Owner removal must leave the witness alone, and a later install can retry."
  [fail?]
  (let [registry (atom {:methods {} :fields {:witness {:owner witness-owner}}})
        calls (atom 0)]
    (install-ports! registry)
    (try
      (let [field-ns (find-ns 'hive-mcp.plan.field-registry)
            register-field! (var-get (ns-resolve field-ns 'register-by-key!))]
        (intern field-ns 'register-by-key!
                (fn [owner k spec]
                  (when (and fail? (= 2 (swap! calls inc)))
                    (throw (ex-info "second field refused" {:field k})))
                  (register-field! owner k spec)))
        (let [result (workflow/install!)
              after (select-keys @registry [:methods :fields])
              retry (when fail? (workflow/install!))]
          {:failed? (boolean (:error result))
           :reported (vec (:registered result))
           :methods-left (count (:methods after))
           :fields-left (set (keys (:fields after)))
           :retry-count (when fail? (:total retry))
           :witness? (= witness-owner (get-in @registry [:fields :witness :owner]))}))
      (finally
        (workflow/stop!)
        (remove-ns 'hive-mcp.workflows.strategy-registry)
        (remove-ns 'hive-mcp.plan.field-registry)))))

(deftrifecta strategy-addon-rollback-contract
  hive-workflows.strategy-addon-integration-test/exercise-rollback
  {:golden-path "test/golden/hive-workflows/strategy-addon-rollback.edn"
   :cases {:failure true :success false}
   :gen (gen/elements [true false])
   :pred (fn [result]
           (and (:witness? result)
                (if (:failed? result)
                  (and (empty? (:reported result))
                       (zero? (:methods-left result))
                       (= #{:witness} (:fields-left result))
                       (= 6 (:retry-count result)))
                  (and (= 6 (count (:reported result)))
                       (= 4 (:methods-left result))
                       (= #{:witness :method :default-method} (:fields-left result))))))
   :num-tests 12
   :mutations [["partial-owner-left" (fn [fail?]
                                      (assoc (exercise-rollback fail?) :methods-left 1))]
               ["false-failure" (fn [fail?]
                                  (assoc (exercise-rollback fail?) :failed? (not fail?)))]]})
