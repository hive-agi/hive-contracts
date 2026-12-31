(ns hive-contracts.agent.session-state-test
  "Facets for the session-state ADT: hive-test trifectas over the m/=>
   contracts' own schemas, plus an instrumented run proving the declared
   SessionState shape is the value `from-keyword` really builds."
  (:require [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [malli.instrument :as mi]
            [hive-contracts.agent.session-state :as ss]
            [hive-schemas.test :as hst]))

(def ^:private StateInput
  "What callers hand `from-keyword`: a variant, its string spelling, or junk."
  [:or ss/StateKw [:enum "session/done" "session/idle" "nope"]
   :keyword :string :int :nil])

(defn- expected-kw
  "The variant keyword `from-keyword` must answer for `in`, or nil."
  [in]
  (let [k (cond (keyword? in) in (string? in) (keyword in) :else nil)]
    (when (contains? ss/all-states k) k)))

(hst/deftrifecta-from-schema from-keyword-reads-variants
  ss/from-keyword
  {:in  StateInput
   :out [:maybe ss/SessionState]
   :rel (fn [in out] (= (expected-kw in) (some-> out ss/to-keyword)))})

(hst/deftrifecta-from-schema valid-state-is-membership
  ss/valid-state?
  {:in  StateInput
   :out :boolean
   :rel (fn [in out] (= out (contains? ss/all-states in)))})

(hst/deftrifecta-from-schema to-keyword-inverts-from-keyword
  ss/to-keyword
  {:in  ss/SessionState
   :out ss/StateKw
   :rel (fn [in out] (= in (ss/from-keyword out)))})

(hst/deftrifecta-from-schema terminal-is-terminal-membership
  ss/terminal?
  {:in  [:maybe ss/SessionState]
   :out :boolean
   :rel (fn [in out] (= out (contains? ss/terminal-states (:adt/variant in))))})

(hst/deftrifecta-from-schema active-is-active-membership
  ss/active?
  {:in  [:maybe ss/SessionState]
   :out :boolean
   :rel (fn [in out] (= out (contains? ss/active-states (:adt/variant in))))})

(deftest terminal-and-active-partition-every-variant
  (doseq [k ss/all-states
          :let [s (ss/from-keyword k)]]
    (is (not= (ss/terminal? s) (ss/active? s)) (str k))))

(deftest every-public-fn-carries-a-contract
  (is (= #{'valid-state? 'from-keyword 'to-keyword 'terminal? 'active?
           'agent-session-state 'agent-session-state? '->agent-session-state}
         (set (keys (get (m/function-schemas) 'hive-contracts.agent.session-state))))))

(deftest contracts-hold-under-instrumentation
  (let [filters [(mi/-filter-ns 'hive-contracts.agent.session-state)]]
    (mi/instrument! {:filters filters :report (fn [t d] (throw (ex-info (str t) d)))})
    (try
      (testing "the real ADT value conforms to SessionState in and out"
        (doseq [k ss/all-states
                :let [s (ss/from-keyword k)]]
          (is (m/validate ss/SessionState s))
          (is (= k (ss/to-keyword s)))
          (is (boolean? (ss/terminal? s)))
          (is (boolean? (ss/active? s)))))
      (testing "junk input is nil, not a contract violation"
        (is (nil? (ss/from-keyword 42)))
        (is (nil? (ss/from-keyword "nope")))
        (is (false? (ss/terminal? nil))))
      (finally (mi/unstrument! {:filters filters})))))
