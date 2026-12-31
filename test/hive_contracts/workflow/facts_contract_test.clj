(ns hive-contracts.workflow.facts-contract-test
  "hive-test facets over the m/=> contracts of hive-contracts.workflow.facts:
   trifectas (conformance / relation / mutation) for the predicates, the
   canonicalisers and the vocabulary seam, and an instrumented run of every
   contracted fn.

   `Fact` is a :cat REGEX schema, which hive-test reads as an ARGLIST and
   would spread over several arguments; wrapping it as `[:and Fact vector?]`
   makes it one argument. The predicate facets use deftrifecta-from-schema
   with a hand-written oracle rather than deftrifecta-predicate, because no
   schema corruptions can be derived from a regex schema."
  (:require [clojure.test :refer [deftest is]]
            [malli.core :as m]
            [malli.instrument :as mi]
            [hive-schemas.test :as hst]
            [hive-contracts.workflow.facts :as facts]))

(def ^:private OneFact [:and facts/Fact vector?])

(def ^:private FactOrJunk
  "Facts, plus the near-misses a predicate must refuse."
  [:or OneFact
   [:vector :keyword]
   [:vector :symbol]
   [:tuple :qualified-keyword [:map-of :keyword :int]]
   :qualified-keyword :string :nil])

(defn- ground? [x]
  (or (keyword? x) (string? x) (boolean? x) (int? x) (double? x)))

(defn- fact-oracle
  "Independent spelling of the Fact rule: sequential, qualified-kw head,
   ground-literal tail."
  [x]
  (boolean (and (sequential? x)
                (qualified-keyword? (first x))
                (every? ground? (rest x)))))

(hst/deftrifecta-from-schema fact-is-the-fact-rule
  facts/fact?
  {:in  FactOrJunk
   :out :boolean
   :rel (fn [in out] (= out (fact-oracle in)))})

(hst/deftrifecta-from-schema fact-set-is-a-set-of-facts
  facts/fact-set?
  {:in  [:or facts/FactSet [:set FactOrJunk] [:vector OneFact] :nil]
   :out :boolean
   :rel (fn [in out] (= out (and (set? in) (every? fact-oracle in))))})

(hst/deftrifecta-from-schema edn->fact-canonicalises-to-a-vector
  facts/edn->fact
  {:in  OneFact
   :out OneFact
   :rel (fn [in out] (= (vec in) out))})

(hst/deftrifecta-from-schema fact-set-round-trips
  facts/fact-set->edn
  {:in  facts/FactSet
   :out facts/FactSet
   :rel (fn [in out] (= in (facts/edn->fact-set out)))})

(hst/deftrifecta-from-schema register-fact-refuses-unqualified-ids
  facts/register-fact!
  {:in  [:map [:id [:or :qualified-keyword :keyword :string :int]]
         [:doc {:optional true} [:maybe :string]]]
   :out [:or [:map [:ok :qualified-keyword]]
         [:map [:error [:= :facts/unnamespaced-fact]]]]
   :rel (fn [{:keys [id]} out]
          (if (qualified-keyword? id)
            (and (= id (:ok out)) (facts/known-fact? id))
            (= :facts/unnamespaced-fact (:error out))))})

(hst/deftrifecta-from-schema explain-fact-is-nil-iff-fact
  facts/explain-fact
  {:in  FactOrJunk
   :out [:maybe :map]
   :rel (fn [in out] (= (nil? out) (fact-oracle in)))})

(deftest every-public-fn-carries-a-contract
  (is (= '#{fact? fact-set? explain-fact explain-fact-set edn->fact fact->edn
            edn->fact-set fact-set->edn register-fact! known-fact? fact-doc list-facts}
         (set (keys (get (m/function-schemas) 'hive-contracts.workflow.facts))))))

(deftest contracts-hold-under-instrumentation
  (let [filters [(mi/-filter-ns 'hive-contracts.workflow.facts)]]
    (mi/instrument! {:filters filters
                     :report  (fn [t d] (throw (ex-info (str t) (or d {}))))})
    (try
      (is (true? (facts/fact? [:c.t/a 1])))
      (is (false? (facts/fact-set? [[:c.t/a]])))
      (is (= [:c.t/a "x" 1] (facts/edn->fact (list :c.t/a "x" 1))))
      (is (= [:c.t/a] (facts/fact->edn [:c.t/a])))
      (is (= #{[:c.t/a]} (facts/edn->fact-set [[:c.t/a]])))
      (is (= #{[:c.t/a]} (facts/fact-set->edn #{[:c.t/a]})))
      (is (map? (facts/explain-fact-set [[:c.t/a]])))
      (is (= :c.t/registered (:ok (facts/register-fact! {:id :c.t/registered :doc "d"}))))
      (is (= :facts/unnamespaced-fact (:error (facts/register-fact! {:id :bare}))))
      (is (true? (facts/known-fact? :c.t/registered)))
      (is (= "d" (facts/fact-doc :c.t/registered)))
      (is (nil? (facts/fact-doc :c.t/never)))
      (is (vector? (facts/list-facts)))
      (finally (mi/unstrument! {:filters filters})))))
