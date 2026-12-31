(ns hive-contracts.workflow.facts-test
  "Contract + property tests for hive-contracts.workflow.facts — Fact / FactSet malli
   value-objects, EDN round-trip, and the closed fact-vocabulary safety rule.
   Uses malli + test.check directly (hive-spi core carries no hive-test dep);
   the hive-schemas.test free-coverage proof lives in hive-schemas."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.edn :as edn]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.properties :as prop]
            [malli.core :as m]
            [malli.generator :as mg]
            [hive-dsl.result :as r]
            [hive-spi.schema.registry :as reg]
            [hive-contracts.workflow.facts :as facts]))

;; ---------------------------------------------------------------------------
;; Schema validation — fact? / fact-set?
;; ---------------------------------------------------------------------------

(deftest fact-predicate-accepts-and-rejects
  (testing "propositional fact (no args) validates"
    (is (facts/fact? [:tests/green])))
  (testing "fact with ground literal args validates"
    (is (facts/fact? [:carto/scanned "hive-spi"]))
    (is (facts/fact? [:method/chosen :dag-wave]))
    (is (facts/fact? [:budget/spent 42 0.5 true])))
  (testing "non-facts are rejected"
    (is (not (facts/fact? [])))                     ; empty — no predicate head
    (is (not (facts/fact? ["tests-green"])))        ; head not a keyword
    (is (not (facts/fact? [:foo])))                 ; head not namespaced
    (is (not (facts/fact? [:tests/green 'sym])))    ; symbol arg = variable
    (is (not (facts/fact? [:a/b {:m 1}])))          ; map arg not a ground literal
    (is (not (facts/fact? :tests/green)))           ; not sequential
    (is (not (facts/fact? nil)))))

(deftest fact-set-predicate-accepts-and-rejects
  (testing "a set of facts validates (incl. empty)"
    (is (facts/fact-set? #{}))
    (is (facts/fact-set? #{[:tests/green] [:work/committed]})))
  (testing "non-fact-sets are rejected"
    (is (not (facts/fact-set? [[:tests/green]])))   ; vector, not a set
    (is (not (facts/fact-set? #{[:foo]})))          ; member not a fact
    (is (not (facts/fact-set? nil)))))

(deftest schemas-are-registered-single-source
  (testing "Fact / FactSet / GroundLiteral resolve through the hive registry"
    (is (reg/validate :hive.workflow.facts/fact [:tests/green]))
    (is (reg/validate :hive.workflow.facts/fact-set #{[:tests/green]}))
    (is (reg/validate :hive.workflow.facts/ground-literal :kw))
    (is (contains? (reg/registered) :hive.workflow.facts/fact))
    (is (contains? (reg/registered) :hive.workflow.facts/fact-set))))

;; ---------------------------------------------------------------------------
;; Generation + EDN round-trip
;; ---------------------------------------------------------------------------

(deftest generation-yields-canonical-vector-facts
  (testing "generated facts are valid vectors"
    (let [samples (mg/sample facts/Fact {:size 20})]
      (is (every? vector? samples))
      (is (every? facts/fact? samples)))))

(defspec fact-edn-round-trip-identity 100
  (prop/for-all [f (mg/generator facts/Fact)]
    (and (= f (facts/edn->fact (facts/fact->edn f)))
         (= f (edn/read-string (pr-str f))))))

(defspec fact-set-edn-round-trip-identity 60
  (prop/for-all [fs (mg/generator facts/FactSet)]
    (and (= fs (facts/edn->fact-set (facts/fact-set->edn fs)))
         (= fs (edn/read-string (pr-str fs))))))

(deftest edn->fact-canonicalises-sequential
  (testing "a seq (list) coerces to the canonical vector form"
    (is (= [:tests/green] (facts/edn->fact (list :tests/green))))
    (is (vector? (facts/edn->fact (list :carto/scanned "s"))))))

(deftest round-trip-fails-loud-on-non-facts
  (testing "edn->fact throws a tagged error on a non-fact"
    (is (thrown? clojure.lang.ExceptionInfo (facts/edn->fact [:foo])))
    (is (thrown? clojure.lang.ExceptionInfo (facts/edn->fact :not-seq))))
  (testing "edn->fact-set throws a tagged error on a non-fact-set"
    (is (thrown? clojure.lang.ExceptionInfo (facts/edn->fact-set [[:foo]])))))

;; ---------------------------------------------------------------------------
;; Closed fact vocabulary — safety rule + introspection
;; ---------------------------------------------------------------------------

(deftest register-fact-refuses-unnamespaced-ids
  (testing "a namespaced id registers (ok)"
    (let [res (facts/register-fact! {:id :test.facts/alpha :doc "alpha fact"})]
      (is (r/ok? res))
      (is (= :test.facts/alpha (:ok res)))))
  (testing "an un-namespaced keyword id is REFUSED"
    (let [res (facts/register-fact! {:id :bareword :doc "nope"})]
      (is (r/err? res))
      (is (= :facts/unnamespaced-fact (:error res)))
      (is (= :bareword (:id res)))
      (is (not (facts/known-fact? :bareword)))))
  (testing "a non-keyword id is REFUSED"
    (is (r/err? (facts/register-fact! {:id "carto/scanned" :doc "string id"})))
    (is (r/err? (facts/register-fact! {:id 42})))
    (is (r/err? (facts/register-fact! {:doc "missing id"})))))

(deftest known-fact-true-and-false-paths
  (testing "known-fact? is false before registration, true after"
    (is (not (facts/known-fact? :test.facts/beta)))
    (is (r/ok? (facts/register-fact! {:id :test.facts/beta :doc "beta"})))
    (is (facts/known-fact? :test.facts/beta)))
  (testing "an id that was never registered stays unknown"
    (is (not (facts/known-fact? :test.facts/never-registered)))))

(deftest vocab-introspection
  (facts/register-fact! {:id :test.facts/gamma :doc "gamma doc"})
  (testing "fact-doc returns the registered doc, nil for unknown"
    (is (= "gamma doc" (facts/fact-doc :test.facts/gamma)))
    (is (nil? (facts/fact-doc :test.facts/never-registered))))
  (testing "list-facts returns sorted specs including the registered id"
    (let [ids (map :id (facts/list-facts))]
      (is (some #{:test.facts/gamma} ids))
      (is (= (sort ids) ids))
      (is (every? (fn [{:keys [id doc]}] (and (qualified-keyword? id) (string? doc)))
                  (facts/list-facts))))))

(deftest register-fact-is-idempotent-per-id
  (testing "re-registering an id replaces its spec without duplication"
    (facts/register-fact! {:id :test.facts/delta :doc "v1"})
    (facts/register-fact! {:id :test.facts/delta :doc "v2"})
    (is (= "v2" (facts/fact-doc :test.facts/delta)))
    (is (= 1 (count (filter #{:test.facts/delta} (map :id (facts/list-facts))))))))
