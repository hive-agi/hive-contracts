;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-contracts.store-port-test
  "The storage ports — IDatalogStore, ITemporalStore, ISchemaMigrator.

   Pins: an absent READER degrades to empty, an absent WRITER refuses loudly,
   the registry swaps engines and rejects non-satisfying impls, and the
   in-memory stub is held to the conformance suite. The suite in turn is shown
   to catch drift: each mutant decorator below breaks one contract clause and
   must fail exactly the cases that pin it."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [malli.core :as m]
            [hive-contracts.schema :as s]
            [hive-contracts.ports :as p]
            [hive-contracts.registry :as r]
            [hive-contracts.store.conformance :as conf]
            [hive-contracts.store.memory-stub :as mem]))

(use-fixtures :each (fn [t] (r/reset-providers!) (t) (r/reset-providers!)))

(def ^:private storage-ports [:IDatalogStore :ITemporalStore :ISchemaMigrator])

;; =============================================================================
;; Absence: readers degrade, writers refuse
;; =============================================================================

(defn- refusal [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest absent-readers-answer-empty
  (is (false? (r/store-exists? {:store :x})))
  (is (nil? (r/db :conn)))
  (is (= [] (r/q '[:find ?e :where [?e :a _]] nil)))
  (is (= [] (r/q '[:find ?e :in $ ?x :where [?e :a ?x]] nil 1)))
  (is (nil? (r/pull nil '[*] 1)))
  (is (nil? (r/release! :conn)))
  (is (nil? (r/basis nil)))
  (is (nil? (r/history nil)))
  (is (nil? (r/as-of nil 1)) "no temporal view, never a silently current one")
  (is (nil? (r/since nil 1)))
  (is (= #{} (r/applied-migrations :conn))))

(deftest absent-writers-refuse-loudly
  (doseq [[op port f] [[:create-store! :IDatalogStore   #(r/create-store! {})]
                       [:delete-store! :IDatalogStore   #(r/delete-store! {})]
                       [:connect       :IDatalogStore   #(r/connect {})]
                       [:transact!     :IDatalogStore   #(r/transact! :conn [{:a 1}])]
                       [:migrate!      :ISchemaMigrator #(r/migrate! :conn conf/migrations)]]]
    (let [data (refusal f)]
      (is (some? data) (str op " must throw ex-info when unprovided"))
      (is (m/validate s/Unavailable (dissoc data :op)) (str op " carries the Unavailable envelope"))
      (is (= port (:port data)))
      (is (= op (:op data))))))

;; =============================================================================
;; Registry wiring
;; =============================================================================

(deftest storage-ports-are-in-both-tables
  (doseq [port storage-ports]
    (is (contains? p/port->protocol port))
    (is (satisfies? (p/port->protocol port) (p/noops port)))
    (is (p/noop? (p/noops port)))))

(deftest register-rejects-a-non-satisfying-impl
  (doseq [port storage-ports]
    (is (thrown? clojure.lang.ExceptionInfo
                 (r/register! port (reify p/ICompressor (aggressive-filter [_ c _] c))))
        (str port " must refuse an impl that does not satisfy it"))))

(deftest ports-register-independently
  (let [store (mem/memory-store)]
    (r/register! :IDatalogStore store)
    (is (r/registered? :IDatalogStore))
    (is (not (r/registered? :ITemporalStore)))
    (r/create-store! {:id :a})
    (let [conn (r/connect {:id :a})]
      (is (some? (:db-after (r/transact! conn [{:x/y 1}]))))
      (is (nil? (r/as-of (r/db conn) 0)) "temporal stays degraded until registered")
      (is (some? (refusal #(r/migrate! conn conf/migrations)))
          "migrator stays a refusing writer until registered"))
    (r/unregister! :IDatalogStore)
    (is (some? (refusal #(r/connect {:id :a}))) "refuses again after unregister")))

(deftest q-forwards-inputs-in-order
  (let [store (mem/memory-store)]
    (doseq [port storage-ports] (r/register! port store))
    (r/create-store! {:id :q})
    (let [conn (r/connect {:id :q})]
      (r/migrate! conn conf/migrations)
      (r/transact! conn [{:person/name "ada" :person/age 37}
                         {:person/name "bob" :person/age 37}])
      (is (= #{["ada"]}
             (set (r/q '[:find ?n :in $ ?n ?a :where [?e :person/name ?n] [?e :person/age ?a]]
                       (r/db conn) "ada" 37)))))))

;; =============================================================================
;; Conformance: the stub is faithful...
;; =============================================================================

(defn- run-suite [impl]
  (conf/run {:store impl :temporal impl :migrator impl :cfg {:id (gensym "conf")}}))

(deftest memory-stub-passes-the-conformance-suite
  (let [results (run-suite (mem/memory-store))]
    (is (< 15 (count results)) "the suite actually ran its cases")
    (is (= [] (conf/failures results)))))

(deftest conformance-through-the-registry
  (testing "the facade forwards every surface without reshaping"
    (let [store (mem/memory-store)]
      (doseq [port storage-ports] (r/register! port store))
      (is (= [] (conf/failures
                 (conf/run {:store    (r/provider :IDatalogStore)
                            :temporal (r/provider :ITemporalStore)
                            :migrator (r/provider :ISchemaMigrator)
                            :cfg      {:id :via-registry}})))))))

;; =============================================================================
;; ...and the suite would notice if it were not
;; =============================================================================

(defrecord Mutant [inner overrides]
  p/IDatalogStore
  (store-exists? [_ cfg] (p/store-exists? inner cfg))
  (create-store! [_ cfg] (p/create-store! inner cfg))
  (delete-store! [_ cfg] (p/delete-store! inner cfg))
  (connect [_ cfg] (p/connect inner cfg))
  (release! [_ conn] (p/release! inner conn))
  (transact! [_ conn tx] ((get overrides :transact! #(p/transact! inner %1 %2)) conn tx))
  (db [_ conn] (p/db inner conn))
  (q [_ query dbv inputs] (p/q inner query dbv inputs))
  (pull [_ dbv pattern eid] (p/pull inner dbv pattern eid))
  p/ITemporalStore
  (basis [_ dbv] (p/basis inner dbv))
  (history [_ dbv] ((get overrides :history #(p/history inner %)) dbv))
  (as-of [_ dbv t] ((get overrides :as-of #(p/as-of inner %1 %2)) dbv t))
  (since [_ dbv t] (p/since inner dbv t))
  p/ISchemaMigrator
  (migrate! [_ conn ms] ((get overrides :migrate! #(p/migrate! inner %1 %2)) conn ms))
  (applied-migrations [_ conn] (p/applied-migrations inner conn)))

(defn- failing-cases [overrides-fn]
  (let [inner (mem/memory-store)]
    (set (map :case (conf/failures (run-suite (->Mutant inner (overrides-fn inner))))))))

(deftest suite-catches-a-silently-dropped-write
  (testing "the inherited design: a writer that answers a value instead of storing"
    (let [failed (failing-cases (fn [_] {:transact! (fn [_ _] (p/unavailable :IDatalogStore))}))]
      (is (contains? failed :transact/report-shape))
      (is (seq (disj failed :transact/report-shape))))))

(deftest suite-catches-as-of-answering-the-present
  (is (contains? (failing-cases (fn [_] {:as-of (fn [dbv _] dbv)}))
                 :temporal/as-of-sees-the-past)))

(deftest suite-catches-history-without-retractions
  (is (contains? (failing-cases (fn [inner] {:history (fn [dbv] dbv)}))
                 :temporal/history-carries-retractions)))

(deftest suite-catches-a-non-idempotent-migrator
  (let [failed (failing-cases
                (fn [inner]
                  {:migrate! (fn [conn ms]
                               (doseq [mi ms] (p/transact! inner conn (:tx-data mi)))
                               {:applied (mapv :id ms) :skipped []})}))]
    (is (contains? failed :migrate/to-version-n-applies-only-the-new))
    (is (contains? failed :migrate/idempotent))))
