;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-contracts.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-contracts.store.conformance
  "The storage ports' contract as an executable suite.

   One set of cases, run against any provider of IDatalogStore +
   ITemporalStore + ISchemaMigrator: the in-memory stub in this library's
   tests, and every real provider (hive-datahike, ...) in ITS tests. A stub
   that passes is proven faithful to the same cases a real engine passes.

   `run` answers data, not clojure.test assertions, so a provider's own suite
   decides how to report. The suite touches only the store it is handed
   (`cfg`, which must name a store that does not exist yet) and deletes it at
   the end.

   The schema it installs and the queries it runs stay inside the Datalog
   subset every provider must answer: vector-form queries, data patterns,
   scalar :in bindings, relation :find, `[*]` pulls, lookup refs,
   :db.unique/identity upsert and :db.cardinality/one replacement."
  (:require [malli.core :as m]
            [hive-contracts.ports :as p]
            [hive-contracts.schema :as s]))

(def migrations
  "Two schema steps. Version 1 declares a person's name; version 2 adds age."
  [{:id :conformance/v1-name
    :tx-data [{:db/ident       :person/name
               :db/valueType   :db.type/string
               :db/cardinality :db.cardinality/one
               :db/unique      :db.unique/identity}]}
   {:id :conformance/v2-age
    :tx-data [{:db/ident       :person/age
               :db/valueType   :db.type/long
               :db/cardinality :db.cardinality/one}]}])

(def ^:private age-by-name
  '[:find ?age :in $ ?name :where [?e :person/name ?name] [?e :person/age ?age]])

(def ^:private age-by-eid
  '[:find ?age :in $ ?e :where [?e :person/age ?age]])

(def ^:private age-history
  '[:find ?age ?added :in $ ?e :where [?e :person/age ?age _ ?added]])

(defn- attempt [f]
  (try {:value (f)}
       (catch #?(:clj Throwable :cljs :default) e {:thrown e})))

(defn- check [results case-id expected actual]
  (conj results {:case case-id :pass? (= expected actual)
                 :expected expected :actual actual}))

(defn- cases
  [{:keys [store temporal migrator cfg]}]
  (let [r     (check [] :lifecycle/absent-before-create false
                     (boolean (p/store-exists? store cfg)))
        _     (p/create-store! store cfg)
        r     (check r :lifecycle/exists-after-create true
                     (boolean (p/store-exists? store cfg)))
        conn  (p/connect store cfg)
        r     (check r :lifecycle/connect-answers-a-conn true (some? conn))
        [m1 m2] migrations
        v1    (p/migrate! migrator conn [m1])
        r     (check r :migrate/first-run-applies {:applied [(:id m1)] :skipped []} v1)
        v2    (p/migrate! migrator conn [m1 m2])
        r     (check r :migrate/to-version-n-applies-only-the-new
                     {:applied [(:id m2)] :skipped [(:id m1)]} v2)
        r     (check r :migrate/result-shape true
                     (and (m/validate s/MigrateResult v1) (m/validate s/MigrateResult v2)))
        v3    (p/migrate! migrator conn migrations)
        r     (check r :migrate/idempotent {:applied [] :skipped (mapv :id migrations)} v3)
        r     (check r :migrate/applied-migrations (set (map :id migrations))
                     (set (p/applied-migrations migrator conn)))
        rep   (p/transact! store conn [{:person/name "ada" :person/age 37}])
        r     (check r :transact/report-shape true (m/validate s/TxReport rep))
        then  (p/db store conn)
        t1    (p/basis temporal then)
        eid   (:db/id (p/pull store then '[:db/id] [:person/name "ada"]))
        r     (check r :pull/lookup-ref-resolves true (some? eid))
        r     (check r :q/relation-with-input #{[37]}
                     (set (p/q store age-by-name then ["ada"])))
        _     (p/transact! store conn [{:person/name "ada" :person/age 38}])
        now   (p/db store conn)
        r     (check r :transact/identity-upsert-replaces-cardinality-one #{[38]}
                     (set (p/q store age-by-name now ["ada"])))
        r     (check r :pull/star 38 (:person/age (p/pull store now '[*] eid)))
        r     (check r :db/values-are-immutable #{[37]}
                     (set (p/q store age-by-name then ["ada"])))
        r     (check r :temporal/basis-advances true (not= t1 (p/basis temporal now)))
        r     (check r :temporal/as-of-sees-the-past #{[37]}
                     (set (p/q store age-by-eid (p/as-of temporal now t1) [eid])))
        r     (check r :temporal/since-sees-only-later #{[38]}
                     (set (p/q store age-by-eid (p/since temporal now t1) [eid])))
        r     (check r :temporal/history-carries-retractions
                     #{[37 true] [37 false] [38 true]}
                     (set (p/q store age-history (p/history temporal now) [eid])))
        _     (p/transact! store conn [[:db/retract eid :person/age 38]])
        r     (check r :transact/retract #{}
                     (set (p/q store age-by-eid (p/db store conn) [eid])))
        r     (check r :lifecycle/release-answers-nil nil (p/release! store conn))
        _     (p/delete-store! store cfg)]
    (check r :lifecycle/absent-after-delete false (boolean (p/store-exists? store cfg)))))

(defn run
  "Run every case against `store` (IDatalogStore), `temporal`
   (ITemporalStore) and `migrator` (ISchemaMigrator) on the fresh store `cfg`.
   Returns a vector of {:case kw :pass? bool :expected any :actual any}. A
   call that throws ends the run with one failing :run/threw case, since
   later cases depend on earlier state."
  [providers]
  (let [res (attempt #(cases providers))]
    (or (:value res)
        [{:case :run/threw :pass? false :expected :no-throw :actual (:thrown res)}])))

(defn failures
  "The failing cases of a `run` result."
  [results]
  (filterv (complement :pass?) results))

;;; Function contracts.

(def CaseResult
  "One conformance case outcome. `:actual` is whatever the provider answered
   (or the Throwable that ended the run), so it stays :any."
  [:map
   [:case :keyword]
   [:pass? :boolean]
   [:expected :any]
   [:actual :any]])

(def Providers
  "The provider bundle `run` exercises, plus the fresh store descriptor."
  [:map
   [:store [:fn {:error/message "not an IDatalogStore"} #(satisfies? p/IDatalogStore %)]]
   [:temporal [:fn {:error/message "not an ITemporalStore"} #(satisfies? p/ITemporalStore %)]]
   [:migrator [:fn {:error/message "not an ISchemaMigrator"} #(satisfies? p/ISchemaMigrator %)]]
   [:cfg :some]])

(m/=> run      [:=> [:cat Providers] [:vector CaseResult]])
(m/=> failures [:=> [:cat [:sequential CaseResult]] [:vector CaseResult]])
