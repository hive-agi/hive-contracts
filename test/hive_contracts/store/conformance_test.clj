(ns hive-contracts.store.conformance-test
  "The conformance suite's verdict over the in-memory stub, pinned as a golden
   (case id -> pass?), plus `failures` as a property over its contract."
  (:require [clojure.test :refer [deftest is]]
            [hive-contracts.ports]
            [hive-contracts.store.conformance :as conf]
            [hive-contracts.store.memory-stub :as mem]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(hst/deftrifecta-from-schema failures-keeps-only-the-failing-cases
  conf/failures
  {:in  [:vector conf/CaseResult]
   :out [:vector conf/CaseResult]
   :rel (fn [in out] (= out (filterv (complement :pass?) in)))
   :mutation true})

(defn- run-on-stub []
  (let [store (mem/memory-store)]
    (conf/run {:store store :temporal store :migrator store :cfg {:id (gensym "golden")}})))

(defrecord AsOfAnswersThePresent [inner]
  hive-contracts.ports/ITemporalStore
  (basis [_ dbv] (hive-contracts.ports/basis inner dbv))
  (history [_ dbv] (hive-contracts.ports/history inner dbv))
  (as-of [_ dbv _] dbv)
  (since [_ dbv t] (hive-contracts.ports/since inner dbv t)))

(deftest-golden memory-stub-verdicts "test/golden/store/conformance-verdicts.edn"
  (let [store (mem/memory-store)]
    {:faithful (mapv (juxt :case :pass?) (run-on-stub))
     :as-of-lies (mapv :case (conf/failures
                              (conf/run {:store store :temporal (->AsOfAnswersThePresent store)
                                         :migrator store :cfg {:id (gensym "lie")}})))}))

(deftest a-throwing-provider-ends-the-run-with-one-case
  (let [store (mem/memory-store)
        results (conf/run {:store store :temporal store
                           :migrator (reify hive-contracts.ports/ISchemaMigrator
                                       (migrate! [_ _ _] (throw (ex-info "boom" {})))
                                       (applied-migrations [_ _] #{}))
                           :cfg {:id (gensym "throw")}})]
    (is (= [:run/threw] (mapv :case results)))
    (is (= results (conf/failures results)))))
