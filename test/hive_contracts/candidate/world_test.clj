;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-contracts.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-contracts.candidate.world-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [hive-schemas.test :as hst]
            [malli.core :as m]))

(defn- snapshot-ref
  ([system ch]
   (snapshot-ref system ch "candidate-42"))
  ([system ch lineage]
   {:snapshot/system system
    :snapshot/id (str (name system) "-snapshot")
    :snapshot/hash (apply str (repeat 64 ch))
    :snapshot/lineage lineage
    :snapshot/as-of (str (name system) "-as-of")}))

(defn- unsealed
  ([]
   {:world/version 1
    :world/source (snapshot-ref :git "a")
    :world/carto (snapshot-ref :carto "b")
    :world/action-algebra (snapshot-ref :action-algebra "c")})
  ([projections]
   (assoc (unsealed) :world/projections projections)))

(defn- ok!
  [result]
  (is (r/ok? result) (pr-str result))
  (:ok result))

(hst/deftrifecta-from-schema snapshot-ref-value
  clojure.core/identity
  {:in world/SnapshotRef
   :out world/SnapshotRef
   :rel =
   :mutation true})

(hst/deftrifecta-from-schema assurance-value
  clojure.core/identity
  {:in world/Assurance
   :out world/Assurance
   :rel =
   :mutation true})

(deftest seals-are-canonical-and-tamper-evident
  (let [basis       (world/sha256 (unsealed))
        semantic    {:projection/basis-hash basis
                     :projection/snapshot (snapshot-ref :semantic "d")}
        analytic    {:projection/basis-hash basis
                     :projection/snapshot (snapshot-ref :analytic "e")}
        left-first  (array-map :semantic semantic :analytic analytic)
        right-first (array-map :analytic analytic :semantic semantic)
        a            (ok! (world/seal-world (unsealed left-first)))
        b            (ok! (world/seal-world (unsealed right-first)))]
    (testing "map insertion order cannot alter either seal"
      (is (= (:world/basis-hash a) (:world/basis-hash b)))
      (is (= (:world/hash a) (:world/hash b)))
      (is (= 64 (count (:world/hash a)))))
    (testing "a sealed world verifies and a mutated authority does not"
      (is (= {:ok a} (world/verify-world a)))
      (is (= :world/basis-seal-mismatch
             (:error (world/verify-world
                      (assoc-in a [:world/source :snapshot/id] "tampered"))))))))

(deftest malformed-mixed-and-stale-worlds-are-refused
  (testing "all three authorities are mandatory"
    (is (= :world/invalid
           (:error (world/seal-world (dissoc (unsealed) :world/carto))))))
  (testing "subsystems from different candidate lineages cannot be spliced"
    (is (= :world/mixed-lineage
           (:error
            (world/seal-world
             (assoc (unsealed)
                    :world/carto (snapshot-ref :carto "b" "other-candidate")))))))
  (testing "authority roles cannot be replaced by structurally valid refs"
    (doseq [[role wrong-system]
            [[:world/source :filesystem-cache]
             [:world/carto :semantic]
             [:world/action-algebra :git]]]
      (let [result
            (world/seal-world
             (assoc-in (unsealed)
                       [role :snapshot/system]
                       wrong-system))]
        (is (= :world/role-mismatch (:error result)))
        (is (= role
               (-> result :mismatches first :role))))))
  (testing "a projection key must name its snapshot system"
    (let [basis (world/sha256 (unsealed))
          result
          (world/seal-world
           (unsealed
            {:semantic
             {:projection/basis-hash basis
              :projection/snapshot (snapshot-ref :proximum "d")}}))]
      (is (= :world/role-mismatch (:error result)))
      (is (= [:world/projections :semantic]
             (-> result :mismatches first :role)))))
  (testing "a projection must name the exact authoritative basis"
    (is (= :world/stale-projection
           (:error
            (world/seal-world
             (unsealed
              {:semantic
               {:projection/basis-hash (apply str (repeat 64 "f"))
                :projection/snapshot (snapshot-ref :semantic "d")}}))))))
  (testing "schemas are closed"
    (is (not (m/validate world/SnapshotRef
                         (assoc (snapshot-ref :git "a") :snapshot/typo true))))
    (is (not (m/validate world/Assurance
                         (assoc world/default-assurance :proof :imagined))))))

(defrecord InMemoryReader [snapshots]
  world/IWorldSnapshotReader
  (read-snapshot [_ snapshot-ref]
    (if-let [snapshot (get snapshots snapshot-ref)]
      (r/ok snapshot)
      (r/err :snapshot/not-found {:snapshot-ref snapshot-ref}))))

(deftest verified-worlds-reconstruct-through-the-port
  (let [sealed (ok! (world/seal-world (unsealed)))
        refs   [(:world/source sealed)
                (:world/carto sealed)
                (:world/action-algebra sealed)]
        reader (->InMemoryReader
                (into {} (map (fn [snapshot-ref]
                                [snapshot-ref {:loaded (:snapshot/id snapshot-ref)}]))
                      refs))
        rebuilt (ok! (world/reconstruct-world reader sealed))]
    (is (= sealed (:world/ref rebuilt)))
    (is (= #{:source :carto :action-algebra}
           (set (keys (:world/snapshots rebuilt)))))
    (is (= (set (map :snapshot/id refs))
           (set (map :loaded (vals (:world/snapshots rebuilt)))))))
  (testing "missing historical state remains an explicit railway error"
    (let [sealed (ok! (world/seal-world (unsealed)))
          result (world/reconstruct-world (->InMemoryReader {}) sealed)]
      (is (= :snapshot/not-found (:error result)))
      (is (= :source (:world/component result))))))

(deftest candidates-start-with-independent-unknown-assurance
  (let [sealed (ok! (world/seal-world (unsealed)))
        candidate
        (ok! (world/make-candidate
              {:candidate/id "baseline"
               :candidate/world sealed
               :candidate/path []
               :candidate/objectives {}
               :candidate/migration-cost 0}))]
    (is (= world/default-assurance (:candidate/assurance candidate)))
    (is (= :unknown (get-in candidate [:candidate/assurance :optimality]))))
  (testing "whitespace-only candidate identity is not an identity"
    (let [sealed (ok! (world/seal-world (unsealed)))]
      (is (= :candidate/invalid
             (:error
              (world/make-candidate
               {:candidate/id " \t"
                :candidate/world sealed
                :candidate/path []
                :candidate/objectives {}
                :candidate/migration-cost 0})))))))
