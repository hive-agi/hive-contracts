;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-contracts.lattice-test
  "The order contracts and their conformance check.

   The lattices here are toys defined in the test: the point is that the laws
   are checkable without this namespace knowing what any real adapter's values
   are. A conformance check that cannot FAIL is worthless, so the broken
   lattices are as load-bearing as the good one."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-contracts.lattice :as lat]))

(defrecord UnionLattice []
  lat/ILattice
  (top [_] ::all)
  (bottom [_] #{})
  (join [this a b]
    (cond
      (= (lat/top this) a) (lat/top this)
      (= (lat/top this) b) (lat/top this)
      :else                (into a b))))

(defrecord FirstWinsLattice []
  lat/ILattice
  (top [_] ::all)
  (bottom [_] #{})
  (join [this a b] (if (= (lat/bottom this) a) b a)))

(defrecord LastWinsLattice []
  lat/ILattice
  (top [_] ::all)
  (bottom [_] #{})
  (join [this a b] (if (= (lat/bottom this) b) a b)))

(defrecord ThrowingLattice []
  lat/ILattice
  (top [_] ::all)
  (bottom [_] #{})
  (join [_ _ _] (throw (ex-info "adapter is partial" {}))))

(def ^:private samples [#{} #{:a} #{:b} #{:a :b} #{:c} ::all])

(deftest a-union-lattice-conforms
  (is (= [] (lat/law-violations (->UnionLattice) samples)))
  (is (lat/conforming? (->UnionLattice) samples)))

(deftest a-broken-lattice-is-caught-and-named
  (testing "first-wins is not commutative"
    (let [ls (set (map :law (lat/law-violations (->FirstWinsLattice) samples)))]
      (is (contains? ls :commutative))
      (is (false? (lat/conforming? (->FirstWinsLattice) samples)))))
  (testing "last-wins breaks absorption, which is what :upper-bound checks"
    (is (contains? (set (map :law (lat/law-violations (->LastWinsLattice) samples)))
                   :upper-bound)))
  (testing "an adapter that throws is reported, not propagated"
    (is (some? (:threw (first (lat/law-violations (->ThrowingLattice) samples)))))))

(deftest no-evidence-renders-as-top
  (let [l (->UnionLattice)]
    (is (lat/bottom? l (lat/join-all l [])))
    (is (= (lat/top l) (lat/->value l (lat/join-all l []))))))

;; --- the dual: a meet checked by the same laws ---------------------------

(def ^:private tier-ranks
  {:none 0 :structural 1 :malli 2 :typed 3 :generative 4 :proof 5})

(def ^:private tiers (vec (cons nil (keys tier-ranks))))

(deftest a-ranked-chain-is-a-meet-semilattice
  (let [chain (lat/ranked-chain tier-ranks :proof nil)]
    (testing "meet keeps the weaker tier"
      (is (= :malli (lat/meet chain :malli :proof)))
      (is (= :malli (lat/meet chain :proof :malli)))
      (is (= :none (lat/meet chain :none :generative))))
    (testing "the strongest tier is the identity"
      (is (= :structural (lat/meet chain :proof :structural)))
      (is (= :proof (lat/meet chain :proof :proof)))
      (is (= :typed (lat/meet-all chain [:proof :typed :generative]))))
    (testing "meet-all and join-all reduce any reducible: sets, value seqs, nil"
      (is (= :typed (lat/meet-all chain #{:proof :typed :generative})))
      (is (= :malli (lat/meet-all chain (vals {:a :proof :b :malli}))))
      (is (= :proof (lat/meet-all chain nil)))
      (is (= :malli (lat/join-all (lat/dual chain) #{:proof :malli}))))
    (testing "the laws hold through `dual`, unchanged"
      (is (= [] (lat/law-violations (lat/dual chain) (remove nil? tiers))))
      (is (lat/conforming? (lat/dual chain) (remove nil? tiers))))))

(deftest an-absorbing-element-dominates
  (let [chain (lat/ranked-chain tier-ranks :proof :unknown)]
    (testing "absorbing beats every tier, in both argument orders"
      (is (= :unknown (lat/meet chain :unknown :proof)))
      (is (= :unknown (lat/meet chain :proof :unknown))))
    (testing "and the laws still hold with it in the sample set"
      (is (= [] (lat/law-violations (lat/dual chain)
                                    (conj (vec (keys tier-ranks)) :unknown)))))))

(deftest nil-is-an-identity-when-the-chain-declares-it-so
  (testing "an absent signal must not drag a known tier down"
    (let [chain (lat/ranked-chain {:statistical 0 :derived 1 :curated 2} nil)]
      (is (= :curated (lat/meet chain nil :curated)))
      (is (= :curated (lat/meet chain :curated nil)))
      (is (= :statistical (lat/meet chain :statistical :curated))))))
