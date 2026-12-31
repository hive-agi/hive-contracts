(ns hive-contracts.lattice.ranked-chain-test
  "Properties over the lattice contracts with a ranked-chain adapter: the meet
   keeps the lower rank, `dual` turns it into a law-abiding join, and the law
   engine's verdict is a golden over a conforming and a broken adapter."
  (:require [clojure.test :refer [deftest is]]
            [hive-contracts.lattice :as lat]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private ranks {:none 0 :structural 1 :malli 2 :typed 3 :generative 4 :proof 5})
(def ^:private chain (lat/ranked-chain ranks :proof :unknown))
(def ^:private Tier (into [:enum] (concat (keys ranks) [:unknown])))

(defn- expected-meet [a b]
  (cond (some #{:unknown} [a b]) :unknown
        (<= (ranks a) (ranks b)) a
        :else b))

(defn- meet-all-on-chain [tiers] (lat/meet-all chain tiers))

(hst/deftrifecta-from-schema meet-all-keeps-the-weakest
  meet-all-on-chain
  {:in  [:vector Tier]
   :out Tier
   :rel (fn [tiers out] (= out (reduce expected-meet :proof tiers)))
   :mutation true})

(defn- join-all-on-dual [tiers] (lat/join-all (lat/dual chain) tiers))

(hst/deftrifecta-from-schema dual-join-all-equals-meet-all
  join-all-on-dual
  {:in  [:vector Tier]
   :out Tier
   :rel (fn [tiers out] (= out (meet-all-on-chain tiers)))
   :mutation true})

(defn- value-on-dual [tier] (lat/->value (lat/dual chain) tier))

(hst/deftrifecta-from-schema value-renders-identity-as-top
  value-on-dual
  {:in  Tier
   :out Tier
   :rel (fn [tier out] (= out (if (= :proof tier) :unknown tier)))
   :mutation true})

(defrecord MaxWinsMeet []
  lat/IMeetLattice
  (meet-top [_] :none)
  (meet-bottom [_] :unknown)
  (meet [_ a b] (if (>= (get ranks a 0) (get ranks b 0)) a b)))

(deftest the-dual-of-a-ranked-chain-conforms
  (is (lat/conforming? (lat/dual chain) (keys ranks))))

(deftest-golden law-verdicts "test/golden/lattice/law-verdicts.edn"
  {:ranked-chain (lat/law-violations (lat/dual chain) [:none :malli :proof :unknown])
   :max-wins     (->> (lat/law-violations (lat/dual (->MaxWinsMeet)) [:none :malli :proof])
                      (map :law)
                      frequencies
                      (into (sorted-map)))})
