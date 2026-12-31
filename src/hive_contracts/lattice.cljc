;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-contracts.lattice
  "Order contracts: a join-semilattice, its dual, and the laws either must
   satisfy.

   Nothing here knows what a value is. An adapter supplies the operation, so
   the same laws check a lattice over schemas, over trust tiers, or over
   certificate tiers without this namespace naming any of them.

   TWO PROTOCOLS, ONE LAW ENGINE. `ILattice` is a JOIN (least upper bound):
   `bottom` is the identity, `top` absorbs. `IMeetLattice` is the dual, a MEET
   (greatest lower bound): `meet-top` is the identity, `meet-bottom` absorbs.
   `dual` presents a meet as a join on the reversed order, so `law-violations`
   checks both and there is no second copy of the laws to drift.

   `law-violations` is the conformance check a consumer's test makes once: it
   decides substitutability rather than documenting it, and returns the
   counterexample as a VALUE."
  (:require [malli.core :as m]))

(defprotocol ILattice
  "A join-semilattice: least upper bound over some value domain."
  (top [this] "The absorbing element — joining anything with it yields it.")
  (bottom [this] "The identity of `join`; denotes no evidence.")
  (join [this a b] "Least upper bound of `a` and `b`."))

(defprotocol IMeetLattice
  "A meet-semilattice: greatest lower bound. The dual of `ILattice`."
  (meet-top [this] "The identity of `meet` — meeting with it yields the other.")
  (meet-bottom [this] "The absorbing element.")
  (meet [this a b] "Greatest lower bound of `a` and `b`."))

(defn dual
  "`meet-lattice` viewed as a join-semilattice on the REVERSED order.

   Identity and absorption swap: a meet's identity is its top, which is a
   join's bottom. Every law below therefore applies unchanged, which is the
   point — a meet is not a second algebra needing its own checker."
  [meet-lattice]
  (reify ILattice
    (top [_] (meet-bottom meet-lattice))
    (bottom [_] (meet-top meet-lattice))
    (join [_ a b] (meet meet-lattice a b))))

(defn top?
  "True when `v` is this lattice's absorbing element."
  [lattice v]
  (= v (top lattice)))

(defn bottom?
  "True when `v` is this lattice's identity."
  [lattice v]
  (= v (bottom lattice)))

(defn join-all
  "Join of every value in `vs`. `bottom` when `vs` is empty."
  [lattice vs]
  (reduce #(join lattice %1 %2) (bottom lattice) vs))

(defn meet-all
  "Meet of every value in `vs`. `meet-top` when `vs` is empty."
  [lattice vs]
  (reduce #(meet lattice %1 %2) (meet-top lattice) vs))

(defn ->value
  "Render `v` for use, turning the identity into the absorbing element.

   For an evidence lattice that reads as: no evidence admits everything."
  [lattice v]
  (if (bottom? lattice v) (top lattice) v))

(defn admits-all?
  "True when `wide` is weaker-or-equal to `narrow`: joining them adds nothing."
  [lattice wide narrow]
  (= (join lattice wide narrow) wide))

(def laws
  "Law id -> the arity it is checked at. A conforming lattice violates none."
  {:commutative     2
   :associative     3
   :idempotent      1
   :upper-bound     2
   :top-absorbing   1
   :bottom-identity 1})

(defn- check
  "A failure record, or nil when the law held.

   `f` is a thunk so a throwing adapter is caught here and reported rather
   than aborting the sweep."
  [id args f]
  (try
    (when-not (f) {:law id :args (vec args)})
    (catch #?(:clj Throwable :cljs :default) t
      {:law id :args (vec args)
       :threw (or (ex-message t) (str t))})))

(defn law-violations
  "Every law `lattice` fails over the sample values `vs`.

   Checks each law at its own arity across the cartesian product of `vs`, so a
   counterexample names the law and the exact arguments that broke it. A law
   that THROWS is itself a violation, reported with `:threw` — an adapter must
   be total over its own domain, and a conformance check must return a verdict
   rather than a stack trace. An empty result is the substitutability verdict.

   Pass a meet through `dual` to check it with the same laws."
  [lattice vs]
  (let [vs (vec vs)]
    (into []
          (remove nil?)
          (concat
           (for [a vs]
             (check :idempotent [a] #(= (join lattice a a) a)))
           (for [a vs]
             (check :top-absorbing [a]
                    #(= (top lattice) (join lattice (top lattice) a))))
           (for [a vs]
             (check :bottom-identity [a]
                    #(= a (join lattice (bottom lattice) a))))
           (for [a vs b vs]
             (check :commutative [a b]
                    #(= (join lattice a b) (join lattice b a))))
           (for [a vs b vs]
             (check :upper-bound [a b]
                    #(let [j (join lattice a b)]
                       (and (admits-all? lattice j a)
                            (admits-all? lattice j b)))))
           (for [a vs b vs c vs]
             (check :associative [a b c]
                    #(= (join lattice (join lattice a b) c)
                        (join lattice a (join lattice b c)))))))))

(defn conforming?
  "True when `lattice` violates no law over `vs`."
  [lattice vs]
  (empty? (law-violations lattice vs)))

(defrecord RankedChain [ranks strongest absorbing]
  IMeetLattice
  (meet-top [_] strongest)
  (meet-bottom [_] absorbing)
  (meet [this a b]
    (cond
      (= (meet-bottom this) a) a
      (= (meet-bottom this) b) b
      (= (meet-top this) a)    b
      (= (meet-top this) b)    a
      :else (if (<= (long (get ranks a 0)) (long (get ranks b 0))) a b))))

(def no-absorbing
  "Stands for a chain with NO absorbing element.

   It cannot be nil: a chain may legitimately use nil as its IDENTITY (an
   absent signal that must not drag a known value down), and the two would
   collide."
  ::no-absorbing)

(defn ranked-chain
  "A meet-semilattice over a TOTALLY ORDERED keyword chain.

   `ranks` maps each element to an integer; `meet` keeps the lower-ranked —
   the weaker, the less trusted, the least discharged. `strongest` is the
   identity (it may be nil). `absorbing` dominates everything; omit it for a
   chain that has none.

   This is the shape every hand-rolled `min`-by-rank tier combiner in the
   fleet was: certificate tiers, composition tiers, edge trust tiers."
  ([ranks strongest] (ranked-chain ranks strongest no-absorbing))
  ([ranks strongest absorbing] (->RankedChain ranks strongest absorbing)))

;;; Function contracts. Lattice values are domain-opaque by design (the ns
;;; docstring: "nothing here knows what a value is"), so element slots are
;;; :any; the lattice itself is pinned to the protocol it must satisfy.

(def Lattice
  "A value satisfying ILattice (a join-semilattice, or a meet through `dual`)."
  [:fn {:error/message "does not satisfy ILattice"} #(satisfies? ILattice %)])

(def MeetLattice
  "A value satisfying IMeetLattice."
  [:fn {:error/message "does not satisfy IMeetLattice"} #(satisfies? IMeetLattice %)])

(def LawViolation
  "One failed law: its id, the arguments that broke it, and the adapter's
   exception message when the law threw instead of answering."
  [:map {:closed true}
   [:law (into [:enum] (sort (keys laws)))]
   [:args [:vector :any]]
   [:threw {:optional true} :string]])

(m/=> dual           [:=> [:cat MeetLattice] Lattice])
(m/=> top?           [:=> [:cat Lattice :any] :boolean])
(m/=> bottom?        [:=> [:cat Lattice :any] :boolean])
;; join-all/meet-all are `reduce`: any reducible (seq, set, vector) or nil is
;; a lawful input, and instrumentation must not refuse what reduce accepts.
(m/=> join-all       [:=> [:cat Lattice [:maybe [:or [:sequential :any] [:set :any]]]] :any])
(m/=> meet-all       [:=> [:cat MeetLattice [:maybe [:or [:sequential :any] [:set :any]]]] :any])
(m/=> ->value        [:=> [:cat Lattice :any] :any])
(m/=> admits-all?    [:=> [:cat Lattice :any :any] :boolean])
(m/=> conforming?    [:=> [:cat Lattice [:sequential :any]] :boolean])
(m/=> law-violations [:=> [:cat Lattice [:sequential :any]] [:vector LawViolation]])
(m/=> ranked-chain
  [:function
   [:=> [:cat [:map-of :any :int] :any] [:and MeetLattice [:fn #(instance? RankedChain %)]]]
   [:=> [:cat [:map-of :any :int] :any :any] [:and MeetLattice [:fn #(instance? RankedChain %)]]]])
