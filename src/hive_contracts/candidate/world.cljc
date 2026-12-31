;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-contracts.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-contracts.candidate.world
  "Shared value language for proof-carrying candidate worlds.

   A WorldRef names one reconstructable, immutable observation across the
   source tree, Carto projection, and Action Algebra head. Optional projections
   (semantic/vector or analytic) are proposals derived from that basis; they
   never become authority merely by being present.

   The value objects remain plain, closed maps so they round-trip through EDN
   and Datahike without record tags. Effects are dependency-inverted through
   `IWorldSnapshotReader`; `reconstruct-world` is the railway boundary."
  (:require [hive-dsl.result :as r]
            [hive-spi.crypto.hash :as hash]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;;; ---------------------------------------------------------------------------
;;; Schemas
;;; ---------------------------------------------------------------------------

(def NonBlankString
  "A serializable identity component containing at least one non-whitespace
   character."
  [:re #".*\S.*"])

(def Sha256
  "Lower-case SHA-256 rendered as 64 hexadecimal characters."
  [:re #"^[0-9a-f]{64}$"])

(def SnapshotRef
  "A reconstructable reference into one versioned subsystem.

   `:snapshot/lineage` is the coordination lineage shared by every component of
   a WorldRef. `:snapshot/as-of` is the subsystem's own historical coordinate
   (commit, transaction point, branch+offset, and so on)."
  [:map {:closed true}
   [:snapshot/system :keyword]
   [:snapshot/id NonBlankString]
   [:snapshot/hash Sha256]
   [:snapshot/lineage NonBlankString]
   [:snapshot/as-of NonBlankString]])

(def ProjectionRef
  "An optional derived projection bound to the authoritative basis hash."
  [:map {:closed true}
   [:projection/basis-hash Sha256]
   [:projection/snapshot SnapshotRef]])

(def UnsealedWorldRef
  "Input to `seal-world`. The three authoritative refs are mandatory."
  [:map {:closed true}
   [:world/version [:= 1]]
   [:world/source SnapshotRef]
   [:world/carto SnapshotRef]
   [:world/action-algebra SnapshotRef]
   [:world/projections {:optional true} [:map-of :keyword ProjectionRef]]])

(def WorldRef
  "A sealed world. `:world/basis-hash` seals the three authorities;
   `:world/hash` additionally seals every optional derived projection."
  [:map {:closed true}
   [:world/version [:= 1]]
   [:world/source SnapshotRef]
   [:world/carto SnapshotRef]
   [:world/action-algebra SnapshotRef]
   [:world/projections {:optional true} [:map-of :keyword ProjectionRef]]
   [:world/basis-hash Sha256]
   [:world/hash Sha256]])

(def Assurance
  "Four independent claims. A transition certificate never silently upgrades
   path, goal, or optimality assurance."
  [:map {:closed true}
   [:transition [:enum :unknown :verified :refuted]]
   [:path [:enum :unknown :verified :refuted]]
   [:goal [:enum :unknown :verified :refuted]]
   [:optimality [:enum :unknown :bounded :global]]])

(def ObjectiveVector
  "Named minimization objectives. Metric envelopes carry their own evidence."
  [:map-of :keyword
   [:map {:closed true}
    [:metric/value {:optional true} number?]
    [:metric/source SnapshotRef]
    [:metric/status [:enum :measured :abstain]]
    [:metric/reason {:optional true} :keyword]]])

(def Candidate
  "Serializable candidate descriptor shared by search, lifecycle and preview."
  [:map {:closed true}
   [:candidate/id NonBlankString]
   [:candidate/world WorldRef]
   [:candidate/path [:vector :any]]
   [:candidate/objectives ObjectiveVector]
   [:candidate/assurance Assurance]
   [:candidate/migration-cost number?]])

(doseq [[schema-key schema]
        [[:hive.candidate/non-blank-string NonBlankString]
         [:hive.candidate/sha-256 Sha256]
         [:hive.candidate/snapshot-ref SnapshotRef]
         [:hive.candidate/projection-ref ProjectionRef]
         [:hive.candidate/unsealed-world-ref UnsealedWorldRef]
         [:hive.candidate/world-ref WorldRef]
         [:hive.candidate/assurance Assurance]
         [:hive.candidate/objective-vector ObjectiveVector]
         [:hive.candidate/candidate Candidate]]]
  (reg/register! schema-key schema))

(def default-assurance
  "Honest starting point for a candidate. In particular, heuristic search does
   not imply even bounded optimality."
  {:transition :unknown
   :path :unknown
   :goal :unknown
   :optimality :unknown})

(def ^:private snapshot-ref-valid? (m/validator SnapshotRef))
(def ^:private unsealed-world-valid? (m/validator UnsealedWorldRef))
(def ^:private world-ref-valid? (m/validator WorldRef))
(def ^:private assurance-valid? (m/validator Assurance))
(def ^:private candidate-valid? (m/validator Candidate))

;;; ---------------------------------------------------------------------------
;;; Canonical sealing
;;; ---------------------------------------------------------------------------

(defn canonical-data
  "Recursively normalize unordered Clojure values for deterministic hashing.

   Sets are tagged and sorted so they cannot collide with vectors. Map keys are
   ordered by their printed representation, which is stable for the scalar EDN
   keys admitted by these contracts."
  [x]
  (cond
    (map? x)
    (into (sorted-map-by #(compare (pr-str %1) (pr-str %2)))
          (map (fn [[k v]] [k (canonical-data v)]))
          x)

    (set? x)
    [:hive.candidate/set
     (->> x (map canonical-data) (sort-by pr-str) vec)]

    (vector? x)
    (mapv canonical-data x)

    (sequential? x)
    [:hive.candidate/seq (mapv canonical-data x)]

    :else x))

(defn sha256
  "Content hash any EDN value after `canonical-data` normalization.

   The digest comes from the active `hive-spi.crypto.hash` IHasher."
  [x]
  (hash/sha256 (pr-str (canonical-data x))))

(defn- basis-data
  [world]
  (select-keys world [:world/version
                      :world/source
                      :world/carto
                      :world/action-algebra]))

(defn- snapshots
  [world]
  (into [(:world/source world)
         (:world/carto world)
         (:world/action-algebra world)]
        (map (comp :projection/snapshot val))
        (sort-by (comp pr-str key) (:world/projections world))))

(defn- mixed-lineage?
  [world]
  (< 1 (count (into #{} (keep :snapshot/lineage) (snapshots world)))))

(defn- stale-projections
  [world basis-hash]
  (->> (:world/projections world)
       (keep (fn [[projection-id projection]]
               (when (not= basis-hash (:projection/basis-hash projection))
                 projection-id)))
       (sort-by pr-str)
       vec))

(def ^:private authority-systems
  "Canonical role→system binding for authoritative WorldRef components.
   Optional projections remain extensible, but their map key must name their
   snapshot system so a cache cannot masquerade as another projection."
  {:world/source :git
   :world/carto :carto
   :world/action-algebra :action-algebra})

(defn- role-mismatches
  [world]
  (into []
        (concat
         (keep (fn [[role expected-system]]
                 (let [actual-system
                       (get-in world [role :snapshot/system])]
                   (when (not= expected-system actual-system)
                     {:role role
                      :expected-system expected-system
                      :actual-system actual-system})))
               authority-systems)
         (keep (fn [[projection-id projection]]
                 (let [actual-system
                       (get-in projection
                               [:projection/snapshot :snapshot/system])]
                   (when (not= projection-id actual-system)
                     {:role [:world/projections projection-id]
                      :expected-system projection-id
                      :actual-system actual-system})))
               (:world/projections world)))))

(defn seal-world
  "Validate and deterministically seal an UnsealedWorldRef.

   Result errors distinguish malformed data, mixed subsystem lineages and
   projections derived from a different authoritative basis."
  [world]
  (cond
    (not (unsealed-world-valid? world))
    (r/err :world/invalid
           {:world world
            :explain (m/explain UnsealedWorldRef world)})

    (seq (role-mismatches world))
    (r/err :world/role-mismatch
           {:mismatches (role-mismatches world)})

    (mixed-lineage? world)
    (r/err :world/mixed-lineage
           {:lineages (into #{} (map :snapshot/lineage) (snapshots world))})

    :else
    (let [basis-hash (sha256 (basis-data world))
          stale      (stale-projections world basis-hash)]
      (if (seq stale)
        (r/err :world/stale-projection
               {:basis-hash basis-hash
                :projections stale})
        (let [with-basis (assoc world :world/basis-hash basis-hash)]
          (r/ok (assoc with-basis :world/hash (sha256 with-basis))))))))

(defn verify-world
  "Return the WorldRef when its schema, lineage, projection basis and both
   seals are current; otherwise return a specific Result error."
  [world]
  (cond
    (not (world-ref-valid? world))
    (r/err :world/invalid
           {:world world
            :explain (m/explain WorldRef world)})

    (seq (role-mismatches world))
    (r/err :world/role-mismatch
           {:mismatches (role-mismatches world)})

    (mixed-lineage? world)
    (r/err :world/mixed-lineage
           {:lineages (into #{} (map :snapshot/lineage) (snapshots world))})

    :else
    (let [expected-basis (sha256 (basis-data world))
          stale          (stale-projections world expected-basis)
          expected-world (sha256 (dissoc world :world/hash))]
      (cond
        (not= expected-basis (:world/basis-hash world))
        (r/err :world/basis-seal-mismatch
               {:expected expected-basis
                :actual (:world/basis-hash world)})

        (seq stale)
        (r/err :world/stale-projection
               {:basis-hash expected-basis
                :projections stale})

        (not= expected-world (:world/hash world))
        (r/err :world/seal-mismatch
               {:expected expected-world
                :actual (:world/hash world)})

        :else
        (r/ok world)))))

;;; ---------------------------------------------------------------------------
;;; Predicates, constructors and reconstruction port
;;; ---------------------------------------------------------------------------

(defn snapshot-ref?
  "Total SnapshotRef predicate."
  [x]
  (snapshot-ref-valid? x))

(defn world-ref?
  "True only for a structurally valid AND correctly sealed WorldRef."
  [x]
  (r/ok? (verify-world x)))

(defn assurance?
  "Total Assurance predicate."
  [x]
  (assurance-valid? x))

(defn candidate?
  "Total Candidate predicate. Its nested WorldRef is additionally seal-checked."
  [x]
  (and (candidate-valid? x)
       (world-ref? (:candidate/world x))))

(defn make-candidate
  "Build a candidate with honest assurance defaults, then validate it."
  [candidate]
  (let [candidate (update candidate :candidate/assurance
                          #(merge default-assurance (or % {})))]
    (if (candidate? candidate)
      (r/ok candidate)
      (r/err :candidate/invalid
             {:candidate candidate
              :explain (m/explain Candidate candidate)}))))

(defprotocol IWorldSnapshotReader
  "Effect port for resolving historical component refs.

   Implementations MUST return a Result. Successful values are subsystem-owned
   immutable snapshots; implementations are responsible for checking the
   subsystem-native `:snapshot/hash` and `:snapshot/as-of` coordinates."
  (read-snapshot [reader snapshot-ref]))

(defn reconstruct-world
  "Resolve every component of a verified WorldRef in deterministic order.

   Returns `{:ok {:world/ref ref :world/snapshots {component value}}}`. A
   missing/invalid subsystem result stays explicit and is annotated with the
   component that could not be reconstructed."
  [reader world]
  (r/let-ok [verified (verify-world world)]
    (let [components
          (into [[:source (:world/source verified)]
                 [:carto (:world/carto verified)]
                 [:action-algebra (:world/action-algebra verified)]]
                (map (fn [[projection-id projection]]
                       [[:projection projection-id]
                        (:projection/snapshot projection)]))
                (sort-by (comp pr-str key) (:world/projections verified)))]
      (loop [[[component snapshot-ref] & more] components
             resolved {}]
        (if-not component
          (r/ok {:world/ref verified
                 :world/snapshots resolved})
          (let [result (read-snapshot reader snapshot-ref)]
            (cond
              (r/ok? result)
              (recur more (assoc resolved component (:ok result)))

              (r/err? result)
              (assoc result :world/component component
                            :world/snapshot-ref snapshot-ref)

              :else
              (r/err :world/non-result-reader
                     {:world/component component
                      :world/snapshot-ref snapshot-ref
                      :returned result}))))))))

;;; ---------------------------------------------------------------------------
;;; Function contracts
;;; ---------------------------------------------------------------------------
;;; Sealing/verification are a Result railway: {:ok value} or {:error kw ...}.
;;; The err categories are closed — each names one distinct way a world is not
;;; trustworthy — so the contracts enumerate them.

(defn- ok-of [schema] [:map [:ok schema]])

(defn- err-of [categories] [:map [:error (into [:enum] categories)]])

(def ^:private world-errors
  [:world/invalid :world/role-mismatch :world/mixed-lineage
   :world/stale-projection :world/basis-seal-mismatch :world/seal-mismatch])

(def ^:private SnapshotReader
  [:fn {:error/message "does not satisfy IWorldSnapshotReader"}
   #(satisfies? IWorldSnapshotReader %)])

(def ^:private ReconstructedWorld
  [:map
   [:world/ref WorldRef]
   [:world/snapshots [:map-of [:or :keyword [:tuple [:= :projection] :keyword]] :any]]])

(m/=> canonical-data [:=> [:cat :any] :any])
(m/=> sha256         [:=> [:cat :any] Sha256])
(m/=> seal-world
  [:=> [:cat :any]
   [:or (ok-of WorldRef)
        (err-of [:world/invalid :world/role-mismatch :world/mixed-lineage
                 :world/stale-projection])]])
(m/=> verify-world   [:=> [:cat :any] [:or (ok-of WorldRef) (err-of world-errors)]])
(m/=> snapshot-ref?  [:=> [:cat :any] :boolean])
(m/=> world-ref?     [:=> [:cat :any] :boolean])
(m/=> assurance?     [:=> [:cat :any] :boolean])
(m/=> candidate?     [:=> [:cat :any] :boolean])
(m/=> make-candidate
  [:=> [:cat :map] [:or (ok-of Candidate) (err-of [:candidate/invalid])]])
;; A reader's own err passes through unchanged (annotated with the component),
;; so the err branch admits any category the reader chose.
(m/=> reconstruct-world
  [:=> [:cat SnapshotReader :any]
   [:or (ok-of ReconstructedWorld) [:map [:error :keyword]]]])
