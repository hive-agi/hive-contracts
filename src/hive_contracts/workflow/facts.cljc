(ns hive-contracts.workflow.facts
  "Propositional fact vocabulary — value-objects + closed-vocabulary registry.

   A Fact is a ground EDN tuple [namespaced-kw & ground-literal-args]:
   propositional (no variables / no lifting), EDN-printable, and its identity
   is value equality (two facts are equal iff they are equal vectors). A
   FactSet is a set of Facts. Facts are the STRIPS-style world propositions a
   verb's :requires / :provides speak in (the effect ontology, G1+).

   Value-object schemas — registered in hive-spi.schema.registry (the
   single-source lever: one registered schema drives validation, generation,
   and derived artifacts):
     :hive.workflow.facts/ground-literal  scalar EDN literal fact argument
     :hive.workflow.facts/fact            [qualified-kw & ground-literals]
     :hive.workflow.facts/fact-set        #{Fact ...}
   Predicates `fact?` / `fact-set?` (total, never throw); `explain-fact` /
   `explain-fact-set` for fail-loud diagnostics; `fact->edn` / `edn->fact`
   (and the -set variants) canonicalise to the vector / set form and round-trip.

   Closed fact vocabulary (atom-backed OCP seam; mirrors the verb-vocab safety
   rule): `register-fact!` {:id namespaced-kw :doc string} REFUSES an
   un-namespaced id (Result err :facts/unnamespaced-fact); `known-fact?`
   membership; `list-facts` / `fact-doc` introspection. The vocabulary starts
   empty — fact predicates are contributed through the seam by downstream verb
   packs, never hardcoded here."
  (:require [malli.core :as m]
            [hive-dsl.result :as r]
            [hive-spi.schema.registry :as reg]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-contracts.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; Value-object schemas
;;; ---------------------------------------------------------------------------
;;; A Fact is a sequence whose head is a qualified keyword (the fact predicate
;;; id) followed by zero or more ground literal args. Modelled with the :cat
;;; regex schema; :gen/fmap coerces generated samples to the canonical vector
;;; form. Registered under stable keys so validation / generation / JSON-Schema
;;; derivation resolve one source of truth.
;;; ===========================================================================

(def GroundLiteral
  "A ground literal fact argument: a scalar EDN value. Excludes symbols — a
   symbol would denote a variable, and the MVP is propositional (ground-only)."
  [:or :keyword :string :boolean :int :double])

(def Fact
  "A ground propositional fact: a vector whose head is a qualified keyword
   (the fact predicate id) followed by zero or more ground literal args.
   Equality is value equality; generation yields the canonical vector form."
  [:cat {:gen/fmap vec} :qualified-keyword [:* GroundLiteral]])

(def FactSet
  "A set of Facts — the unit an effect ontology's :requires / :provides and a
   planner's goal / init states carry."
  [:set Fact])

(reg/register! :hive.workflow.facts/ground-literal GroundLiteral)
(reg/register! :hive.workflow.facts/fact           Fact)
(reg/register! :hive.workflow.facts/fact-set       FactSet)

(def ^:private fact-valid?     (m/validator Fact))
(def ^:private fact-set-valid? (m/validator FactSet))

(defn fact?
  "True iff `x` is a valid ground propositional Fact. Total; never throws."
  [x]
  (fact-valid? x))

(defn fact-set?
  "True iff `x` is a valid FactSet (a set of Facts). Total; never throws."
  [x]
  (fact-set-valid? x))

(defn explain-fact
  "malli explanation for `x` against Fact, or nil if it conforms. Total."
  [x]
  (m/explain Fact x))

(defn explain-fact-set
  "malli explanation for `x` against FactSet, or nil if it conforms. Total."
  [x]
  (m/explain FactSet x))

;;; ===========================================================================
;;; Canonicalisation + EDN round-trip
;;; ---------------------------------------------------------------------------
;;; A Fact IS plain EDN; the helpers pin the canonical VECTOR form (a hand- or
;;; regex-produced sequence coerces to a vector) and FAIL LOUD on non-facts.
;;; ===========================================================================

(defn edn->fact
  "Coerce EDN `x` (a sequential) to the canonical Fact vector and validate.
   Throws :facts/invalid-fact if the result is not a Fact."
  [x]
  (let [v (when (sequential? x) (vec x))]
    (if (and v (fact-valid? v))
      v
      (throw (ex-info "Not a valid Fact"
                      {:error :facts/invalid-fact :value x
                       :explanation (when v (m/explain Fact v))})))))

(defn fact->edn
  "Project Fact `f` to its canonical EDN vector. Throws :facts/invalid-fact if
   `f` is not a Fact. Reflexive with `edn->fact` over conformant facts."
  [f]
  (edn->fact f))

(defn edn->fact-set
  "Coerce EDN `x` (a coll of facts) to the canonical FactSet and validate.
   Throws :facts/invalid-fact-set if the result is not a FactSet (each element
   fails loud through `edn->fact`)."
  [x]
  (let [s (when (coll? x) (into #{} (map edn->fact) x))]
    (if (and s (fact-set-valid? s))
      s
      (throw (ex-info "Not a valid FactSet"
                      {:error :facts/invalid-fact-set :value x
                       :explanation (when s (m/explain FactSet s))})))))

(defn fact-set->edn
  "Project FactSet `fs` to its canonical EDN set of vectors. Throws
   :facts/invalid-fact-set if `fs` is not a FactSet. Reflexive with
   `edn->fact-set` over conformant fact-sets."
  [fs]
  (edn->fact-set fs))

;;; ===========================================================================
;;; Closed fact vocabulary (OCP seam)
;;; ---------------------------------------------------------------------------
;;; Namespaced-id safety rule: a fact predicate
;;; id MUST be a namespaced keyword. Vocabulary membership is the closed set
;;; that strict verb-ontology validation (G1) checks a fact's predicate against.
;;; ===========================================================================

(defonce ^:private vocab* (atom {}))

(defn- namespaced-fact-id?
  "True iff `id` is a namespaced (qualified) keyword."
  [id]
  (and (keyword? id) (some? (namespace id))))

(defn register-fact!
  "Register fact predicate `spec` = {:id namespaced-kw :doc string} in the
   closed vocabulary. REFUSES an un-namespaced (or non-keyword) id — Result
   err :facts/unnamespaced-fact — mirroring the verb-vocab safety rule.
   Idempotent per id. Railway: ok id | err."
  [{:keys [id doc]}]
  (if-not (namespaced-fact-id? id)
    (r/err :facts/unnamespaced-fact
           {:id id :reason "fact id must be a namespaced keyword"})
    (do (swap! vocab* assoc id {:id id :doc (or doc "")})
        (r/ok id))))

(defn known-fact?
  "True iff fact predicate id `id` (a namespaced keyword — the head of a Fact)
   is registered in the vocabulary. Pure."
  [id]
  (contains? @vocab* id))

(defn fact-doc
  "The :doc string for registered fact id `id`, or nil when unknown. Pure."
  [id]
  (get-in @vocab* [id :doc]))

(defn list-facts
  "Introspection: the registered fact specs {:id :doc}, sorted by id. Pure
   snapshot of the vocabulary."
  []
  (->> @vocab* vals (sort-by :id) vec))

;;; ===========================================================================
;;; Function contracts
;;; ---------------------------------------------------------------------------
;;; Predicates / explainers are TOTAL over :any. The canonicalisers are
;;; partial (fail loud) — their contracts pin the success shape. Registration
;;; is a Result railway: ok namespaced-id | err :facts/unnamespaced-fact.
;;; ===========================================================================

(def ^:private FactSpec
  "Shape `register-fact!` takes / `list-facts` returns."
  [:map [:id :any] [:doc {:optional true} [:maybe :string]]])

(def ^:private RegisterResult
  [:or
   [:map [:ok :qualified-keyword]]
   [:map [:error [:= :facts/unnamespaced-fact]]]])

(m/=> fact?            [:=> [:cat :any] :boolean])
(m/=> fact-set?        [:=> [:cat :any] :boolean])
(m/=> explain-fact     [:=> [:cat :any] [:maybe :map]])
(m/=> explain-fact-set [:=> [:cat :any] [:maybe :map]])

(m/=> edn->fact      [:=> [:cat [:sequential :any]] [:and vector? Fact]])
(m/=> fact->edn      [:=> [:cat [:sequential :any]] [:and vector? Fact]])
(m/=> edn->fact-set  [:=> [:cat [:or [:sequential :any] [:set :any]]] FactSet])
(m/=> fact-set->edn  [:=> [:cat [:or [:sequential :any] [:set :any]]] FactSet])

(m/=> register-fact! [:=> [:cat FactSpec] RegisterResult])
(m/=> known-fact?    [:=> [:cat :any] :boolean])
(m/=> fact-doc       [:=> [:cat :any] [:maybe :string]])
(m/=> list-facts     [:=> :cat [:vector [:map [:id :qualified-keyword] [:doc :string]]]])

(defprotocol IFactSource
  "Boundary seam: collects the CURRENT init FactSet from the live world.
   Total contract: `current-facts` returns a Result and MUST NOT throw."
  (current-facts [this ctx]
    "Return a Result: ok FactSet (facts that hold for `ctx`) | err. Never throws."))