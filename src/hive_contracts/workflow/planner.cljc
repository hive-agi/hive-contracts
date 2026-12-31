(ns hive-contracts.workflow.planner
  "Goal-directed planning port + value-objects — the IGoalPlanner seam and the
   GoalSpec / GoalPlan / PlanStep schemas a planner consumes and emits.

   A GoalSpec states a planning problem propositionally: reach a :goal FactSet
   from an :init FactSet, bounded by :max-depth, under an opaque-verb policy
   (:opaque :skip | :reject). A planner (IGoalPlanner) returns a Result:
     ok  GoalPlan {:steps [PlanStep] :proof {step-id -> Fact} :cost int}
         — :steps are Plan-EDN step maps directly consumable by the plan
           front-end (frontend.plan/compile-plan*).
     err :goal/no-plan {:unsatisfiable [Fact ...]}
         — the blocked-fact regression chain naming what nobody provides.

   Value-object schemas are registered in hive-spi.schema.registry (the
   single-source lever driving validation, generation, and derivation):
     :hive.workflow.planner/step-id        plan-step / dependency id
     :hive.workflow.planner/plan-step      {:id :depends-on :method?}
     :hive.workflow.planner/goal-spec      the planning problem
     :hive.workflow.planner/goal-plan      the ok payload
     :hive.workflow.planner/no-plan-error  the :goal/no-plan err data
   Predicates `goal-spec?` / `plan-step?` / `goal-plan?` / `no-plan?` are total
   (never throw); `explain-goal-spec` / `explain-goal-plan` give fail-loud
   diagnostics; `coerce-goal-spec` fills the :max-depth / :opaque defaults;
   `no-plan` constructs the canonical :goal/no-plan Result err.

   hive-spi carries the CONTRACT only — no planner algorithm lives here; the
   NaivePlanner DefaultAdapter and the core.logic provider implement
   IGoalPlanner downstream."
  (:require [malli.core :as m]
            [malli.transform :as mt]
            [hive-dsl.result :as r]
            [hive-spi.schema.registry :as reg]
            [hive-contracts.workflow.facts :as facts]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-contracts.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; Value-object schemas
;;; ---------------------------------------------------------------------------
;;; GoalSpec is the planner's input; GoalPlan its ok payload; PlanStep a single
;;; Plan-EDN step. Fact / FactSet are reused from the fact vocabulary (G0).
;;; Registered under stable keys so validation / generation / JSON-Schema
;;; derivation resolve one source of truth.
;;; ===========================================================================

(def StepId
  "A plan-step identity, and a dependency reference to one: a keyword or string."
  [:or :keyword :string])

(def PlanStep
  "A Plan-EDN step map, directly consumable by the plan front-end. Carries an
   :id and its :depends-on producer edges (empty vector = a root); :method
   selects a dispatch strategy, falling back to the plan's :default-method when
   absent. Open — a planner may attach further keys (verb / argv) without a
   schema change."
  [:map
   [:id StepId]
   [:depends-on [:vector StepId]]
   [:method {:optional true} :keyword]])

(def GoalSpec
  "A propositional planning problem: reach :goal from :init within :max-depth,
   under the :opaque-verb policy. :max-depth defaults to 12 and :opaque to :skip
   (apply with `coerce-goal-spec`). Closed — an unknown key is a fail-loud typo."
  [:map {:closed true}
   [:goal facts/FactSet]
   [:init facts/FactSet]
   [:max-depth {:optional true :default 12} pos-int?]
   [:opaque {:optional true :default :skip} [:enum :skip :reject]]])

(def GoalPlan
  "A planner's ok payload: the emitted :steps, a :proof mapping each step id to
   the Fact it establishes, and the total :cost (sum of verb costs). Closed."
  [:map {:closed true}
   [:steps [:vector PlanStep]]
   [:proof [:map-of StepId facts/Fact]]
   [:cost nat-int?]])

(def NoPlanError
  "The data of the :goal/no-plan Result err: :unsatisfiable is the blocked-fact
   regression chain (the fact nobody provides, goal-ward first)."
  [:map
   [:unsatisfiable [:vector facts/Fact]]])

(reg/register! :hive.workflow.planner/step-id        StepId)
(reg/register! :hive.workflow.planner/plan-step      PlanStep)
(reg/register! :hive.workflow.planner/goal-spec      GoalSpec)
(reg/register! :hive.workflow.planner/goal-plan      GoalPlan)
(reg/register! :hive.workflow.planner/no-plan-error  NoPlanError)

(def ^:private goal-spec-valid? (m/validator GoalSpec))
(def ^:private plan-step-valid? (m/validator PlanStep))
(def ^:private goal-plan-valid? (m/validator GoalPlan))
(def ^:private goal-spec-defaults
  (mt/default-value-transformer {::mt/add-optional-keys true}))

;;; ===========================================================================
;;; Total predicates + diagnostics
;;; ===========================================================================

(defn goal-spec?
  "True iff `x` is a valid GoalSpec. Total; never throws."
  [x]
  (goal-spec-valid? x))

(defn plan-step?
  "True iff `x` is a valid PlanStep. Total; never throws."
  [x]
  (plan-step-valid? x))

(defn goal-plan?
  "True iff `x` is a valid GoalPlan (a planner ok payload). Total; never throws."
  [x]
  (goal-plan-valid? x))

(defn explain-goal-spec
  "malli explanation for `x` against GoalSpec, or nil if it conforms. Total."
  [x]
  (m/explain GoalSpec x))

(defn explain-goal-plan
  "malli explanation for `x` against GoalPlan, or nil if it conforms. Total."
  [x]
  (m/explain GoalPlan x))

(defn coerce-goal-spec
  "Fill GoalSpec optional defaults (:max-depth 12, :opaque :skip) on `x`,
   returning the completed map. Pure; does not validate — pair with
   `goal-spec?` / `explain-goal-spec` for fail-loud coercion."
  [x]
  (m/decode GoalSpec x goal-spec-defaults))

;;; ===========================================================================
;;; :goal/no-plan Result err — single-sourced category + constructor
;;; ===========================================================================

(def no-plan-category
  "The Result err category a planner returns when the goal is unreachable."
  :goal/no-plan)

(defn no-plan
  "Construct the canonical :goal/no-plan Result err. `unsatisfiable` = the
   blocked-fact regression chain (coerced to a vector). Railway err."
  [unsatisfiable]
  (r/err no-plan-category {:unsatisfiable (vec unsatisfiable)}))

(defn no-plan?
  "True iff `x` is a :goal/no-plan Result err. Total; never throws."
  [x]
  (and (r/err? x) (= no-plan-category (:error x))))

(def NoPlanResult
  "The canonical :goal/no-plan Result err."
  [:map
   [:error [:= :goal/no-plan]]
   [:unsatisfiable [:vector facts/Fact]]])

(m/=> goal-spec?        [:=> [:cat :any] :boolean])
(m/=> plan-step?        [:=> [:cat :any] :boolean])
(m/=> goal-plan?        [:=> [:cat :any] :boolean])
(m/=> explain-goal-spec [:=> [:cat :any] [:maybe :map]])
(m/=> explain-goal-plan [:=> [:cat :any] [:maybe :map]])
;; Does not validate: a non-map passes through decode unchanged.
(m/=> coerce-goal-spec  [:=> [:cat :any] :any])
(m/=> no-plan           [:=> [:cat [:sequential facts/Fact]] NoPlanResult])
(m/=> no-plan?          [:=> [:cat :any] :boolean])

;;; ===========================================================================
;;; Function contracts — predicates / explainers are TOTAL over :any;
;;; `coerce-goal-spec` is pure decode (no validation, so it is total over maps
;;; and passes non-maps through); `no-plan` is the single :goal/no-plan err.
;;; ===========================================================================

(def ^:private NoPlanResult
  [:map [:error [:= no-plan-category]] [:unsatisfiable [:vector facts/Fact]]])

(m/=> goal-spec?        [:=> [:cat :any] :boolean])
(m/=> plan-step?        [:=> [:cat :any] :boolean])
(m/=> goal-plan?        [:=> [:cat :any] :boolean])
(m/=> explain-goal-spec [:=> [:cat :any] [:maybe :map]])
(m/=> explain-goal-plan [:=> [:cat :any] [:maybe :map]])
(m/=> coerce-goal-spec
  [:=> [:cat :map]
   [:map [:max-depth :any] [:opaque :any]]])
(m/=> no-plan  [:=> [:cat [:sequential facts/Fact]] NoPlanResult])
(m/=> no-plan? [:=> [:cat :any] :boolean])

;;; ===========================================================================
;;; IGoalPlanner port
;;; ===========================================================================

(defprotocol IGoalPlanner
  "Synthesize a sound plan for a goal from a verb effect-ontology index."

  (plan-goal
    [this goal-spec verb-index opts]
    "Plan a route from GoalSpec :init to :goal over `verb-index`.

     Arguments:
       goal-spec  — GoalSpec {:goal :init :max-depth? :opaque?}.
       verb-index — Map verb-id -> effect ontology
                    {:requires FactSet :provides FactSet :deletes FactSet
                     :cost pos-int}. Sourced from the verb federation or given
                    explicitly (tests).
       opts       — Map; recognised keys are impl-defined and all optional.

     Returns: Result
       ok  GoalPlan {:steps [PlanStep ...]      ; Plan-EDN, front-end-consumable
                     :proof {step-id -> Fact}   ; fact each step establishes
                     :cost  int}                ; total plan cost
       err :goal/no-plan {:unsatisfiable [Fact ...]}  ; blocked-fact chain

     Total — communicates failure through the Result err, never by throwing."))
