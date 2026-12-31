(ns hive-contracts.workflow.planner-test
  "Contract + schema tests for hive-contracts.workflow.planner — the IGoalPlanner port
   and the GoalSpec / GoalPlan / PlanStep value-objects. A fake in-test impl
   exercises the port contract (hive-spi is impl-free); malli + test.check give
   free schema coverage. The hive-schemas.test registry-wide proof lives in
   hive-schemas."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.properties :as prop]
            [malli.core :as m]
            [malli.generator :as mg]
            [hive-dsl.result :as r]
            [hive-spi.schema.registry :as reg]
            [hive-contracts.workflow.planner :as planner]))

;; ---------------------------------------------------------------------------
;; A sound-looking sample ok payload reused across cases.
;; ---------------------------------------------------------------------------

(def sample-plan
  {:steps [{:id :scan   :depends-on []      :method :dag-wave}
           {:id :test   :depends-on [:scan] :method :dag-wave}
           {:id :commit :depends-on [:test] :method :dag-wave}]
   :proof {:scan   [:carto/scanned "hive-spi"]
           :test   [:tests/green]
           :commit [:work/committed]}
   :cost 3})

;; ---------------------------------------------------------------------------
;; IGoalPlanner contract — fake impl (hive-spi carries the port, not an algo)
;; ---------------------------------------------------------------------------

(defn- protocol-method-names
  "The set of method-name symbols defined on protocol var `pvar`."
  [pvar]
  (->> @pvar :sigs vals (map :name) set))

(defrecord FakeGoalPlanner [canned]
  planner/IGoalPlanner
  (plan-goal [_ _goal-spec _verb-index _opts] canned))

(deftest goal-planner-contract
  (testing "IGoalPlanner exposes exactly plan-goal"
    (is (= '#{plan-goal} (protocol-method-names #'planner/IGoalPlanner))))
  (testing "a fake record satisfies IGoalPlanner"
    (is (satisfies? planner/IGoalPlanner (->FakeGoalPlanner (r/ok sample-plan)))))
  (testing "plan-goal is invocable and threads its Result through"
    (let [p   (->FakeGoalPlanner (r/ok sample-plan))
          res (planner/plan-goal p {:goal #{[:work/committed]} :init #{}} {} {})]
      (is (r/ok? res))
      (is (= sample-plan (:ok res)))
      (is (planner/goal-plan? (:ok res)))))
  (testing "a fake may also thread the :goal/no-plan err"
    (let [p   (->FakeGoalPlanner (planner/no-plan [[:work/committed]]))
          res (planner/plan-goal p {:goal #{[:work/committed]} :init #{}} {} {})]
      (is (planner/no-plan? res)))))

;; ---------------------------------------------------------------------------
;; ok payload — GoalPlan shape
;; ---------------------------------------------------------------------------

(deftest goal-plan-shape-validates
  (testing "a well-formed ok payload conforms"
    (is (planner/goal-plan? sample-plan))
    (is (nil? (planner/explain-goal-plan sample-plan))))
  (testing "steps are directly Plan-EDN step maps"
    (is (every? planner/plan-step? (:steps sample-plan)))
    (is (planner/plan-step? {:id "s0" :depends-on []}))          ; string id, no :method
    (is (not (planner/plan-step? {:id :s0})))                    ; missing :depends-on
    (is (not (planner/plan-step? {:id :s0 :depends-on #{:a}})))) ; deps not a vector
  (testing "malformed ok payloads are rejected (total; never throw)"
    (is (not (planner/goal-plan? {:steps [] :proof {} :cost -1})))          ; negative cost
    (is (not (planner/goal-plan? {:steps [{:id :x}] :proof {} :cost 0})))   ; bad step
    (is (not (planner/goal-plan? {:steps [] :proof {:s :not-a-fact} :cost 0}))) ; proof val not a Fact
    (is (not (planner/goal-plan? {:steps [] :proof {} :cost 0 :extra 1})))  ; closed
    (is (not (planner/goal-plan? nil)))
    (is (some? (planner/explain-goal-plan {:cost -1})))))

;; ---------------------------------------------------------------------------
;; err payload — :goal/no-plan shape
;; ---------------------------------------------------------------------------

(deftest no-plan-err-shape
  (testing "no-plan builds the canonical Result err naming the blocked chain"
    (let [chain [[:work/committed] [:tests/green]]
          res   (planner/no-plan chain)]
      (is (r/err? res))
      (is (planner/no-plan? res))
      (is (= :goal/no-plan (:error res)))
      (is (= :goal/no-plan planner/no-plan-category))
      (is (= chain (:unsatisfiable res)))
      (is (m/validate planner/NoPlanError {:unsatisfiable (:unsatisfiable res)}))))
  (testing "no-plan coerces its chain to a vector"
    (is (vector? (:unsatisfiable (planner/no-plan (list [:a/b]))))))
  (testing "no-plan? is false for ok and for other errs"
    (is (not (planner/no-plan? (r/ok sample-plan))))
    (is (not (planner/no-plan? (r/err :other/thing {}))))
    (is (not (planner/no-plan? nil)))))

;; ---------------------------------------------------------------------------
;; GoalSpec — validation, defaults, registry single-source
;; ---------------------------------------------------------------------------

(deftest goal-spec-validates-and-rejects
  (testing "minimal + full goal specs validate"
    (is (planner/goal-spec? {:goal #{[:work/committed]} :init #{}}))
    (is (planner/goal-spec? {:goal #{[:a/b]} :init #{[:c/d]} :max-depth 5 :opaque :reject})))
  (testing "invalid goal specs are rejected (total)"
    (is (not (planner/goal-spec? {:goal #{[:a/b]}})))                    ; missing :init
    (is (not (planner/goal-spec? {:goal #{[:a/b]} :init #{} :bogus 1}))) ; closed
    (is (not (planner/goal-spec? {:goal #{[:foo]} :init #{}})))          ; :foo not namespaced -> not a Fact
    (is (not (planner/goal-spec? {:goal #{[:a/b]} :init #{} :opaque :nope})))
    (is (not (planner/goal-spec? {:goal #{[:a/b]} :init #{} :max-depth 0}))) ; pos-int only
    (is (not (planner/goal-spec? nil)))
    (is (some? (planner/explain-goal-spec {:goal #{[:a/b]}})))))

(deftest coerce-goal-spec-fills-defaults
  (testing ":max-depth defaults to 12, :opaque to :skip"
    (is (= {:goal #{[:a/b]} :init #{} :max-depth 12 :opaque :skip}
           (planner/coerce-goal-spec {:goal #{[:a/b]} :init #{}}))))
  (testing "explicit values are preserved"
    (is (= {:goal #{[:a/b]} :init #{} :max-depth 3 :opaque :reject}
           (planner/coerce-goal-spec {:goal #{[:a/b]} :init #{} :max-depth 3 :opaque :reject}))))
  (testing "a coerced minimal spec is a valid GoalSpec"
    (is (planner/goal-spec? (planner/coerce-goal-spec {:goal #{[:a/b]} :init #{}})))))

(deftest schemas-registered-single-source
  (testing "planner value-objects resolve through the hive registry"
    (is (reg/validate :hive.workflow.planner/goal-spec {:goal #{[:a/b]} :init #{}}))
    (is (reg/validate :hive.workflow.planner/plan-step {:id :s :depends-on []}))
    (is (reg/validate :hive.workflow.planner/goal-plan sample-plan))
    (is (reg/validate :hive.workflow.planner/step-id :s))
    (is (contains? (reg/registered) :hive.workflow.planner/goal-spec))
    (is (contains? (reg/registered) :hive.workflow.planner/goal-plan))
    (is (contains? (reg/registered) :hive.workflow.planner/no-plan-error))))

;; ---------------------------------------------------------------------------
;; Free schema coverage — generate then validate the value-objects
;; ---------------------------------------------------------------------------

(deftest generation-yields-valid-value-objects
  (testing "generated GoalSpecs / GoalPlans conform to their own schema"
    (is (every? planner/goal-spec? (mg/sample planner/GoalSpec {:size 20})))
    (is (every? planner/goal-plan? (mg/sample planner/GoalPlan {:size 20})))
    (is (every? planner/plan-step? (mg/sample planner/PlanStep {:size 20})))))

(defspec generated-goal-specs-conform 100
  (prop/for-all [gs (mg/generator planner/GoalSpec)]
    (planner/goal-spec? gs)))

(defspec generated-goal-plans-conform 100
  (prop/for-all [gp (mg/generator planner/GoalPlan)]
    (planner/goal-plan? gp)))
