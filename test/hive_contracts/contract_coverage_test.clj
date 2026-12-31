(ns hive-contracts.contract-coverage-test
  "Repo-wide contract-density gate, plus hive-test facets over the contracts
   the coverage wave added (ports, registry, lattice, candidate.world,
   workflow.planner, workflow.progress, role.card).

   The gate counts every PUBLIC defn in src/. Protocol methods are excluded:
   their shape is the protocol docstring, and malli instrumentation cannot
   wrap a protocol fn without breaking dispatch. defrecord factory fns
   (->Rec / map->Rec) are excluded: they are generated, positional, and
   carry no behaviour beyond the record's own fields."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [malli.instrument :as mi]
            [hive-schemas.test :as hst]
            [hive-contracts.agent.ports]
            [hive-contracts.agent.session-state]
            [hive-contracts.candidate.lifecycle]
            [hive-contracts.candidate.world :as w]
            [hive-contracts.event-backbone]
            [hive-contracts.lattice :as l]
            [hive-contracts.ports :as p]
            [hive-contracts.registry :as reg]
            [hive-contracts.role.card :as card]
            [hive-contracts.role.ports]
            [hive-contracts.schema :as s]
            [hive-contracts.store.conformance]
            [hive-contracts.workflow.ast]
            [hive-contracts.workflow.facts :as facts]
            [hive-contracts.workflow.planner :as planner]
            [hive-contracts.workflow.ports]
            [hive-contracts.workflow.progress :as progress]
            [hive-contracts.carto.ports]))

;;; ===========================================================================
;;; Gate
;;; ===========================================================================

(def source-namespaces
  "Every namespace under src/. Kept explicit so a new namespace must be added
   here (and so the gate does not depend on the working directory); the
   `source-namespaces-match-src` test fails when this list drifts."
  '[hive-contracts.agent.ports
    hive-contracts.agent.session-state
    hive-contracts.candidate.lifecycle
    hive-contracts.candidate.world
    hive-contracts.carto.ports
    hive-contracts.event-backbone
    hive-contracts.lattice
    hive-contracts.ports
    hive-contracts.registry
    hive-contracts.role.card
    hive-contracts.role.ports
    hive-contracts.schema
    hive-contracts.store.conformance
    hive-contracts.workflow.ast
    hive-contracts.workflow.facts
    hive-contracts.workflow.planner
    hive-contracts.workflow.ports
    hive-contracts.workflow.progress])

(def exemptions
  "qualified-symbol -> reason (> 40 chars). A public defn listed here is
   allowed to carry no m/=> contract. Empty: every public defn is contracted."
  {})

(def min-density
  "The density this repo has reached. Ratchet only upward."
  1.0)

(defn- record-factory? [sym]
  (let [n (name sym)]
    (or (str/starts-with? n "map->")
        (and (str/starts-with? n "->") (> (count n) 2)
             (Character/isUpperCase (.charAt n 2))))))

(defn public-defns
  "Qualified symbols of every public, non-macro, non-protocol-method fn."
  []
  (set (for [ns-sym source-namespaces
             [sym v] (ns-publics ns-sym)
             :when (and (fn? @v)
                        (not (:macro (meta v)))
                        (not (:protocol (meta v)))
                        ;; A guardrails >defprotocol method with guardrails
                        ;; enabled: its var is re-rooted to a checked wrapper,
                        ;; and :protocol is replaced by this key.
                        (not (:com.fulcrologic.guardrails.core/protocol (meta v)))
                        (not (instance? clojure.lang.MultiFn @v))
                        (not (record-factory? sym)))]
         (symbol (str ns-sym) (str sym)))))

(defn contracted []
  (set (for [[ns-sym fns] (m/function-schemas) [sym _] fns]
         (symbol (str ns-sym) (str sym)))))

(deftest source-namespaces-match-src
  (let [root (io/file "src")]
    (when (.isDirectory root)
      (is (= (set source-namespaces)
             (set (for [f (file-seq root)
                        :when (re-find #"\.clj[cs]?$" (.getName f))]
                    (-> (.getPath f)
                        (subs (inc (count (.getPath root))))
                        (str/replace #"\.clj[cs]?$" "")
                        (str/replace "/" ".")
                        (str/replace "_" "-")
                        symbol))))))))

(deftest exemptions-are-reasoned
  (doseq [[qn reason] exemptions]
    (is (< 40 (count reason)) (str qn " needs a reason over 40 chars"))))

(deftest contract-density-gate
  (let [pub       (public-defns)
        exempt    (set (keys exemptions))
        uncovered (set/difference pub (contracted) exempt)
        density   (/ (double (count (set/intersection pub (contracted))))
                     (max 1 (- (count pub) (count (set/intersection pub exempt)))))]
    (testing "no public defn lacks a contract or a reasoned exemption"
      (is (empty? uncovered) (str "uncovered: " (sort uncovered))))
    (testing "an exemption must name a real public defn"
      (is (empty? (set/difference exempt pub))))
    (is (<= min-density density) (str "density " density))))

;;; ===========================================================================
;;; Facets
;;; ===========================================================================

(hst/deftrifecta-from-schema unavailable-names-its-port
  p/unavailable
  {:in  [:cat :keyword]
   :out s/Unavailable
   :rel (fn [[port] out] (and (= port (:port out))
                              (= :contracts/provider-unavailable (:error out))))})

(hst/deftrifecta-from-schema no-plan-carries-the-blocked-chain
  planner/no-plan
  {:in  [:cat [:vector {:max 4} facts/Fact]]
   :out [:map [:error [:= :goal/no-plan]] [:unsatisfiable [:vector facts/Fact]]]
   :rel (fn [[chain] out] (and (= chain (:unsatisfiable out))
                               (planner/no-plan? out)))})

(hst/deftrifecta-from-schema tool-call-wire-keeps-the-name
  progress/tool-call->wire
  {:in  [:cat [:map [:name :string] [:args {:optional true} [:maybe :string]]]]
   :out progress/ToolCallWire
   :rel (fn [[tc] out] (and (= (:name tc) (:name out))
                            (= (or (:args tc) "") (:args out))))})

(hst/deftrifecta-from-schema expand-alias-resolves-the-vocabulary
  card/expand-alias
  {:in  [:cat [:or (into [:enum :inherit] card/model-alias-keys) :string]]
   :out [:maybe :string]
   :rel (fn [[ref] out] (= out (cond (string? ref) ref
                                     (= :inherit ref) nil
                                     :else (card/default-model-aliases ref))))})

(hst/deftrifecta-from-schema sha256-is-order-insensitive-over-sets
  w/sha256
  {:in  [:cat [:set {:max 6} :int]]
   :out w/Sha256
   :rel (fn [[xs] out] (= out (w/sha256 (into #{} (reverse (seq xs))))))})

(def ^:private chain (l/ranked-chain {:low 0 :mid 1 :high 2} :high))

(defn- meet-chain [vs] (l/meet-all chain vs))

(hst/deftrifecta-from-schema meet-all-keeps-the-weakest
  meet-chain
  {:in  [:cat [:vector {:max 5} [:enum :low :mid :high]]]
   :out [:enum :low :mid :high]
   :rel (fn [[vs] out] (= out (if (seq vs)
                                (apply min-key {:low 0 :mid 1 :high 2} vs)
                                :high)))})

(hst/deftrifecta-predicate plan-step-accepts-every-plan-step
  planner/plan-step?
  {:schema planner/PlanStep})

(hst/deftrifecta-predicate assurance-accepts-every-assurance
  w/assurance?
  {:schema w/Assurance})

(deftest ranked-chain-is-a-lawful-lattice-through-dual
  (is (empty? (l/law-violations (l/dual chain) [:low :mid :high]))))

(deftest new-contracts-hold-under-instrumentation
  (let [nses    ['hive-contracts.registry 'hive-contracts.ports 'hive-contracts.lattice
                 'hive-contracts.candidate.world 'hive-contracts.workflow.planner
                 'hive-contracts.role.card 'hive-contracts.event-backbone
                 'hive-contracts.agent.ports]
        filters [(apply mi/-filter-ns nses)]]
    (mi/instrument! {:filters filters
                     :report  (fn [t d] (throw (ex-info (str t) (or d {}))))})
    (try
      (testing "degraded registry facade answers its declared shapes"
        (reg/reset-providers!)
        (is (= :contracts/provider-unavailable
               (:error (reg/resolve-lsp-data {:project-root "/x"}))))
        (is (= "src" (reg/aggressive-filter "src" :clojure)))
        (is (contains? (reg/group-min-cut [] identity [:a] [:b]) :err))
        (is (= :noop (:status (reg/emit-types! "/x"))))
        (is (= {:anchors {}} (reg/anchors-for {:targets ["a/b"]})))
        (is (= 0 (:written (reg/anchor-write! [{:id "1" :target "a/b"}]))))
        (is (nil? (reg/parse-qn "a/b")))
        (is (false? (reg/store-exists? {:id :x})))
        (is (= [] (reg/q '[:find ?e :where [?e :a]] nil)))
        (is (= #{} (reg/applied-migrations nil)))
        (is (thrown? clojure.lang.ExceptionInfo (reg/connect {:id :x})))
        (is (false? (reg/registered? :IDatalogStore))))
      (testing "ports helpers"
        (is (p/noop? (get p/noops :ICodeIntel)))
        (is (thrown? clojure.lang.ExceptionInfo
                     (p/refuse-unprovided! :IDatalogStore :transact!))))
      (testing "planner and role card"
        (is (= {:goal #{} :init #{} :max-depth 12 :opaque :skip}
               (planner/coerce-goal-spec {:goal #{} :init #{}})))
        (is (card/valid? (card/role-card {:role/id :role/x :role/name "x"})))
        (is (map? (card/explain {}))))
      (testing "world railway"
        (is (= :world/invalid (:error (w/seal-world {}))))
        (is (false? (w/world-ref? {})))
        (is (= :candidate/invalid (:error (w/make-candidate {})))))
      (testing "lattice"
        (is (= :low (l/meet-all chain [:mid :low])))
        (is (= :mid (l/join-all (l/dual chain) [:high :mid]))))
      (finally (mi/unstrument! {:filters filters})))))
