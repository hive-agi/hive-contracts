(ns hive-contracts.workflow.ast-contract-test
  "hive-test facets over the m/=> contracts of hive-contracts.workflow.ast:
   trifectas (conformance / relation / mutation) for the smart constructors
   and the EDN reader, a predicate facet for `valid?`, and an instrumented
   run of every contracted fn."
  (:require [clojure.test :refer [deftest is]]
            [malli.core :as m]
            [malli.instrument :as mi]
            [hive-schemas.test :as hst]
            [hive-contracts.workflow.ast :as ast]))

(def ^:private Args [:maybe [:map-of :keyword :int]])

(def ^:private Leaf
  [:map
   [:wf/op [:enum :wf.op/call :wf.op/pure]]
   [:wf/args [:map-of :keyword :int]]
   [:wf/children [:= []]]
   [:wf/id [:vector :int]]
   [:wf/meta [:map-of :keyword :int]]])

(def ^:private Children [:maybe [:vector {:max 3} Leaf]])

(defn- rooted?
  "Root id [] and every child re-addressed to its index path."
  [out children]
  (and (= [] (:wf/id out))
       (= (count children) (count (:wf/children out)))
       (every? true? (map-indexed (fn [i c] (= [i] (:wf/id c)))
                                  (:wf/children out)))))

(hst/deftrifecta-from-schema seq-builds-a-rooted-seq
  ast/seq*
  {:in  [:cat Args Children]
   :out ast/WorkflowAST
   :rel (fn [[_ cs] out] (and (= :wf.op/seq (:wf/op out)) (rooted? out cs)))})

(hst/deftrifecta-from-schema par-builds-a-rooted-par
  ast/par*
  {:in  [:cat Args Children Args]
   :out ast/WorkflowAST
   :rel (fn [[_ cs _] out] (and (= :wf.op/par (:wf/op out)) (rooted? out cs)))})

(hst/deftrifecta-from-schema call-is-a-leaf-carrying-its-args
  ast/call*
  {:in  [:cat Args]
   :out ast/WorkflowAST
   :rel (fn [[a] out] (and (= :wf.op/call (:wf/op out))
                           (= (or a {}) (:wf/args out))
                           (= [] (:wf/children out))))})

(hst/deftrifecta-from-schema edn->ast-normalises-ids
  ast/edn->ast
  {:in  Leaf
   :out ast/WorkflowAST
   :rel (fn [in out] (= (assoc in :wf/id []) out))})

(hst/deftrifecta-predicate valid-accepts-every-leaf
  ast/valid?
  {:schema Leaf})

(deftest every-public-fn-carries-a-contract
  (is (= '#{valid? explain seq* par* gate* loop* let* call* pure* ->edn edn->ast}
         (set (keys (get (m/function-schemas) 'hive-contracts.workflow.ast))))))

(deftest contracts-hold-under-instrumentation
  (let [filters [(mi/-filter-ns 'hive-contracts.workflow.ast)]]
    (mi/instrument! {:filters filters
                     :report  (fn [t d] (throw (ex-info (str t) (or d {}))))})
    (try
      (let [n (ast/seq* [(ast/call* {:verb :fx/a})
                         (ast/gate* {:when :p/ok?} [(ast/pure* {:value 1})])
                         (ast/loop* {:max-iters 2} [(ast/call* {:verb :fx/b})] {:doc "d"})
                         (ast/let* {:bindings [:x :wf.ref/in]} [])
                         (ast/par* {} nil)])]
        (is (ast/valid? n))
        (is (nil? (ast/explain n)))
        (is (map? (ast/explain {:wf/op :nope})))
        (is (= n (ast/edn->ast (ast/->edn n)))))
      (finally (mi/unstrument! {:filters filters})))))
