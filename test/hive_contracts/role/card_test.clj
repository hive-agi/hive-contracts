(ns hive-contracts.role.card-test
  "Facets for the RoleCard value type: the smart constructor and the alias
   expansion as properties over their contracts, and a golden of the alias
   vocabulary."
  (:require [clojure.test :refer [deftest is]]
            [hive-contracts.role.card :as card]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private PartialCard
  "A partial card that always names :role/id and :role/name."
  [:map
   [:role/id :keyword]
   [:role/name :string]
   [:role/model {:optional true} card/ModelRef]
   [:role/tags {:optional true} [:vector :string]]])

(hst/deftrifecta-from-schema role-card-fills-defaults
  card/role-card
  {:in  PartialCard
   :out card/RoleCard
   :rel (fn [in out] (= out (merge card/default-card in)))
   :mutation true})

(hst/deftrifecta-from-schema expand-alias-resolves-refs
  card/expand-alias
  {:in  card/ModelRef
   :out [:maybe :string]
   :rel (fn [in out] (= out (cond (string? in) in
                                  (= :inherit in) nil
                                  :else (get card/default-model-aliases in))))
   :mutation true})

(hst/deftrifecta-predicate valid-accepts-role-cards
  card/valid?
  {:schema card/RoleCard})

(deftest role-card-fails-loud
  (let [data (try (card/role-card {:role/name "x"}) nil
                  (catch clojure.lang.ExceptionInfo e (ex-data e)))]
    (is (= :role/invalid (:error data)))
    (is (some? (:explanation data))))
  (is (nil? (card/explain (card/role-card {:role/id :role/a :role/name "a"})))))

(deftest-golden alias-vocabulary "test/golden/role/alias-vocabulary.edn"
  (into (sorted-map)
        (for [ref [:opus :sonnet :haiku :fable :inherit :unknown "claude-raw-id" 42]]
          [(pr-str ref) (card/expand-alias ref)])))
