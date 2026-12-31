(ns hive-contracts.ports.noop-test
  "Port law suites for every Noop adapter in `ports/noops`: each degraded
   answer is the shape the port's docstring promises, and the degraded
   envelope constructors are properties over their contracts."
  (:require [clojure.test :refer [deftest is]]
            [hive-contracts.ports :as p]
            [hive-contracts.schema :as s]
            [hive-schemas.port :refer [deftest-port-contract]]
            [hive-schemas.test :as hst]
            [malli.core :as m]))

(def ^:private Port (into [:enum] (sort (keys p/noops))))

(hst/deftrifecta-from-schema unavailable-names-its-port
  p/unavailable
  {:in  Port
   :out s/Unavailable
   :rel (fn [port out] (and (= port (:port out))
                            (= :contracts/provider-unavailable (:error out))))
   :mutation true})

(deftest every-noop-is-a-noop
  (doseq [[port impl] p/noops]
    (is (true? (p/noop? impl)) (str port))
    (is (false? (p/noop? {:port port})))))

(deftest refuse-unprovided-throws-the-envelope
  (doseq [port (keys p/noops)]
    (let [data (try (p/refuse-unprovided! port :op!) nil
                    (catch clojure.lang.ExceptionInfo e (ex-data e)))]
      (is (m/validate s/Unavailable (dissoc data :op)))
      (is (= :op! (:op data))))))

(def ^:private AnyArg [:or :string :keyword :map :nil])

(deftest-port-contract noop-code-intel
  {:port/methods
   {p/resolve-lsp-data              {:in [:cat s/LspParams] :out s/LspError}
    p/protocol-implementation-graph {:in [:cat [:vector :map]] :out :nil}}}
  (p/->NoopCodeIntel))

(deftest-port-contract noop-compressor
  {:port/methods
   {p/aggressive-filter {:in [:cat s/SourceText s/Lang] :out s/SourceText
                         :rel (fn [[content _] out] (= content out))}}}
  (p/->NoopCompressor))

(deftest-port-contract noop-kondo-types
  {:port/methods
   {p/emit-types! {:in [:cat :string :map] :out s/EmitTypesResult}}}
  (p/->NoopKondoTypes))

(deftest-port-contract noop-memory
  {:port/methods
   {p/get-memory-entry {:in [:cat :string] :out :nil}}}
  (p/->NoopMemoryResolve))

(deftest-port-contract noop-anchors
  {:port/methods
   {p/anchors-for   {:in [:cat s/AnchorQuery] :out [:map [:anchors [:map-of {:max 0} :any :any]]]}
    p/anchor-write! {:in [:cat [:vector s/AnchorWrite]] :out s/AnchorWriteResult}}}
  (p/->NoopMemoryAnchors))

(deftest-port-contract noop-structural
  {:port/methods
   {p/outline               {:in [:cat s/StructuralParams] :out :nil}
    p/ns-declaration        {:in [:cat s/StructuralParams] :out :nil}
    p/extract-form          {:in [:cat s/StructuralParams] :out :nil}
    p/file-outline          {:in [:cat :string] :out :nil}
    p/discover-source-roots {:in [:cat :string] :out :nil}
    p/guess-project-dir     {:in [:cat :string] :out :nil}
    p/parse-qn              {:in [:cat :string] :out :nil}}}
  (p/->NoopStructural))

(deftest-port-contract noop-datalog-readers
  {:port/methods
   {p/store-exists? {:in [:cat s/StoreCfg] :out [:= false]}
    p/release!      {:in [:cat s/Conn] :out :nil}
    p/db            {:in [:cat s/Conn] :out :nil}
    p/q             {:in [:cat s/DatalogQuery AnyArg [:maybe [:sequential :any]]] :out [:= []]}
    p/pull          {:in [:cat AnyArg s/PullPattern s/Eid] :out :nil}}}
  (p/->NoopDatalogStore))

(deftest-port-contract noop-temporal
  {:port/methods
   {p/basis   {:in [:cat AnyArg] :out :nil}
    p/history {:in [:cat AnyArg] :out :nil}
    p/as-of   {:in [:cat AnyArg AnyArg] :out :nil}
    p/since   {:in [:cat AnyArg AnyArg] :out :nil}}}
  (p/->NoopTemporalStore))

(deftest-port-contract noop-migrator-reader
  {:port/methods
   {p/applied-migrations {:in [:cat s/Conn] :out [:= #{}]}}}
  (p/->NoopSchemaMigrator))
