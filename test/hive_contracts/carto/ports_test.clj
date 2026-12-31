(ns hive-contracts.carto.ports-test
  "ICartoStoreProbe: the port exists with its one method, a stub provider
   satisfies it, and the identity schema accepts what a sandbox answers."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-contracts.carto.ports :as p]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(defrecord StubProbe [by-port]
  p/ICartoStoreProbe
  (store-identity [_ {:keys [nrepl-port]}]
    (if-let [id (get by-port nrepl-port)]
      (r/ok id)
      (r/err :stub/unreachable {:port nrepl-port}))))

(def own {:store/backend :datalevin
          :store/path    "/tmp/hive-mcp-cartolab/state/carto-datalevin"
          :store/home    "/tmp/hive-mcp-cartolab"})

(deftest the-port-exposes-exactly-store-identity
  (is (= '#{store-identity} (->> p/ICartoStoreProbe :sigs vals (map :name) set))))

(deftest a-stub-provider-satisfies-the-port
  (let [probe (->StubProbe {7960 own})]
    (is (p/store-probe? probe))
    (is (false? (p/store-probe? {})))
    (is (= own (:ok (p/store-identity probe {:nrepl-port 7960 :kind :sandbox}))))
    (is (r/err? (p/store-identity probe {:nrepl-port 7962})))))

(deftest the-identity-schema
  (is (p/store-identity? own))
  (is (p/store-identity? {:store/backend :datascript :store/path nil :store/home "/tmp/x"})
      "an in-heap store has no path")
  (testing "a backend is required"
    (is (false? (p/store-identity? (dissoc own :store/backend))))
    (is (false? (p/store-identity? nil))))
  (is (m/validate p/Server {:nrepl-port 7960 :kind :sandbox}))
  (is (not (m/validate p/Server {:nrepl-port 0}))))
