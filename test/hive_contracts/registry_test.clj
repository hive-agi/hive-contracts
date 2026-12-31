(ns hive-contracts.registry-test
  "The facade's forwarding law, as properties over the facade contracts with a
   stub adapter registered, and a golden of the whole facade degraded vs
   provided."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is use-fixtures]]
            [hive-contracts.ports :as p]
            [hive-contracts.registry :as r]
            [hive-contracts.schema :as s]
            [hive-contracts.store.memory-stub :as mem]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(use-fixtures :each (fn [t] (r/reset-providers!) (t) (r/reset-providers!)))

(defrecord EchoStructural []
  p/IStructural
  (outline [_ params] {:outline params})
  (ns-declaration [_ params] {:ns-decl params})
  (extract-form [_ params] {:form params})
  (file-outline [_ source] {:chars (count source)})
  (discover-source-roots [_ dir] [(str dir "/src")])
  (guess-project-dir [_ scope] (str "/root/" scope))
  (parse-qn [_ qn] (let [[a b] (str/split qn #"/" 2)] (when b [a b])))
  (resolve-ns-to-file [_ n d] (str d "/" n ".clj"))
  (resolve-ns-to-file [_ n d roots] (str d "/" (first roots) "/" n ".clj")))

(hst/deftrifecta-from-schema facade-degrades-to-identity
  r/aggressive-filter
  {:in  [:cat s/SourceText s/Lang]
   :out s/SourceText
   :rel (fn [[content _] out] (= content out))
   :mutation true})

(deftest registered?-tracks-register-and-unregister
  (doseq [port (keys p/noops)]
    (is (false? (r/registered? port)))
    (is (p/noop? (r/provider port))))
  (r/register! :IStructural (->EchoStructural))
  (is (true? (r/registered? :IStructural)))
  (is (nil? (r/unregister! :IStructural)))
  (is (false? (r/registered? :IStructural)))
  (is (nil? (r/provider :INoSuchPort))))

(defrecord ScalarStore []
  p/IDatalogStore
  (store-exists? [_ _] true)
  (create-store! [_ _] nil)
  (delete-store! [_ _] nil)
  (connect [_ _] :conn)
  (release! [_ _] nil)
  (transact! [_ _ _] {})
  (db [_ _] :db)
  (q [_ query _ _] (when (some #{'.} query) 42))
  (pull [_ _ _ _] nil))

(deftest scalar-find-results-pass-the-q-contract
  (r/register! :IDatalogStore (->ScalarStore))
  (is (= 42 (r/q '[:find (count ?e) . :where [?e :a]] :db)))
  (is (= 42 (r/q '[:find ?x . :where [?x :a]] :db)))
  (is (nil? (r/q '[:find ?x :where [?x :a]] :db))))

(deftest resolve-ns-to-file-admits-nil-dir-and-roots
  (r/register! :IStructural (->EchoStructural))
  (is (= "/a.clj" (r/resolve-ns-to-file "a" nil)))
  (is (= "/p//a.clj" (r/resolve-ns-to-file "a" "/p" nil))))

(defn- structural-calls []
  {:outline         (r/outline {:file "/p/a.clj"})
   :ns-declaration  (r/ns-declaration {:file "/p/a.clj"})
   :extract-form    (r/extract-form {:file "/p/a.clj"})
   :file-outline    (r/file-outline "(ns a)")
   :source-roots    (r/discover-source-roots "/p")
   :project-dir     (r/guess-project-dir "hive")
   :parse-qn        (r/parse-qn "a.b/c")
   :ns->file        (r/resolve-ns-to-file "a" "/p")
   :ns->file-roots  (r/resolve-ns-to-file "a" "/p" ["test"])
   :impl-graph      (r/protocol-implementation-graph [])
   :memory-entry    (r/get-memory-entry "id-1")
   :anchors         (r/anchors-for {:targets ["/p/a.clj"]})
   :anchor-write    (r/anchor-write! [{:id "m1" :target "/p/a.clj"}])
   :emit-types      (r/emit-types! "/p" :nses ['a])
   :min-cut         (r/group-min-cut [] (constantly 1.0) #{:a} #{:b})
   :lsp             (:error (r/resolve-lsp-data {:project-root "/p"}))
   :exists?         (r/store-exists? {:id :g})
   :temporal        [(r/basis nil) (r/history nil) (r/as-of nil 1) (r/since nil 1)]})

(deftest-golden facade-degraded-and-provided "test/golden/registry/facade.edn"
  (let [degraded (assoc (structural-calls) :applied (r/applied-migrations :conn))
        store    (mem/memory-store)]
    (r/register! :IStructural (->EchoStructural))
    (doseq [port [:IDatalogStore :ITemporalStore :ISchemaMigrator]] (r/register! port store))
    (r/create-store! {:id :g})
    (let [conn     (r/connect {:id :g})
          migrated (r/migrate! conn [{:id :v1 :tx-data [{:db/ident :person/name
                                                         :db/valueType :db.type/string
                                                         :db/cardinality :db.cardinality/one
                                                         :db/unique :db.unique/identity}]}])
          _        (r/transact! conn [{:person/name "ada"}])
          names    (r/q '[:find ?n :where [_ :person/name ?n]] (r/db conn))
          provided (assoc (structural-calls)
                          :migrated migrated
                          :names (vec (sort (map first names)))
                          :pulled (:person/name (r/pull (r/db conn) '[*] [:person/name "ada"]))
                          :applied (vec (sort (r/applied-migrations conn)))
                          :released (r/release! conn))]
      (r/delete-store! {:id :g})
      ;; The temporal values are engine-internal counters; pin only their kind.
      {:degraded degraded
       :provided (update provided :temporal #(mapv (comp some? identity) %))})))
