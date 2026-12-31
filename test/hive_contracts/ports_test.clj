;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-contracts.ports-test
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [malli.core :as m]
            [hive-contracts.schema :as s]
            [hive-contracts.ports :as p]
            [hive-contracts.registry :as r]))

(use-fixtures :each (fn [t] (r/reset-providers!) (t) (r/reset-providers!)))

;; =============================================================================
;; The load-bearing contract: no provider => no throw, degraded value
;; =============================================================================

(deftest degrades-without-any-provider
  (testing "every facade fn answers without a provider on the classpath"
    (is (= :contracts/provider-unavailable
           (:error (r/resolve-lsp-data {:project-root "/tmp/x"}))))
    (is (= "(defn f [] 1)" (r/aggressive-filter "(defn f [] 1)" :clojure)))
    (is (contains? (r/group-min-cut [] (constantly 1.0) #{:a} #{:b}) :err))
    (is (= :noop (:status (r/emit-types! "/tmp/x"))))
    (is (nil? (r/get-memory-entry "id-1")))))

(deftest no-port-throws-on-absence
  (testing "absence is a value, never an exception"
    (doseq [[label f] [["resolve-lsp-data" #(r/resolve-lsp-data {:project-id "p"})]
                       ["aggressive-filter" #(r/aggressive-filter "x" :clojure)]
                       ["group-min-cut"     #(r/group-min-cut [] (constantly 1.0) #{} #{})]
                       ["emit-types!"       #(r/emit-types! "/tmp/x" :nses ['a])]
                       ["get-memory-entry"  #(r/get-memory-entry "i")]]]
      (is (nil? (try (f) nil (catch Throwable e e)))
          (str label " must not throw when unprovided")))))

;; =============================================================================
;; Degraded shapes conform to the declared schemas
;; =============================================================================

(deftest noop-shapes-validate
  (is (m/validate s/Unavailable (p/unavailable :ICodeIntel)))
  (is (m/validate s/LspError (r/resolve-lsp-data {:project-root "/tmp/x"})))
  (is (m/validate s/MinCutResult (r/group-min-cut [] (constantly 1.0) #{:a} #{:b})))
  (is (m/validate s/EmitTypesResult (r/emit-types! "/tmp/x")))
  (is (m/validate s/MemoryEntry (r/get-memory-entry "i"))))

(deftest every-port-has-a-satisfying-noop
  (doseq [[port proto] p/port->protocol]
    (is (satisfies? proto (get p/noops port))
        (str port " Noop must satisfy its protocol"))))

;; =============================================================================
;; DIP / LSP: registering swaps behaviour, nothing above changes
;; =============================================================================

(defrecord StubCompressor []
  p/ICompressor
  (aggressive-filter [_ content _lang] (str "C:" content)))

(defrecord StubMemoryResolve []
  p/IMemoryResolve
  (get-memory-entry [_ id] {:tags [(str "qn:" id)]}))

(deftest register-swaps-behaviour
  (is (= "x" (r/aggressive-filter "x" :clojure)) "degraded before")
  (r/register! :ICompressor (->StubCompressor))
  (is (r/registered? :ICompressor))
  (is (= "C:x" (r/aggressive-filter "x" :clojure)) "provider after")
  (r/unregister! :ICompressor)
  (is (not (r/registered? :ICompressor)))
  (is (= "x" (r/aggressive-filter "x" :clojure)) "degraded again"))

(deftest register-is-independent-per-port
  (r/register! :IMemoryResolve (->StubMemoryResolve))
  (is (= {:tags ["qn:abc"]} (r/get-memory-entry "abc")))
  (is (= "x" (r/aggressive-filter "x" :clojure))
      "an unrelated port stays degraded"))

(deftest register-rejects-non-satisfying-impl
  (testing "wiring errors fail loudly; only absence degrades"
    (is (thrown? clojure.lang.ExceptionInfo
                 (r/register! :ICompressor (->StubMemoryResolve))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (r/register! :INoSuchPort (->StubCompressor))))))

;; =============================================================================
;; Arity delegation
;; =============================================================================

(defrecord RecordingGraphAlgos [seen]
  p/IGraphAlgos
  (group-min-cut [this e w sg sk] (p/group-min-cut this e w sg sk nil))
  (group-min-cut [_ _e _w _sg _sk opts] (reset! seen opts) {:ok {:flow-value 0.0 :cut-edges []}}))

(deftest four-arity-delegates-with-nil-opts
  (let [seen (atom :unset)]
    (r/register! :IGraphAlgos (->RecordingGraphAlgos seen))
    (r/group-min-cut [] (constantly 1.0) #{:a} #{:b})
    (is (nil? @seen))
    (r/group-min-cut [] (constantly 1.0) #{:a} #{:b} {:algo :bfs})
    (is (= {:algo :bfs} @seen))))

;; =============================================================================
;; Schema sanity for the params value object
;; =============================================================================

(deftest lsp-params-requires-a-target
  (is (m/validate s/LspParams {:project-root "/tmp/x"}))
  (is (m/validate s/LspParams {:project-id "hive"}))
  (is (not (m/validate s/LspParams {})))
  (is (not (m/validate s/LspParams {:project-root "" :project-id nil}))))

;; =============================================================================
;; IStructural — every method degrades to nil, which is what carto's existing
;; `when-let` / `(or ... (constantly nil))` fallbacks already expect.
;; =============================================================================

(deftest structural-degrades-to-nil
  (is (nil? (r/outline {:file "/tmp/a.clj"})))
  (is (nil? (r/ns-declaration {:file "/tmp/a.clj"})))
  (is (nil? (r/extract-form {:file "/tmp/a.clj" :qn "a/b"})))
  (is (nil? (r/file-outline "(ns a)")))
  (is (nil? (r/discover-source-roots "/tmp/proj")))
  (is (nil? (r/guess-project-dir "hive-mcp")))
  (is (nil? (r/parse-qn "a/b")))
  (is (nil? (r/resolve-ns-to-file "a" "/tmp/proj")))
  (is (nil? (r/resolve-ns-to-file "a" "/tmp/proj" ["src"]))))

(deftest code-intel-graph-degrades-to-nil
  (is (nil? (r/protocol-implementation-graph []))))

(defrecord StubStructural []
  p/IStructural
  (outline [_ params] {:forms [] :src (:file params)})
  (ns-declaration [_ _] {:ns 'a})
  (extract-form [_ _] {:form "(def x 1)"})
  (file-outline [_ _] {:forms []})
  (discover-source-roots [_ _] ["src" "test"])
  (guess-project-dir [_ scope] (str "/root/" scope))
  (parse-qn [_ qn] (vec (.split ^String qn "/")))
  (resolve-ns-to-file [_ n d] (str d "/" n ".clj"))
  (resolve-ns-to-file [_ n d _roots] (str d "/" n ".clj")))

(deftest structural-swaps-wholesale
  (r/register! :IStructural (->StubStructural))
  (is (= {:forms [] :src "/tmp/a.clj"} (r/outline {:file "/tmp/a.clj"})))
  (is (= ["a" "b"] (r/parse-qn "a/b")))
  (is (= "/root/hive" (r/guess-project-dir "hive")))
  (is (= "/d/a.clj" (r/resolve-ns-to-file "a" "/d")))
  (is (= "/d/a.clj" (r/resolve-ns-to-file "a" "/d" ["src"])))
  (r/unregister! :IStructural)
  (is (nil? (r/outline {:file "/tmp/a.clj"}))))

(deftest every-port-is-covered-by-the-facade
  (testing "port->protocol and noops agree on the port set"
    (is (= (set (keys p/port->protocol)) (set (keys p/noops))))
    (is (seq p/port->protocol) "the facade declares at least one port"))
  (testing "every declared noop satisfies the protocol its port names"
    (doseq [[port protocol] p/port->protocol]
      (is (satisfies? protocol (get p/noops port))
          (str "the noop for " port " must satisfy the protocol it stands in for")))))
