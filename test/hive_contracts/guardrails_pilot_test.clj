;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-contracts.guardrails-pilot-test
  "GUARDRAILS-PROTOCOL-PILOT: IMemoryResolve is declared with guardrails'
   >defprotocol.

   Run both ways:
     clojure -M:test              guardrails off: the port behaves exactly as a
                                  plain defprotocol, and nothing is checked.
     clojure -M:test:guardrails   guardrails on: a provider that breaks the
                                  gspec fails the call."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-contracts.ports :as p]
            [hive-contracts.registry :as r]))

(use-fixtures :each (fn [t] (r/reset-providers!) (t) (r/reset-providers!)))

(def guardrails-on?
  (some? (System/getProperty "guardrails.enabled")))

(defrecord BadReturnMemoryResolve []
  p/IMemoryResolve
  ;; Breaks s/MemoryEntry: a number is neither nil nor a map.
  (get-memory-entry [_ _id] 42))

(defrecord GoodMemoryResolve []
  p/IMemoryResolve
  (get-memory-entry [_ id] {:tags [(str "qn:" id)]}))

(defn- thrown [f]
  (try (f) nil (catch Throwable e e)))

(deftest conforming-provider-passes-either-way
  (r/register! :IMemoryResolve (->GoodMemoryResolve))
  (is (= {:tags ["qn:a"]} (r/get-memory-entry "a")))
  (is (= {:tags ["qn:a"]} (p/get-memory-entry (->GoodMemoryResolve) "a"))))

(deftest noop-provider-passes-either-way
  (is (nil? (r/get-memory-entry "a"))))

(deftest protocol-is-still-a-protocol
  (is (satisfies? p/IMemoryResolve (->GoodMemoryResolve)))
  (is (satisfies? p/IMemoryResolve (get p/noops :IMemoryResolve))))

(deftest bad-provider-return
  (r/register! :IMemoryResolve (->BadReturnMemoryResolve))
  (if guardrails-on?
    (testing "guardrails on: a non-conforming return value fails the call"
      (is (some? (thrown #(r/get-memory-entry "a")))))
    (testing "guardrails off: nothing is checked, behaviour is unchanged"
      (is (= 42 (r/get-memory-entry "a"))))))

(deftest bad-argument
  (if guardrails-on?
    (testing "guardrails on: a non-string id fails the call, on any impl"
      (is (some? (thrown #(p/get-memory-entry (->GoodMemoryResolve) :not-a-string)))))
    (testing "guardrails off: nothing is checked"
      (is (= {:tags ["qn::not-a-string"]}
             (p/get-memory-entry (->GoodMemoryResolve) :not-a-string))))))
