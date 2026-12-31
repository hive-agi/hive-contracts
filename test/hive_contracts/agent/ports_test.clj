(ns hive-contracts.agent.ports-test
  "Port law suites for IAgenticLoop and ISidechainTranscript, with a stub
   adapter injected, plus properties for the capability predicates."
  (:require [clojure.test :refer [deftest is]]
            [hive-contracts.agent.ports :as agent]
            [hive-schemas.port :refer [deftest-port-contract]]
            [hive-schemas.test :as hst]))

(def ^:private caps
  [:cap/transparent :cap/opaque :cap/hivemind :cap/streaming :cap/multi-turn
   :cap/cost-tracking :cap/transcript :cap/constraints :pre-tool-use :post-tool-use])

(def ^:private Caps
  "A declared hook set: a subset of the capability vocabulary."
  [:set {:gen/max 5} (into [:enum] caps)])

(defrecord StubLoop [hook-set]
  agent/IAgenticLoop
  (start! [_ _] {:session-id "stub-session"})
  (abort! [_] {:aborted? true})
  (session-state [_] :session/idle)
  (send-message! [_ _] {:sent? true})
  (collect-response! [_ _] {:timeout true})
  (cost [_] {:total-cost-usd 0.0 :turns 0 :tool-calls 0})
  (transcript [_] [{:role "user" :content "hi"}])
  (tool-results! [_ _] {:unsupported true})
  (hooks [_] hook-set)
  (constrain! [_ _] {:applied? true})

  agent/ISidechainTranscript
  (transcript-path [_] nil)
  (flush-transcript! [_] {:flushed? true :entries 0})
  (transcript-since [_ _] []))

;; The method shapes are the protocol docstrings, transcribed.
(deftest-port-contract stub-agentic-loop
  {:port/methods
   {agent/start!            {:in [:cat :map] :out [:map [:session-id :string]]}
    agent/abort!            {:in [:cat] :out [:map [:aborted? :boolean]]}
    agent/session-state     {:in [:cat]
                             :out [:enum :session/idle :session/running :session/done
                                   :session/errored :session/aborted]}
    agent/send-message!     {:in [:cat :string] :out [:map [:sent? :boolean]]}
    agent/collect-response! {:in [:cat [:map [:timeout-ms {:optional true} :int]]] :out :map}
    agent/cost              {:in [:cat]
                             :out [:map [:total-cost-usd number?] [:turns :int] [:tool-calls :int]]}
    agent/transcript        {:in [:cat]
                             :out [:vector [:map [:role :string] [:content :string]]]}
    agent/tool-results!     {:in [:cat [:vector :map]]
                             :out [:or [:map [:accepted? :boolean]] [:map [:unsupported [:= true]]]]}
    agent/hooks             {:in [:cat] :out [:set :keyword]}
    agent/constrain!        {:in [:cat [:map [:max-turns {:optional true} :int]]]
                             :out [:map [:applied? :boolean]]}}}
  (->StubLoop #{:cap/transparent}))

(deftest-port-contract stub-sidechain-transcript
  {:port/methods
   {agent/transcript-path   {:in [:cat] :out [:maybe :string]}
    agent/flush-transcript! {:in [:cat] :out [:map [:flushed? :boolean] [:entries :int]]}
    agent/transcript-since  {:in [:cat [:or [:map [:turn :int]] [:map [:timestamp :int]]]]
                             :out [:vector :map]}}}
  (->StubLoop #{}))

(defn- has-cap-on-stub [[hook-set cap]]
  (agent/has-capability? (->StubLoop hook-set) cap))

(hst/deftrifecta-from-schema has-capability-reads-the-hook-set
  has-cap-on-stub
  {:in  [:tuple Caps (into [:enum] caps)]
   :out :boolean
   :rel (fn [[hook-set cap] out] (= out (contains? hook-set cap)))
   ;; Mutation facet off: :out is a bare boolean, whose only mutant is
   ;; `not`, already killed by :rel over both generated arms.
   :mutation false})

(deftest non-loops-have-no-capabilities
  (doseq [x [nil {} "x" 42 :cap/opaque]]
    (is (false? (agent/agentic-loop? x)))
    (is (false? (agent/has-capability? x :cap/opaque)))
    (is (false? (agent/has-transcript? x)))))
