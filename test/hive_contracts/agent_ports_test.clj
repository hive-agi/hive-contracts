(ns hive-contracts.agent-ports-test
  "These contracts decide which loop a host will drive, so a capability
   predicate that answers wrongly silently routes work to a loop that cannot
   do it."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-contracts.agent.ports :as agent]))

;; =============================================================================
;; Doubles
;; =============================================================================

(defrecord StubLoop [caps]
  agent/IAgenticLoop
  (start! [_ _] {:session-id "s1"})
  (abort! [_] {:aborted? true})
  (session-state [_] :session/idle)
  (send-message! [_ _] {:sent? true})
  (collect-response! [_ _] {:result "ok"})
  (cost [_] {:total-cost-usd 0.0 :turns 0})
  (transcript [_] [])
  (tool-results! [_ _] {:accepted? true})
  (hooks [_] caps)
  (constrain! [_ _] {:applied? true}))

(defrecord RecordingLoop [caps]
  agent/IAgenticLoop
  (start! [_ _] {:session-id "s2"})
  (abort! [_] {:aborted? true})
  (session-state [_] :session/idle)
  (send-message! [_ _] {:sent? true})
  (collect-response! [_ _] {:result "ok"})
  (cost [_] {:total-cost-usd 0.0 :turns 0})
  (transcript [_] [])
  (tool-results! [_ _] {:accepted? true})
  (hooks [_] caps)
  (constrain! [_ _] {:applied? true})

  agent/ISidechainTranscript
  (transcript-path [_] "/tmp/t.jsonl")
  (flush-transcript! [_] {:flushed? true :entries 0})
  (transcript-since [_ _] []))

;; =============================================================================
;; Agentic loop predicates
;; =============================================================================

(deftest agentic-loop-recognises-only-implementations-test
  (is (true? (agent/agentic-loop? (->StubLoop #{}))))
  (is (false? (agent/agentic-loop? {:not "a loop"})))
  (is (false? (agent/agentic-loop? nil))))

(deftest capability-predicates-read-the-declared-hooks-test
  (let [transparent (->StubLoop #{:cap/transparent :cap/multi-turn})
        opaque (->StubLoop #{:cap/opaque})
        hive (->StubLoop #{:cap/opaque :cap/hivemind})]
    (is (true? (agent/transparent? transparent)))
    (is (false? (agent/opaque? transparent)))
    (is (true? (agent/opaque? opaque)))
    (is (false? (agent/hivemind? opaque)))
    (is (true? (agent/hivemind? hive)))))

(deftest a-non-loop-has-no-capabilities-test
  (testing "the predicates must not throw on something that is not a loop"
    (is (false? (agent/transparent? {})))
    (is (false? (agent/opaque? nil)))
    (is (false? (agent/hivemind? "x")))))

(deftest transcript-support-is-a-separate-protocol-test
  (is (false? (agent/has-transcript? (->StubLoop #{:cap/transparent})))
      "declaring :cap/transcript is not the same as implementing the protocol")
  (is (true? (agent/has-transcript? (->RecordingLoop #{}))))
  (is (= "/tmp/t.jsonl" (agent/transcript-path (->RecordingLoop #{})))))
