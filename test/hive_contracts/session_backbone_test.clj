(ns hive-contracts.session-backbone-test
  "Session state decides whether a caller keeps waiting on a loop, and the
   backbone fallback decides whether headless operation degrades or crashes."
  (:require [clojure.set]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-contracts.agent.session-state :as ss]
            [hive-contracts.event-backbone :as backbone]))

(use-fixtures :each (fn [f] (backbone/clear-backbone!) (f) (backbone/clear-backbone!)))

;; =============================================================================
;; Session state
;; =============================================================================

(deftest every-declared-variant-is-valid-test
  (is (= #{:session/idle :session/running :session/done
           :session/errored :session/aborted}
         (set ss/all-states)))
  (is (every? ss/valid-state? ss/all-states))
  (is (false? (ss/valid-state? :session/bogus))))

(deftest active-and-terminal-partition-the-states-test
  (testing "every state is exactly one of active or terminal"
    (is (empty? (clojure.set/intersection ss/active-states ss/terminal-states)))
    (is (= (set ss/all-states)
           (clojure.set/union ss/active-states ss/terminal-states)))))

(deftest keyword-round-trip-test
  (doseq [k ss/all-states]
    (is (= k (ss/to-keyword (ss/from-keyword k)))
        (str "round trip failed for " k))))

(deftest from-keyword-accepts-strings-test
  (is (= :session/idle (ss/to-keyword (ss/from-keyword "session/idle")))))

(deftest from-keyword-rejects-anything-else-test
  (is (nil? (ss/from-keyword :session/bogus)))
  (is (nil? (ss/from-keyword 42)))
  (is (nil? (ss/from-keyword nil))))

(deftest predicates-agree-with-the-variant-sets-test
  (is (true? (ss/active? (ss/from-keyword :session/running))))
  (is (false? (ss/terminal? (ss/from-keyword :session/running))))
  (is (true? (ss/terminal? (ss/from-keyword :session/aborted))))
  (is (false? (ss/active? (ss/from-keyword :session/done)))))

;; =============================================================================
;; Event backbone
;; =============================================================================

(defrecord FakeBackbone [published]
  backbone/IEventBackbone
  (backbone-id [_] :fake)
  (connected? [_] true)
  (publish! [_ subject payload] (swap! published conj [subject payload]) nil)
  (subscribe! [_ _ _] ::handle)
  (unsubscribe! [_ _] nil))

(deftest an-uninstalled-backbone-degrades-to-noop-test
  (testing "headless is a mode, not a failure"
    (is (false? (backbone/backbone-set?)))
    (let [b (backbone/get-backbone)]
      (is (= :noop (backbone/backbone-id b)))
      (is (false? (backbone/connected? b)))
      (is (nil? (backbone/publish! b "s" {:a 1})) "publishing is a silent no-op")
      (is (nil? (backbone/subscribe! b "s" identity))))))

(deftest installing-a-backbone-makes-it-active-test
  (let [pub (atom [])]
    (backbone/set-backbone! (->FakeBackbone pub))
    (is (true? (backbone/backbone-set?)))
    (is (= :fake (backbone/backbone-id (backbone/get-backbone))))
    (backbone/publish! (backbone/get-backbone) "subj" {:a 1})
    (is (= [["subj" {:a 1}]] @pub))))

(deftest a-non-backbone-is-rejected-test
  (is (thrown? AssertionError (backbone/set-backbone! {:not "a backbone"})))
  (is (false? (backbone/backbone-set?))))

(deftest clearing-returns-to-the-noop-fallback-test
  (backbone/set-backbone! (->FakeBackbone (atom [])))
  (backbone/clear-backbone!)
  (is (false? (backbone/backbone-set?)))
  (is (= :noop (backbone/backbone-id (backbone/get-backbone)))))

(deftest watches-fire-on-transition-and-stop-after-removal-test
  (let [seen (atom [])
        b1 (->FakeBackbone (atom []))
        b2 (->FakeBackbone (atom []))]
    (backbone/add-backbone-watch! ::k (fn [old new] (swap! seen conj [(some? old) (some? new)])))
    (backbone/set-backbone! b1)
    (backbone/set-backbone! b2)
    (backbone/remove-backbone-watch! ::k)
    (backbone/set-backbone! b1)
    (is (= [[false true] [true true]] @seen))))
