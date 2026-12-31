(ns hive-contracts.event-backbone-test
  "Port law suite for IEventBackbone over two adapters (the shipped Noop and a
   recording stub), and a golden over the active-slot lifecycle."
  (:require [clojure.test :refer [use-fixtures]]
            [hive-contracts.event-backbone :as backbone]
            [hive-schemas.port :refer [deftest-port-contract]]
            [hive-test.golden :refer [deftest-golden]]))

(use-fixtures :each (fn [f] (backbone/clear-backbone!) (f) (backbone/clear-backbone!)))

(defrecord RecordingBackbone [published]
  backbone/IEventBackbone
  (backbone-id [_] :recording)
  (connected? [_] true)
  (publish! [_ subject payload] (swap! published conj [subject payload]) nil)
  (subscribe! [_ subject _] {:subscription subject})
  (unsubscribe! [_ _] nil))

(def ^:private Subject [:string {:min 1 :gen/elements ["a.b" "events" "hive.wave"]}])

(deftest-port-contract noop-backbone
  {:port/methods
   {backbone/backbone-id  {:in [:cat] :out [:= :noop]}
    backbone/connected?   {:in [:cat] :out [:= false]}
    backbone/publish!     {:in [:cat Subject :map] :out :nil}
    backbone/subscribe!   {:in [:cat Subject ifn?] :out :nil}
    backbone/unsubscribe! {:in [:cat Subject] :out :nil}}}
  (backbone/->NoopBackbone))

(deftest-port-contract recording-backbone
  {:port/methods
   {backbone/backbone-id  {:in [:cat] :out :keyword}
    backbone/connected?   {:in [:cat] :out :boolean}
    backbone/publish!     {:in [:cat Subject :map] :out :nil}
    backbone/subscribe!   {:in [:cat Subject ifn?] :out :some}
    backbone/unsubscribe! {:in [:cat Subject] :out :nil}}}
  (->RecordingBackbone (atom [])))

(deftest-golden active-slot-lifecycle "test/golden/event-backbone/lifecycle.edn"
  (let [seen (atom [])
        step (fn [label]
               {:step label
                :set? (backbone/backbone-set?)
                :id   (backbone/backbone-id (backbone/get-backbone))})]
    (backbone/add-backbone-watch! ::golden (fn [old new] (swap! seen conj [(some? old) (some? new)])))
    (let [before (step :empty)
          _      (backbone/set-backbone! (->RecordingBackbone (atom [])))
          during (step :installed)
          _      (backbone/clear-backbone!)
          after  (step :cleared)]
      (backbone/remove-backbone-watch! ::golden)
      {:steps [before during after] :watch @seen})))
