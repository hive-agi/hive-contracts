(ns hive-contracts.event-backbone
  "The event pub/sub port, so domain code never names a messaging system.

   The active-backbone slot falls back to a no-op implementation when none
   is installed, which is what makes headless operation a first-class mode
   rather than a failure case."
  (:require [malli.core :as m]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defonce ^:private -ieventbackbone-defined? (atom false))

(when (compare-and-set! -ieventbackbone-defined? false true)
  (defprotocol IEventBackbone
    "A publish/subscribe backend."

    (backbone-id [this]
      "The keyword identifying this backend, e.g. :nats, :noop, :redis.")

    (connected? [this]
      "True iff the backbone is reachable and operational.")

    (publish! [this subject payload]
      "Publish PAYLOAD, a map, to SUBJECT. Serialisation is the backend's
       responsibility. A no-op when disconnected. Returns nil.")

    (subscribe! [this subject handler-fn]
      "Subscribe to SUBJECT. HANDLER-FN receives a deserialised map. Returns
       an opaque subscription handle, or nil when disconnected.")

    (unsubscribe! [this subject]
      "Unsubscribe from SUBJECT. Safe when not subscribed.")))

(defrecord NoopBackbone []
  IEventBackbone
  (backbone-id [_] :noop)
  (connected? [_] false)
  (publish! [_ _subject _payload] nil)
  (subscribe! [_ _subject _handler-fn] nil)
  (unsubscribe! [_ _subject] nil))

(defonce ^:private active (atom nil))

(defn set-backbone!
  "Install BACKBONE as the active backbone. Returns BACKBONE. Throws when it
   does not satisfy IEventBackbone."
  [backbone]
  (assert (satisfies? IEventBackbone backbone))
  (reset! active backbone)
  backbone)

(defn get-backbone
  "The active backbone, or a NoopBackbone when none is installed."
  []
  (or @active (->NoopBackbone)))

(defn backbone-set?
  "True iff a backbone is explicitly installed. The no-op fallback does not
   count."
  []
  (some? @active))

(defn clear-backbone!
  "Remove the active backbone. Returns nil."
  []
  (reset! active nil)
  nil)

(defn add-backbone-watch!
  "Run (f old new) when the active backbone changes."
  [key f]
  (add-watch active key (fn [_ _ old new] (f old new)))
  nil)

(defn remove-backbone-watch!
  "Remove the watch registered under KEY. Safe when absent."
  [key]
  (remove-watch active key)
  nil)

;;; Function contracts — a Backbone is any IEventBackbone implementation; the
;;; slot is process state, so the setters answer nil / the installed value.

(def Backbone
  "A value satisfying IEventBackbone."
  [:fn {:error/message "does not satisfy IEventBackbone"}
   #(satisfies? IEventBackbone %)])

(m/=> set-backbone!          [:=> [:cat Backbone] Backbone])
(m/=> get-backbone           [:=> :cat Backbone])
(m/=> backbone-set?          [:=> :cat :boolean])
(m/=> clear-backbone!        [:=> :cat :nil])
(m/=> add-backbone-watch!    [:=> [:cat :any ifn?] :nil])
(m/=> remove-backbone-watch! [:=> [:cat :any] :nil])
