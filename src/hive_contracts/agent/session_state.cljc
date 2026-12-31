(ns hive-contracts.agent.session-state
  "The session lifecycle states an agentic loop reports, as an ADT.

   `hive-contracts.agent.ports/session-state` returns one of these variants."
  (:require [hive-dsl.adt :refer [defadt adt-variant]]
            [malli.core :as m]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defadt AgentSessionState
  "Session lifecycle states for an agentic loop.
   :session/idle     — created but not started
   :session/running  — actively processing turns
   :session/done     — completed successfully
   :session/errored  — terminated with an error
   :session/aborted  — manually aborted"
  :session/idle
  :session/running
  :session/done
  :session/errored
  :session/aborted)

(def all-states
  "Every AgentSessionState variant keyword."
  (:variants AgentSessionState))

(def terminal-states
  "Variants after which the loop is no longer active."
  #{:session/done :session/errored :session/aborted})

(def active-states
  "Variants in which the loop may still be processing."
  #{:session/idle :session/running})

(defn valid-state?
  "True iff K is a variant keyword of AgentSessionState."
  [k]
  (contains? all-states k))

(defn from-keyword
  "K, a keyword or string, as an AgentSessionState value. Nil when K is not
   a valid variant."
  [k]
  (let [kw (cond
             (keyword? k) k
             (string? k) (keyword k)
             :else nil)]
    (when kw (->agent-session-state kw))))

(defn to-keyword
  "SS's variant keyword — the inverse of `from-keyword`."
  [ss]
  (adt-variant ss))

(defn terminal?
  "True iff SS is a terminal state."
  [ss]
  (contains? terminal-states (adt-variant ss)))

(defn active?
  "True iff SS is an active state."
  [ss]
  (contains? active-states (adt-variant ss)))

;;; Function contracts — StateKw is the closed variant vocabulary; a
;;; SessionState is the hive-dsl ADT value `from-keyword` constructs.

(def StateKw
  "Closed vocabulary of AgentSessionState variant keywords."
  (into [:enum] (sort all-states)))

(def SessionState
  "An AgentSessionState ADT value, as `from-keyword` returns it."
  [:map
   [:adt/type [:= :AgentSessionState]]
   [:adt/variant StateKw]])

(m/=> valid-state? [:=> [:cat :any] :boolean])
(m/=> from-keyword [:=> [:cat :any] [:maybe SessionState]])
(m/=> to-keyword   [:=> [:cat SessionState] StateKw])
(m/=> terminal?    [:=> [:cat [:maybe SessionState]] :boolean])
(m/=> active?      [:=> [:cat [:maybe SessionState]] :boolean])

;;; The defadt-generated constructors. `agent-session-state` is PARTIAL — an
;;; unknown variant throws ex-info, so its input is the closed StateKw (the
;;; 2-arity merges a data map over the variant envelope); `->agent-session-
;;; state` is its total, nil-on-miss coercion.
(m/=> agent-session-state
  [:function
   [:=> [:cat StateKw] SessionState]
   [:=> [:cat StateKw [:maybe :map]] SessionState]])
(m/=> agent-session-state?  [:=> [:cat :any] :boolean])
(m/=> ->agent-session-state [:=> [:cat :any] [:maybe SessionState]])
