(ns hive-contracts.agent.ports
  "Contracts for in-process agentic loops and their sidechain transcripts.

   Reload-safety: `defprotocol` is not idempotent, so each declaration is
   guarded — re-evaluating this namespace will not orphan existing
   implementations."
  (:require [malli.core :as m]))

(defonce ^:private -iagenticloop-defined? (atom false))

(when (compare-and-set! -iagenticloop-defined? false true)
  (defprotocol IAgenticLoop
    "A multi-turn LLM interaction with tool execution: async start/abort,
     result collection, cost tracking, transcript access, and mid-session
     constraint and message injection."

    (start! [this start-config]
      "Start the loop, merging START-CONFIG over the construction config.
       Returns {:session-id str}. Moves session-state :session/idle ->
       :session/running.")

    (abort! [this]
      "Abort the running loop gracefully. Returns {:aborted? boolean}.
       Moves session-state to :session/aborted.")

    (session-state [this]
      "The current session state, one of :session/idle, :session/running,
       :session/done, :session/errored, :session/aborted.")

    (send-message! [this message]
      "Queue MESSAGE for the next turn boundary. Returns {:sent? boolean}.")

    (collect-response! [this opts]
      "Block until the loop completes or OPTS {:timeout-ms long} elapses.
       Returns the result map, or {:timeout true}.")

    (cost [this]
      "Cost tracking as {:total-cost-usd double :turns int :tool-calls int}.
       :tool-calls is the number of tool calls the LLM has requested so far,
       summed over every response of the session.")

    (transcript [this]
      "The full message transcript as a vector of {:role str :content str}.")

    (tool-results! [this results]
      "Inject external tool RESULTS. Transparent loops append them to the
       transcript; opaque loops forward them to the runtime. Returns
       {:accepted? boolean} or {:unsupported true}.")

    (hooks [this]
      "The set of capability keywords this loop supports. One of
       :cap/transparent or :cap/opaque is required; :pre-tool-use,
       :post-tool-use, :cap/streaming, :cap/multi-turn, :cap/cost-tracking,
       :cap/transcript, :cap/constraints and :cap/hivemind are optional.")

    (constrain! [this new-constraints]
      "Apply NEW-CONSTRAINTS {:max-turns int :max-cost-usd double} to the
       running loop. Returns {:applied? boolean}.")))

(defonce ^:private -isidechaintranscript-defined? (atom false))

(when (compare-and-set! -isidechaintranscript-defined? false true)
  (defprotocol ISidechainTranscript
    "Persistent per-session transcript recording, enabling replay, debugging
     and fork-from-transcript."

    (transcript-path [this]
      "The filesystem path of this session's JSONL transcript, or nil when
       it is not persisted.")

    (flush-transcript! [this]
      "Force-flush buffered entries to disk. Returns
       {:flushed? boolean :entries int}.")

    (transcript-since [this cursor]
      "Transcript entries after CURSOR, which is {:turn int} or
       {:timestamp long}. Returns a vector of message maps.")))

(defn agentic-loop?
  "True iff X satisfies IAgenticLoop."
  [x]
  (satisfies? IAgenticLoop x))

(defn has-capability?
  "True iff X is an agentic loop declaring CAP among its hooks."
  [x cap]
  (and (agentic-loop? x) (contains? (hooks x) cap)))

(defn transparent?
  "True iff X's tool calls are visible to the host."
  [x]
  (has-capability? x :cap/transparent))

(defn opaque?
  "True iff X's tool calls are hidden behind the provider API."
  [x]
  (has-capability? x :cap/opaque))

(defn hivemind?
  "True iff X runs in hivemind mode."
  [x]
  (has-capability? x :cap/hivemind))

(defn has-transcript?
  "True iff X satisfies ISidechainTranscript."
  [x]
  (satisfies? ISidechainTranscript x))

;;; Function contracts — the capability predicates are TOTAL over :any: a
;;; non-loop answers false rather than throwing, which is what lets a host
;;; probe an arbitrary value. `cap` is a capability keyword (see `hooks`).

(m/=> agentic-loop?   [:=> [:cat :any] :boolean])
(m/=> has-capability? [:=> [:cat :any :keyword] :boolean])
(m/=> transparent?    [:=> [:cat :any] :boolean])
(m/=> opaque?         [:=> [:cat :any] :boolean])
(m/=> hivemind?       [:=> [:cat :any] :boolean])
(m/=> has-transcript? [:=> [:cat :any] :boolean])
