;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-contracts.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-contracts.ports
  "L0 — the first-party contract surface between hive components.

   Each protocol has a Noop implementation whose return value matches the
   degraded shape the corresponding provider already emits, so a consumer's
   existing failure branch handles an absent provider with no new call-site
   logic.

   Protocols are wrapped in `defonce`-guarded blocks: reloading this ns must
   not mint fresh protocol objects, which would orphan already-registered
   implementations.

   Contract: a READER never throws on absence — absence is a value. The one
   exception is a WRITER on a storage port (IDatalogStore's create/delete/
   connect/transact, ISchemaMigrator's migrate!): with no provider those
   throw ex-info carrying schema/Unavailable, because a write degraded to a
   value is a write silently lost."
  (:require [com.fulcrologic.guardrails.malli.core :as gr :refer [=>]]
            [hive-contracts.schema :as s]
            [malli.core :as m]))

;; =============================================================================
;; Protocols
;; =============================================================================

(defonce ^:private -protocols-defined
  (do
    (defprotocol ICodeIntel
      "Static analysis over a project tree."
      (resolve-lsp-data [this params]
        "params conforms to schema/LspParams.
         Returns schema/LspResult — never throws.")
      (protocol-implementation-graph [this var-defs]
        "Returns {:protocols [...] :impls [...] :edges [...]}, or nil."))

    (defprotocol ICompressor
      "Semantic source-text reduction."
      (aggressive-filter [this content lang]
        "Returns a reduced form of `content`. Returning `content` unchanged is
         a valid degraded response; returning nil is not."))

    (defprotocol IGraphAlgos
      "Graph computations over KG edge rows."
      (group-min-cut [this edges weight-fn source-group sink-group]
                     [this edges weight-fn source-group sink-group opts]
        "Returns schema/MinCutResult — {:ok ...} or {:err ...}."))

    (defprotocol IKondoTypes
      "Project-level type-config emission."
      (emit-types! [this project-root opts]
        "opts is a map (e.g. {:nses [...]}). Returns schema/EmitTypesResult."))

    ;; Guardrails pilot (GUARDRAILS-PROTOCOL-PILOT). With guardrails disabled
    ;; (the default: no -Dguardrails.enabled) this expands to exactly the plain
    ;; defprotocol it replaced. With it enabled, every call to get-memory-entry
    ;; is checked against the gspec, whichever provider implements it.
    (gr/>defprotocol IMemoryResolve
      "Memory-entry lookup by id."
      (get-memory-entry [::IMemoryResolve :string => s/MemoryEntry]
        "(get-memory-entry this id). Returns schema/MemoryEntry — the entry
         map, or nil on miss."))

    (defprotocol IMemoryAnchors
      "Memory entries anchored to code locations — file paths and qualified
       names — read and written in batches."
      (anchors-for [this query]
        "query conforms to schema/AnchorQuery.
         Returns schema/AnchorResult; a total miss is {:anchors {}}.
         Never throws.")
      (anchor-write! [this anchors]
        "anchors is a coll of schema/AnchorWrite.
         Returns schema/AnchorWriteResult. Never throws."))

    (defprotocol IStructural
      "Source-structure parsing and project-layout resolution.

       Every method answers nil when the structure cannot be produced;
       consumers already treat nil as 'unavailable, use the fallback'."
      (outline [this params]
        "params is {:file str} or {:source str}. Returns an outline map,
         {:error str}, or nil.")
      (ns-declaration [this params]
        "Returns the parsed ns form map, or nil.")
      (extract-form [this params]
        "Returns the matched form map, or nil.")
      (file-outline [this source]
        "Outline of a source STRING (no IO). Returns a map, or nil.")
      (discover-source-roots [this project-dir]
        "Returns a coll of existing source-root paths, or nil.")
      (guess-project-dir [this scope]
        "Returns a best-effort absolute project dir, or nil.")
      (parse-qn [this qn]
        "Returns [ns-part fn-part] or [ns-part fn-part dispatch], or nil.")
      (resolve-ns-to-file [this ns-part project-dir] [this ns-part project-dir roots]
        "Returns an existing file path for the namespace, or nil."))
    :defined))

(defonce ^:private -store-protocol-defined
  ;; Separate from -protocols-defined so adding the storage seam is purely
  ;; additive: the original block is byte-identical. Same defonce rule applies:
  ;; reloading must not mint a fresh protocol object.
  ;;
  ;; Three ports, not one: a provider may implement any subset, a consumer
  ;; depends only on the surfaces it uses, and the absent-provider policy
  ;; differs per surface (see the Noops below).
  (do
    (defprotocol IDatalogStore
      "Lifecycle, transactions and queries over a Datalog store.

       `cfg` is an opaque, provider-specific store descriptor; `conn` and the
       db value are opaque too. Consumers never name the engine behind them.

       Absence: readers (`store-exists?`, `db`, `q`, `pull`, `release!`)
       answer empty. Writers (`create-store!`, `delete-store!`, `connect`,
       `transact!`) THROW ex-info carrying schema/Unavailable — a write that
       pretends to succeed is data loss. `connect` counts as a writer: it is
       the only road to `transact!`, so opening nothing must be loud at the
       open, not later at a nil conn."
      (store-exists? [this cfg]
        "True when the store described by `cfg` exists.")
      (create-store! [this cfg]
        "Create the store described by `cfg`. Returns a provider value.")
      (delete-store! [this cfg]
        "DESTRUCTIVE. Delete the store described by `cfg`. Callers guard this
         behind explicit consent; the port does not.")
      (connect [this cfg]
        "Open `cfg`; returns an opaque, non-nil connection.")
      (release! [this conn]
        "Release `conn`. Returns nil.")
      (transact! [this conn tx-data]
        "Transact `tx-data` (a vector of entity maps and/or
         [:db/add e a v] / [:db/retract e a v]). Returns schema/TxReport:
         a map with at least :db-after.")
      (db [this conn]
        "The current immutable db value of `conn`.")
      (q [this query db-value inputs]
        "Run Datalog `query` against `db-value`. `inputs` is nil or a seq of
         the query's extra :in arguments, in order. A relation :find answers
         a collection of tuples.")
      (pull [this db-value pattern eid]
        "Pull `pattern` for `eid` (an entity id or a [attr value] lookup
         ref) from `db-value`."))

    (defprotocol ITemporalStore
      "Time travel over db values produced by an IDatalogStore.

       A pure reader surface: absence answers nil (\"no temporal view\"),
       never a silently current view — an as-of that answers the present is a
       lie a consumer cannot detect."
      (basis [this db-value]
        "The point in time `db-value` reflects, usable with `as-of`/`since`.")
      (history [this db-value]
        "A view holding every assertion and retraction. Query patterns over it
         may bind a 5th element, `?added`, a boolean.")
      (as-of [this db-value point]
        "The view as it was at `point` (a `basis` value or an instant).")
      (since [this db-value point]
        "The current view restricted to facts asserted after `point`."))

    (defprotocol ISchemaMigrator
      "Ordered, idempotent schema migration.

       A migration is schema/Migration — {:id keyword :tx-data vector}, data
       only. The engine's own migration format (datahike.norm files, tx-fns,
       checksums) stays provider-private: the provider reads these maps and
       records which ids it applied however its engine likes. Migrating to
       version N is passing the first N migrations.

       Absence: `applied-migrations` answers #{}; `migrate!` THROWS — an
       unschema'd store accepts writes that read back wrong."
      (migrate! [this conn migrations]
        "Apply, in the order given, every migration whose :id is not yet
         applied to `conn`. Returns schema/MigrateResult
         {:applied [id ...] :skipped [id ...]}.")
      (applied-migrations [this conn]
        "Set of migration ids already applied to `conn`."))
    :defined))

;; =============================================================================
;; Degraded envelope
;; =============================================================================

(defn unavailable
  "Construct a schema/Unavailable envelope for `port`."
  [port]
  {:error   :contracts/provider-unavailable
   :port    port
   :message (str "No provider registered for " (name port)
                 "; running degraded.")})

;; =============================================================================
;; Noop implementations
;; =============================================================================

(defrecord NoopCodeIntel []
  ICodeIntel
  (resolve-lsp-data [_ _params] (unavailable :ICodeIntel))
  (protocol-implementation-graph [_ _var-defs] nil))

(defrecord NoopCompressor []
  ICompressor
  ;; Identity, not "" — an empty string reads to consumers as "compressed to
  ;; nothing" rather than "not compressed".
  (aggressive-filter [_ content _lang] content))

(defrecord NoopGraphAlgos []
  IGraphAlgos
  (group-min-cut [this edges weight-fn source-group sink-group]
    (group-min-cut this edges weight-fn source-group sink-group nil))
  (group-min-cut [_ _edges _weight-fn _source-group _sink-group _opts]
    {:err (unavailable :IGraphAlgos)}))

(defrecord NoopKondoTypes []
  IKondoTypes
  (emit-types! [_ _project-root _opts]
    {:status :noop :path nil :ns-count 0 :fn-count 0}))

(defrecord NoopMemoryResolve []
  IMemoryResolve
  (get-memory-entry [_ _id] nil))

(defrecord NoopMemoryAnchors []
  IMemoryAnchors
  ;; Additively neutral, not an Unavailable envelope: these results are folded
  ;; into caller payloads.
  (anchors-for [_ _query] {:anchors {}})
  (anchor-write! [_ _anchors] {:written 0 :skipped 0}))

(defrecord NoopStructural []
  IStructural
  (outline [_ _params] nil)
  (ns-declaration [_ _params] nil)
  (extract-form [_ _params] nil)
  (file-outline [_ _source] nil)
  (discover-source-roots [_ _project-dir] nil)
  (guess-project-dir [_ _scope] nil)
  (parse-qn [_ _qn] nil)
  (resolve-ns-to-file [_ _ns-part _project-dir] nil)
  (resolve-ns-to-file [_ _ns-part _project-dir _roots] nil))

(defn refuse-unprovided!
  "Throw ex-info whose data is the schema/Unavailable envelope for `port`,
   plus `:op`. The absent-provider answer for a WRITER, where degrading to a
   value would let the caller carry on as if the write had happened."
  [port op]
  (let [env (unavailable port)]
    (throw (ex-info (str (:message env) " Refusing " (name op) ".")
                    (assoc env :op op)))))

(defrecord NoopDatalogStore []
  IDatalogStore
  ;; Readers answer empty, which a consumer's existing miss branch handles.
  ;; Writers refuse loudly: a silently dropped write is data loss.
  (store-exists? [_ _cfg] false)
  (create-store! [_ _cfg] (refuse-unprovided! :IDatalogStore :create-store!))
  (delete-store! [_ _cfg] (refuse-unprovided! :IDatalogStore :delete-store!))
  (connect [_ _cfg] (refuse-unprovided! :IDatalogStore :connect))
  (release! [_ _conn] nil)
  (transact! [_ _conn _tx-data] (refuse-unprovided! :IDatalogStore :transact!))
  (db [_ _conn] nil)
  (q [_ _query _db-value _inputs] [])
  (pull [_ _db-value _pattern _eid] nil))

(defrecord NoopTemporalStore []
  ITemporalStore
  (basis [_ _db-value] nil)
  (history [_ _db-value] nil)
  (as-of [_ _db-value _point] nil)
  (since [_ _db-value _point] nil))

(defrecord NoopSchemaMigrator []
  ISchemaMigrator
  (migrate! [_ _conn _migrations] (refuse-unprovided! :ISchemaMigrator :migrate!))
  (applied-migrations [_ _conn] #{}))

(def noops
  "Port key -> Noop instance. The registry's fallback table."
  {:ICodeIntel      (->NoopCodeIntel)
   :ICompressor     (->NoopCompressor)
   :IGraphAlgos     (->NoopGraphAlgos)
   :IKondoTypes     (->NoopKondoTypes)
   :IMemoryResolve  (->NoopMemoryResolve)
   :IMemoryAnchors  (->NoopMemoryAnchors)
   :IStructural     (->NoopStructural)
   :IDatalogStore   (->NoopDatalogStore)
   :ITemporalStore  (->NoopTemporalStore)
   :ISchemaMigrator (->NoopSchemaMigrator)})

(def port->protocol
  "Port key -> the protocol an implementation must satisfy."
  {:ICodeIntel      ICodeIntel
   :ICompressor     ICompressor
   :IGraphAlgos     IGraphAlgos
   :IKondoTypes     IKondoTypes
   :IMemoryResolve  IMemoryResolve
   :IMemoryAnchors  IMemoryAnchors
   :IStructural     IStructural
   :IDatalogStore   IDatalogStore
   :ITemporalStore  ITemporalStore
   :ISchemaMigrator ISchemaMigrator})

(defn noop?
  "True when `impl` is this library's degraded default for any port."
  [impl]
  (contains? (set (vals noops)) impl))

;; =============================================================================
;; Function contracts
;; =============================================================================

(def PortKey
  "Closed vocabulary of port keys — exactly the keys of `port->protocol`."
  (into [:enum] (sort (keys port->protocol))))

;; `refuse-unprovided!` never returns normally; :nil is its declared output
;; because a normal return would itself violate the writer contract.
(m/=> unavailable        [:=> [:cat :keyword] s/Unavailable])
(m/=> refuse-unprovided! [:=> [:cat :keyword :keyword] :nil])
(m/=> noop?              [:=> [:cat :any] :boolean])
