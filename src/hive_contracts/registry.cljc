;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-contracts.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-contracts.registry
  "L1 — the DIP swap point, plus a facade over the registered providers.

   A provider registers itself with `register!`; consumers call the facade fns
   and never name a provider namespace. With nothing registered every facade
   fn answers from `ports/noops`, so a consumer loads and runs with no provider
   on the classpath.

   Facade arities mirror the provider fns they front, so adopting the seam is a
   require swap at the call site rather than a rewrite."
  (:require [hive-contracts.ports :as p]
            [hive-spi.log.ports :as log]
            [hive-contracts.schema :as s]
            [malli.core :as m]))

;; =============================================================================
;; Registry
;; =============================================================================

(defonce ^:private -providers (atom {}))

(defonce ^:private -warned (atom #{}))

(defn register!
  "Install `impl` as the provider for `port`. Returns `impl`.
   Throws when `impl` does not satisfy the port's protocol — a wiring error
   must fail loudly at startup, unlike a missing provider which degrades."
  [port impl]
  (if-let [proto (get p/port->protocol port)]
    (if (satisfies? proto impl)
      (do (swap! -providers assoc port impl)
          (swap! -warned disj port)
          impl)
      (throw (ex-info "impl does not satisfy the port protocol"
                      {:port port :impl (type impl)})))
    (throw (ex-info "unknown port" {:port port :known (keys p/port->protocol)}))))

(defn unregister!
  "Drop the provider for `port`, reverting it to the Noop default."
  [port]
  (swap! -providers dissoc port)
  nil)

(defn reset-providers!
  "Drop every provider. Test-support."
  []
  (reset! -providers {})
  (reset! -warned #{})
  nil)

(defn registered?
  "True when a non-Noop provider is installed for `port`."
  [port]
  (contains? @-providers port))

(defn provider
  "The active provider for `port` — a registered impl, else the Noop default.
   Warns once per port on first degraded use."
  [port]
  (or (get @-providers port)
      (do (when-not (contains? @-warned port)
            (swap! -warned conj port)
            (log/warn "hive-contracts: no provider for" port "— running degraded"))
          (get p/noops port))))

;; =============================================================================
;; Facade
;; =============================================================================

(defn resolve-lsp-data
  "See ports/ICodeIntel."
  [params]
  (p/resolve-lsp-data (provider :ICodeIntel) params))

(defn aggressive-filter
  "See ports/ICompressor."
  [content lang]
  (p/aggressive-filter (provider :ICompressor) content lang))

(defn group-min-cut
  "See ports/IGraphAlgos."
  ([edges weight-fn source-group sink-group]
   (group-min-cut edges weight-fn source-group sink-group nil))
  ([edges weight-fn source-group sink-group opts]
   (p/group-min-cut (provider :IGraphAlgos)
                    edges weight-fn source-group sink-group opts)))

(defn emit-types!
  "See ports/IKondoTypes. Kwargs mirror the provider fn."
  [project-root & {:as opts}]
  (p/emit-types! (provider :IKondoTypes) project-root (or opts {})))

(defn get-memory-entry
  "See ports/IMemoryResolve."
  [id]
  (p/get-memory-entry (provider :IMemoryResolve) id))

(defn anchors-for
  "See ports/IMemoryAnchors."
  [query]
  (p/anchors-for (provider :IMemoryAnchors) query))

(defn anchor-write!
  "See ports/IMemoryAnchors."
  [anchors]
  (p/anchor-write! (provider :IMemoryAnchors) anchors))

(defn protocol-implementation-graph
  "See ports/ICodeIntel."
  [var-defs]
  (p/protocol-implementation-graph (provider :ICodeIntel) var-defs))

;; --- IStructural ------------------------------------------------------------

(defn outline
  "See ports/IStructural."
  [params]
  (p/outline (provider :IStructural) params))

(defn ns-declaration
  "See ports/IStructural."
  [params]
  (p/ns-declaration (provider :IStructural) params))

(defn extract-form
  "See ports/IStructural."
  [params]
  (p/extract-form (provider :IStructural) params))

(defn file-outline
  "See ports/IStructural."
  [source]
  (p/file-outline (provider :IStructural) source))

(defn discover-source-roots
  "See ports/IStructural."
  [project-dir]
  (p/discover-source-roots (provider :IStructural) project-dir))

(defn guess-project-dir
  "See ports/IStructural."
  [scope]
  (p/guess-project-dir (provider :IStructural) scope))

(defn parse-qn
  "See ports/IStructural."
  [qn]
  (p/parse-qn (provider :IStructural) qn))

(defn resolve-ns-to-file
  "See ports/IStructural."
  ([ns-part project-dir]
   (p/resolve-ns-to-file (provider :IStructural) ns-part project-dir))
  ([ns-part project-dir roots]
   (p/resolve-ns-to-file (provider :IStructural) ns-part project-dir roots)))

;; --- IDatalogStore ----------------------------------------------------------

(defn store-exists?
  "See ports/IDatalogStore."
  [cfg]
  (p/store-exists? (provider :IDatalogStore) cfg))

(defn create-store!
  "See ports/IDatalogStore."
  [cfg]
  (p/create-store! (provider :IDatalogStore) cfg))

(defn delete-store!
  "See ports/IDatalogStore. DESTRUCTIVE; the caller owns the consent guard."
  [cfg]
  (p/delete-store! (provider :IDatalogStore) cfg))

(defn connect
  "See ports/IDatalogStore."
  [cfg]
  (p/connect (provider :IDatalogStore) cfg))

(defn release!
  "See ports/IDatalogStore."
  [conn]
  (p/release! (provider :IDatalogStore) conn))

(defn transact!
  "See ports/IDatalogStore."
  [conn tx-data]
  (p/transact! (provider :IDatalogStore) conn tx-data))

(defn db
  "See ports/IDatalogStore."
  [conn]
  (p/db (provider :IDatalogStore) conn))

(defn q
  "See ports/IDatalogStore. Variadic like datahike.api/q: extra args are the
   query's :in inputs after the db."
  [query db-value & inputs]
  (p/q (provider :IDatalogStore) query db-value (seq inputs)))

(defn pull
  "See ports/IDatalogStore."
  [db-value pattern eid]
  (p/pull (provider :IDatalogStore) db-value pattern eid))

;; --- ITemporalStore ---------------------------------------------------------

(defn basis
  "See ports/ITemporalStore."
  [db-value]
  (p/basis (provider :ITemporalStore) db-value))

(defn history
  "See ports/ITemporalStore."
  [db-value]
  (p/history (provider :ITemporalStore) db-value))

(defn as-of
  "See ports/ITemporalStore."
  [db-value point]
  (p/as-of (provider :ITemporalStore) db-value point))

(defn since
  "See ports/ITemporalStore."
  [db-value point]
  (p/since (provider :ITemporalStore) db-value point))

;; --- ISchemaMigrator --------------------------------------------------------

(defn migrate!
  "See ports/ISchemaMigrator. `migrations` is a seq of schema/Migration in
   application order; pass the first N to migrate to version N."
  [conn migrations]
  (p/migrate! (provider :ISchemaMigrator) conn migrations))

(defn applied-migrations
  "See ports/ISchemaMigrator."
  [conn]
  (p/applied-migrations (provider :ISchemaMigrator) conn))

;; =============================================================================
;; Function contracts
;; -----------------------------------------------------------------------------
;; Payload shapes come from hive-contracts.schema. Store descriptors (`cfg`),
;; connections and db values are OPAQUE by design (see ports/IDatalogStore):
;; a consumer never names the engine behind them, so their slots are typed
;; :some (must exist) or :any (an absent provider answers nil) rather than
;; with an engine-specific shape.
;; =============================================================================

(def ^:private Coll
  "A finite collection of anything — a group, a root list, a node set."
  [:or [:sequential :any] [:set :any]])

(def ^:private NsName
  "A namespace name as a string or symbol."
  [:or :string :symbol])

(def ^:private ProviderImpl
  "A value satisfying at least one port protocol (a provider or a Noop)."
  [:fn {:error/message "satisfies no port protocol"}
   (fn [x] (boolean (some #(satisfies? % x) (vals p/port->protocol))))])

(def ^:private ProtocolGraph
  [:maybe [:map
           [:protocols [:sequential :any]]
           [:impls [:sequential :any]]
           [:edges [:sequential :any]]]])

(def ^:private OutlineParams
  [:or [:map [:file :string]] [:map [:source :string]]])

(def ^:private QnParts
  [:maybe [:or
           [:tuple [:maybe :string] [:maybe :string]]
           [:tuple [:maybe :string] [:maybe :string] :any]]])

(def ^:private TxData
  "Entity maps and/or [:db/add e a v] / [:db/retract e a v] vectors."
  [:sequential [:or :map vector?]])

(def ^:private Eid
  "An entity id, a lookup ref [attr value], or an ident keyword."
  [:or :int [:tuple :keyword :any] :keyword])

(def ^:private KwArgs
  "Trailing kwargs, as `& {:as opts}` accepts them (pairs or one map)."
  [:alt [:* [:cat :keyword :any]] [:cat [:maybe :map]]])

(m/=> register!         [:=> [:cat :keyword ProviderImpl] ProviderImpl])
(m/=> unregister!       [:=> [:cat :keyword] :nil])
(m/=> reset-providers!  [:=> :cat :nil])
(m/=> registered?       [:=> [:cat :keyword] :boolean])
(m/=> provider          [:=> [:cat :keyword] [:maybe ProviderImpl]])

(m/=> resolve-lsp-data  [:=> [:cat s/LspParams] s/LspResult])
(m/=> aggressive-filter [:=> [:cat s/SourceText [:or s/Lang :string]] s/SourceText])
(m/=> group-min-cut
  [:function
   [:=> [:cat Coll ifn? Coll Coll] s/MinCutResult]
   [:=> [:cat Coll ifn? Coll Coll [:maybe :map]] s/MinCutResult]])
(m/=> emit-types!       [:=> [:cat :string KwArgs] s/EmitTypesResult])
(m/=> get-memory-entry  [:=> [:cat :string] s/MemoryEntry])
(m/=> anchors-for       [:=> [:cat s/AnchorQuery] s/AnchorResult])
(m/=> anchor-write!     [:=> [:cat [:sequential s/AnchorWrite]] s/AnchorWriteResult])
(m/=> protocol-implementation-graph [:=> [:cat [:maybe Coll]] ProtocolGraph])

(m/=> outline               [:=> [:cat OutlineParams] [:maybe :map]])
(m/=> ns-declaration        [:=> [:cat :map] [:maybe :map]])
(m/=> extract-form          [:=> [:cat :map] [:maybe :map]])
(m/=> file-outline          [:=> [:cat :string] [:maybe :map]])
(m/=> discover-source-roots [:=> [:cat :string] [:maybe [:or [:sequential :string] [:set :string]]]])
(m/=> guess-project-dir     [:=> [:cat :any] [:maybe :string]])
(m/=> parse-qn              [:=> [:cat NsName] QnParts])
;; dir/roots pass through to the provider untouched; a nil dir is a lawful
;; input (relative resolution) the facade must not refuse under instrumentation.
(m/=> resolve-ns-to-file
  [:function
   [:=> [:cat NsName [:maybe :string]] [:maybe :string]]
   [:=> [:cat NsName [:maybe :string] [:maybe Coll]] [:maybe :string]]])

(m/=> store-exists?  [:=> [:cat :some] :boolean])
(m/=> create-store!  [:=> [:cat :some] :any])
(m/=> delete-store!  [:=> [:cat :some] :any])
(m/=> connect        [:=> [:cat :some] :some])
(m/=> release!       [:=> [:cat :any] :nil])
(m/=> transact!      [:=> [:cat :some TxData] s/TxReport])
(m/=> db             [:=> [:cat :some] :any])
;; A Datalog answer's shape follows the query's :find spec (relation, tuple,
;; collection or scalar), so the output is deliberately unconstrained.
(m/=> q              [:=> [:cat [:or vector? :map :string] :any [:* :any]] :any])
(m/=> pull           [:=> [:cat :any [:or vector? :keyword] Eid] [:maybe :map]])

(m/=> basis   [:=> [:cat :any] :any])
(m/=> history [:=> [:cat :any] :any])
(m/=> as-of   [:=> [:cat :any :some] :any])
(m/=> since   [:=> [:cat :any :some] :any])

(m/=> migrate!           [:=> [:cat :some [:sequential s/Migration]] s/MigrateResult])
(m/=> applied-migrations [:=> [:cat :any] [:set :keyword]])
