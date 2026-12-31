;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-contracts.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-contracts.schema
  "L0 — malli value objects for the first-party contract payloads.

   Boundary shapes are modelled PERMISSIVELY (open maps): a provider may
   return extra keys, and consumers must tolerate them. Only the degraded
   shapes are `:closed true`, because those are constructed here.")

;; =============================================================================
;; Shared — degraded/unavailable envelope
;; =============================================================================

(def Unavailable
  "Envelope returned by every Noop provider. `:port` names the unsatisfied
   protocol; `:error` is the provider-agnostic reason keyword."
  [:map {:closed true}
   [:error :keyword]
   [:port :keyword]
   [:message :string]])

;; =============================================================================
;; ICodeIntel — resolve-lsp-data
;; =============================================================================

(def LspParams
  "Either :project-root or :project-id must be present."
  [:and
   [:map
    [:project-root {:optional true} [:maybe :string]]
    [:project-id {:optional true} [:maybe :string]]]
   [:fn {:error/message "requires :project-root or :project-id"}
    (fn [{:keys [project-root project-id]}]
      (boolean (or (seq project-root) (seq project-id))))]])

(def LspData
  "Success shape."
  [:map
   [:var-defs [:sequential :any]]
   [:call-graph [:sequential :any]]
   [:ns-graph [:sequential :any]]])

(def LspError
  "Structured failure shape. Providers may add :fix/:hint/:command."
  [:map [:error :keyword] [:message {:optional true} :string]])

(def LspResult [:or LspData LspError])

;; =============================================================================
;; ICompressor — aggressive-filter
;; =============================================================================

(def SourceText :string)

(def Lang
  "Source language tag. Open — providers register their own."
  :keyword)

;; =============================================================================
;; IGraphAlgos — group-min-cut
;; =============================================================================

(def GraphEdge
  [:map
   [:from :any]
   [:to :any]
   [:relation {:optional true} :any]
   [:confidence {:optional true} number?]])

(def MinCutOk
  [:map
   [:flow-value number?]
   [:cut-edges [:sequential :any]]
   [:algo {:optional true} :any]])

(def MinCutResult
  "Result-shaped: {:ok ...} on success, {:err ...} on solver failure or
   absent provider. Consumers dispatch on (contains? res :ok)."
  [:or
   [:map [:ok MinCutOk]]
   [:map [:err :any]]])

;; =============================================================================
;; IKondoTypes — emit-types!
;; =============================================================================

(def EmitTypesResult
  [:map
   [:status [:enum :written :unchanged :noop]]
   [:path {:optional true} [:maybe :string]]
   [:ns-count :int]
   [:fn-count :int]])

;; =============================================================================
;; IMemoryResolve — get-memory-entry
;; =============================================================================

(def MemoryEntry
  "Permissive: backends carry varying key sets. nil signals a miss."
  [:maybe [:map [:tags {:optional true} [:sequential :string]]]])

;; =============================================================================
;; IMemoryAnchors — anchors-for, anchor-write!
;; =============================================================================

(def AnchorTarget
  "A string anchor: an absolute file path or a qualified name."
  :string)

(def AnchorQuery
  "Batched lookup. `:targets` is deduped by the caller; a provider answers all
   of them in one round trip."
  [:map
   [:targets [:sequential AnchorTarget]]
   [:limit {:optional true} [:maybe :int]]
   [:scope {:optional true} [:maybe :string]]])

(def AnchorRow
  "One memory entry anchored to one target. Open — providers add ranking or
   preview keys."
  [:map
   [:id :string]
   [:target AnchorTarget]
   [:type {:optional true} [:maybe :keyword]]
   [:title {:optional true} [:maybe :string]]])

(def AnchorResult
  "`:anchors` maps a queried target to its rows. A target with no anchored
   memory is ABSENT from the map rather than mapped to an empty vector, so a
   total miss is `{:anchors {}}` and an annotator can treat it as identity."
  [:map
   [:anchors [:map-of AnchorTarget [:sequential AnchorRow]]]
   [:truncated? {:optional true} :boolean]])

(def AnchorWrite
  "One anchor to persist."
  [:map
   [:id :string]
   [:target AnchorTarget]])

(def AnchorWriteResult
  "`:written` counts anchors durably stored; 0 is a valid degraded answer."
  [:map
   [:written :int]
   [:skipped {:optional true} :int]])

;; =============================================================================
;; IDatalogStore / ISchemaMigrator
;; =============================================================================

(def TxReport
  "What `transact!` answers. Open: engines add :db-before, :tx-data,
   :tempids and the like."
  [:map [:db-after :any]])

(def Migration
  "One schema migration, as data. `:id` orders nothing — the caller passes
   migrations in application order — it only names the step so a provider can
   record that it ran. No engine-specific keys (tx-fns, checksums): those are
   the provider's concern."
  [:map
   [:id :keyword]
   [:tx-data [:vector :any]]])

(def MigrateResult
  "`:applied` lists the ids run by this call, in order; `:skipped` those
   already applied. Together they are the ids passed in."
  [:map
   [:applied [:vector :keyword]]
   [:skipped [:vector :keyword]]])

;; =============================================================================
;; Facade argument and result shapes (contracts in hive-contracts.registry)
;; =============================================================================

(def PortKey
  "A port key of `ports/port->protocol`, e.g. :ICodeIntel. Open: the registry
   answers an unknown key itself (register! throws, provider answers nil)."
  :keyword)

(def ImplGraph
  "What ICodeIntel's protocol-implementation-graph answers: three sequences,
   or nil when the graph cannot be built."
  [:maybe
   [:map
    [:protocols [:sequential :any]]
    [:impls [:sequential :any]]
    [:edges [:sequential :any]]]])

(def SourceRoots
  "A collection of source-root paths, as discover-source-roots answers and
   resolve-ns-to-file accepts."
  [:or [:sequential :string] [:set :string]])

(def StructuralParams
  "IStructural's params map: {:file str} or {:source str}, plus provider keys."
  [:map
   [:file {:optional true} :string]
   [:source {:optional true} :string]])

(def ParsedQn
  "parse-qn's answer: [ns-part fn-part] or [ns-part fn-part dispatch]."
  [:or [:tuple :string :string] [:tuple :string :string :string]])

(def StoreCfg
  "An opaque, provider-specific store descriptor. Never nil."
  :some)

(def Conn
  "An opaque, non-nil connection, as IDatalogStore's connect answers."
  :some)

(def TxData
  "transact!'s tx-data: entity maps and/or [:db/add e a v] / [:db/retract e a v]
   operation vectors."
  [:sequential [:or :map [:sequential :any]]])

(def DatalogQuery
  "A Datalog query in vector form or map form."
  [:or [:sequential :any] :map])

(def PullPattern
  "A pull pattern, e.g. '[*] or '[:db/id :person/name]."
  [:sequential :any])

(def Eid
  "An entity id, a keyword ident, or a [attr value] lookup ref."
  [:or :int :keyword [:tuple :keyword :any]])
