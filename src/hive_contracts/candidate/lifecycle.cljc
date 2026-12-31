;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-contracts.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-contracts.candidate.lifecycle
  "Port surface for the seal/reproject/verify seam of candidate worlds.

   The value language and the four narrow effect ports live here, above both
   the coordinator that sequences them and the analyzers that implement them:
   Yggdrasil owns coordination, Carto owns analysis and proof production, and
   neither has to depend on the other to meet at this seam.

   Every port returns a Result. Evidence is bound to an exact WorldRef and
   path hash, so no stage can discharge against a stale projection."
  (:require [hive-contracts.candidate.world :as world]))

;;; ---------------------------------------------------------------------------
;;; Stage evidence
;;; ---------------------------------------------------------------------------

(def Reprojection
  "Authoritative refs rebuilt from a prepared candidate overlay."
  [:map {:closed true}
   [:reprojection/base-world-hash world/Sha256]
   [:reprojection/path-hash world/Sha256]
   [:reprojection/source world/SnapshotRef]
   [:reprojection/carto world/SnapshotRef]
   [:reprojection/action-algebra world/SnapshotRef]])

(def ProjectionOutcome
  "One optional derived projection. Abstention carries no stale ref."
  [:map {:closed true}
   [:projection/id :keyword]
   [:projection/basis-hash world/Sha256]
   [:projection/status [:enum :projected :abstain]]
   [:projection/ref {:optional true} world/ProjectionRef]
   [:projection/reason {:optional true} :keyword]])

(def VerificationRung
  [:map {:closed true}
   [:rung/status [:enum :verified :refuted :abstain]]
   [:rung/evidence-hash {:optional true} world/Sha256]
   [:rung/reason {:optional true} :keyword]])

(def AssuranceEvidence
  "Independent evidence refs for each non-unknown assurance dimension."
  [:map {:closed true}
   [:transition {:optional true} world/Sha256]
   [:path {:optional true} world/Sha256]
   [:goal {:optional true} world/Sha256]
   [:optimality {:optional true} world/Sha256]])

(def VerificationEvidence
  [:map {:closed true}
   [:verification/world-hash world/Sha256]
   [:verification/path-hash world/Sha256]
   [:verification/rungs [:map-of :keyword VerificationRung]]
   [:verification/assurance world/Assurance]
   [:verification/assurance-evidence AssuranceEvidence]])

(def ObjectiveEvidence
  [:map {:closed true}
   [:objectives/world-hash world/Sha256]
   [:objectives/vector world/ObjectiveVector]])

(def MetricComparison
  [:map {:closed true}
   [:comparison/status [:enum :compared :abstain]]
   [:comparison/predicted-status
    [:enum :missing :measured :abstain]]
   [:comparison/actual-status
    [:enum :missing :measured :abstain]]
   [:comparison/predicted-value {:optional true} number?]
   [:comparison/actual-value {:optional true} number?]
   [:comparison/delta {:optional true} number?]])

(def ObjectiveComparison
  [:map-of :keyword MetricComparison])

(def EvaluationReceipt
  "Sealed preview evidence. The nested Candidate binds actual objectives and
   all four assurance dimensions to the resulting candidate WorldRef."
  [:map {:closed true}
   [:evaluation/version [:= 1]]
   [:evaluation/id world/Sha256]
   [:evaluation/hash world/Sha256]
   [:evaluation/base-world-hash world/Sha256]
   [:evaluation/overlay-receipt-id world/Sha256]
   [:evaluation/overlay-receipt-hash world/Sha256]
   [:evaluation/path-hash world/Sha256]
   [:evaluation/state
    [:enum :sealed-verified :sealed-refuted :sealed-unverified]]
   [:evaluation/candidate world/Candidate]
   [:evaluation/projections [:vector ProjectionOutcome]]
   [:evaluation/verification VerificationEvidence]
   [:evaluation/predicted-objectives world/ObjectiveVector]
   [:evaluation/comparison ObjectiveComparison]])

(def Reconciliation
  [:map {:closed true}
   [:reconciliation/status [:enum :same :owed]]
   [:reconciliation/expected-world-hash world/Sha256]
   [:reconciliation/observed-world-hash
    {:optional true} world/Sha256]
   [:reconciliation/reason {:optional true} :keyword]
   [:reconciliation/owed
    [:vector [:enum :reproject :projections :seal :verify :objectives]]]])

;;; ---------------------------------------------------------------------------
;;; Effect ports
;;; ---------------------------------------------------------------------------

(defprotocol IWorldReprojector
  "Rebuild exact authoritative snapshot refs from a prepared overlay."
  (reproject-world! [reprojector request]))

(defprotocol IProjectionBuilder
  "Build or explicitly abstain from one basis-bound optional projection."
  (build-projection! [builder request]))

(defprotocol ICandidateVerifier
  "Run the host's available verification ladder for one sealed candidate."
  (verify-candidate! [verifier request]))

(defprotocol IObjectiveEvaluator
  "Evaluate actual objective evidence for one sealed candidate."
  (evaluate-objectives! [evaluator request]))
