;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-contracts.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-contracts.carto.ports
  "Contracts about the :carto code-index store a hive-mcp server runs on.

   A code-index benchmark measures what the index answers, so the store
   behind the index is part of the measurement. A server that cannot NAME
   its own :carto store cannot be told apart from one answering out of the
   developer's live store. The provider (hive-carto) and a benchmark
   (the consumer) both depend on this namespace and on nothing of each other.

   Reload-safety: `defprotocol` is not idempotent, so the declaration is
   guarded. Re-evaluating this namespace does not orphan implementations."
  (:require [malli.core :as m]))

(defonce ^:private -icartostoreprobe-defined? (atom false))

(when (compare-and-set! -icartostoreprobe-defined? false true)
  (defprotocol ICartoStoreProbe
    "Which :carto store a hive-mcp server reads and writes."
    (store-identity [this server]
      "SERVER is a map naming the server to ask, at least {:nrepl-port int}
       (see `Server`). Returns a hive-dsl Result: (r/ok StoreIdentity) or
       an err when the server cannot be asked. Never throws.")))

(def Server
  "The server a probe asks. Extra keys (e.g. :kind, :index-sha) are allowed."
  [:map [:nrepl-port pos-int?]])

(def StoreIdentity
  "What a server answers about its :carto store. :store/path is the
   canonical path of a file-backed store, nil for an in-heap one;
   :store/home is the server's canonical user.home."
  [:map
   [:store/backend keyword?]
   [:store/path {:optional true} [:maybe :string]]
   [:store/home {:optional true} [:maybe :string]]])

(defn store-probe?
  "True iff X satisfies ICartoStoreProbe."
  [x]
  (satisfies? ICartoStoreProbe x))

(defn store-identity?
  "True iff X conforms to `StoreIdentity`."
  [x]
  (m/validate StoreIdentity x))

(m/=> store-probe?    [:=> [:cat :any] :boolean])
(m/=> store-identity? [:=> [:cat :any] :boolean])
