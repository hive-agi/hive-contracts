;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-contracts.store.memory-stub
  "An in-memory provider of IDatalogStore + ITemporalStore + ISchemaMigrator,
   for tests. No engine dependency: a datom log and a nested-loop matcher
   over the conformance subset (data patterns, scalar :in, relation :find).

   Its fidelity is not claimed here, it is checked: store-port-test runs
   hive-contracts.store.conformance against it, and runs the same suite
   against deliberately broken decorators to show the suite would notice a
   drift."
  (:require [hive-contracts.ports :as p]))

;; --- datom log ---------------------------------------------------------------
;; A datom is [e a v tx added?]. A db value is {:log [...] :schema {} :basis tx
;; :view kw :since tx}.

(defn- current-datoms
  "Datoms visible at `basis`: per [e a v], the latest datom with tx <= basis,
   when it is an assertion."
  [log basis]
  (->> log
       (filter #(<= (nth % 3) basis))
       (reduce (fn [m [e a v :as d]] (assoc m [e a v] d)) {})
       vals
       (filter #(nth % 4))))

(defn- view-datoms [{:keys [log basis view since]}]
  (case view
    :history log
    :since   (filter #(> (nth % 3) since) (current-datoms log basis))
    (current-datoms log basis)))

;; --- query -------------------------------------------------------------------

(defn- lvar? [x] (and (symbol? x) (= \? (first (name x)))))
(defn- blank? [x] (= '_ x))

(defn- parse-query [query]
  (let [parts (partition-by keyword? query)]
    (into {} (map (fn [[[k] vs]] [k vs]) (partition 2 parts)))))

(defn- unify [binding pattern datom]
  (reduce (fn [b [pat val]]
            (cond (blank? pat) b
                  (lvar? pat)  (if (contains? b pat)
                                 (if (= (b pat) val) b (reduced nil))
                                 (assoc b pat val))
                  :else        (if (= pat val) b (reduced nil))))
          binding
          (map vector pattern datom)))

(defn- run-query [query db-value inputs]
  (let [{:keys [find in where]} (parse-query query)
        scalars (rest in)
        start   (zipmap scalars inputs)
        datoms  (view-datoms db-value)]
    (->> where
         (reduce (fn [bindings clause]
                   (for [b bindings d datoms
                         :let [b' (unify b clause d)] :when b']
                     b'))
                 [start])
         (map (fn [b] (mapv b find)))
         set)))

;; --- transact ----------------------------------------------------------------

(defn- entity-attrs [datoms e]
  (into {} (keep (fn [[e' a v]] (when (= e e') [a v]))) datoms))

(defn- resolve-eid [state eid]
  (if (vector? eid)
    (let [[a v] eid]
      (some (fn [[e a' v']] (when (and (= a a') (= v v')) e))
            (current-datoms (:log state) (:tx state))))
    eid))

(defn- expand-op [state tx op]
  (let [live (current-datoms (:log state) (:tx state))]
    (cond
      (and (map? op) (:db/ident op))
      [[:schema (:db/ident op) op]]

      (map? op)
      (let [attrs  (dissoc op :db/id)
            unique (some (fn [[a v]] (when (= :db.unique/identity
                                              (get-in state [:schema a :db/unique]))
                                       [a v]))
                         attrs)
            e      (or (:db/id op)
                       (some->> unique (resolve-eid state))
                       (:next-eid state))]
        (into [[:eid e]]
              (mapcat (fn [[a v]]
                        (let [olds (keep (fn [[e' a' v']] (when (and (= e e') (= a a')) v')) live)]
                          (concat (for [old olds :when (not= old v)] [e a old tx false])
                                  (when-not (some #{v} olds) [[e a v tx true]])))))
              attrs))

      (= :db/retract (first op))
      (let [[_ e a v] op]
        (when (some #(= [e a v] (subvec (vec %) 0 3)) live) [[e a v tx false]]))

      (= :db/add (first op))
      (let [[_ e a v] op] [[e a v tx true]]))))

(defn- apply-tx [state tx-data]
  (let [tx (inc (:tx state))]
    (reduce (fn [s op]
              (reduce (fn [s item]
                        (case (first item)
                          :schema (assoc-in s [:schema (second item)] (nth item 2))
                          :eid    (update s :next-eid max (inc (second item)))
                          (update s :log conj item)))
                      s
                      (expand-op s tx op)))
            (assoc state :tx tx)
            tx-data)))

(defn- db-of [state]
  {:log (:log state) :schema (:schema state) :basis (:tx state) :view :current})

(def ^:private empty-state {:log [] :schema {} :tx 0 :next-eid 1 :migrations #{}})

;; --- the provider ------------------------------------------------------------

(defrecord MemoryStore [stores]
  p/IDatalogStore
  (store-exists? [_ cfg] (contains? @stores cfg))
  (create-store! [_ cfg] (swap! stores assoc cfg (atom empty-state)) {:created cfg})
  (delete-store! [_ cfg] (swap! stores dissoc cfg) nil)
  (connect [_ cfg]
    (or (get @stores cfg)
        (throw (ex-info "no such store" {:error :store/missing :cfg cfg}))))
  (release! [_ _conn] nil)
  (transact! [_ conn tx-data]
    (let [before (db-of @conn)]
      {:db-before before :db-after (db-of (swap! conn apply-tx tx-data))}))
  (db [_ conn] (db-of @conn))
  (q [_ query db-value inputs] (run-query query db-value inputs))
  (pull [_ db-value pattern eid]
    (let [e     (if (vector? eid)
                  (some (fn [[e a v]] (when (= [a v] eid) e)) (view-datoms db-value))
                  eid)
          attrs (when e (entity-attrs (view-datoms db-value) e))]
      (when (seq attrs)
        (if (= '[*] pattern)
          (assoc attrs :db/id e)
          (select-keys (assoc attrs :db/id e) pattern)))))

  p/ITemporalStore
  (basis [_ db-value] (:basis db-value))
  (history [_ db-value] (assoc db-value :view :history))
  (as-of [_ db-value point] (assoc db-value :basis point :view :current))
  (since [_ db-value point] (assoc db-value :view :since :since point))

  p/ISchemaMigrator
  (migrate! [this conn migrations]
    (reduce (fn [acc {:keys [id tx-data]}]
              (if (contains? (:migrations @conn) id)
                (update acc :skipped conj id)
                (do (p/transact! this conn tx-data)
                    (swap! conn update :migrations conj id)
                    (update acc :applied conj id))))
            {:applied [] :skipped []}
            migrations))
  (applied-migrations [_ conn] (:migrations @conn)))

(defn memory-store
  "A fresh, empty in-memory provider."
  []
  (->MemoryStore (atom {})))
