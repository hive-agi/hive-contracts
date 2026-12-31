(ns hive-contracts.registry-forwarding-test
  "The facade's forwarding law: with a stub ICompressor registered by the
   fixture, the contracted facade fn answers what the provider answers."
  (:require [clojure.string :as str]
            [clojure.test :refer [use-fixtures]]
            [hive-contracts.ports :as p]
            [hive-contracts.registry :as r]
            [hive-contracts.schema :as s]
            [hive-schemas.test :as hst]))

(defrecord UpperCompressor []
  p/ICompressor
  (aggressive-filter [_ content _] (str/upper-case content)))

(use-fixtures :each
  (fn [t]
    (r/reset-providers!)
    (r/register! :ICompressor (->UpperCompressor))
    (try (t) (finally (r/reset-providers!)))))

(hst/deftrifecta-from-schema facade-forwards-to-the-registered-provider
  r/aggressive-filter
  {:in  [:cat s/SourceText s/Lang]
   :out s/SourceText
   :rel (fn [[content _] out] (= (str/upper-case content) out))
   :mutation true})
