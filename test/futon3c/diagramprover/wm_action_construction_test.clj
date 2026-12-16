(ns futon3c.diagramprover.wm-action-construction-test
  (:require [clojure.test :refer [deftest is]]
            [futon2.aif.wm.action-unit-roster :as roster]
            [futon3c.diagramprover.wm-action-construction :as sut]))

(defn- action-roster []
  (roster/produce
   {:selected-cascade-digest "sha256:selected"
    :compiled-cascade-digest "sha256:compiled"
    :occurrence-ids [[:learn 0] [:post 0]]
    :frontier [[:learn 0] [:post 0]]
    :co-application-witness
    {:source-pin "sha256:coherence"
     :members [[:learn 0] [:post 0]]}}))

(defn- refusal-reason [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(deftest every-generated-unit-has-one-dpo-construction
  (let [roster (action-roster)
        receipt (sut/produce roster)]
    (is (= sut/schema (:schema receipt)))
    (is (= :structural-construction-not-G-or-enactment (:claim-scope receipt)))
    (is (= (mapv :unit-id (:candidates roster))
           (mapv :unit-id (:candidates receipt))))
    (is (every? #(= 1 (:application-count %)) (:candidates receipt)))
    (is (every? #(re-matches #"sha256:[0-9a-f]{64}" (:result-digest %))
                (:candidates receipt)))
    (is (re-matches #"sha256:[0-9a-f]{64}" (:result-digest receipt)))))

(deftest a-roster-member-outside-the-host-refuses
  (let [roster (action-roster)
        forged (assoc-in roster [:candidates 1 :members] [[:outside 0]])]
    (is (= :unit-application-not-unique
           (refusal-reason #(sut/produce forged))))))
