(ns futon3c.arxana.cascade-types-test
  "E-kimi-task-472: the five cascade record types declared in the C1 registry.

  The three link types are flagged :composition/typed-ports?, so the write
  authority (futon3c.arxana.write/validate-composite!) refuses a link whose
  endpoint is absent from the store or has the wrong type revision."
  (:require [clojure.test :refer [deftest is]]
            [futon3c.arxana.records :as records]
            [futon3c.arxana.store :as store]
            [futon3c.arxana.type-registry :as types]
            [futon3c.arxana.write :as write]))

(declare population capability-a capability-b entity item)

(defn- memory-store
  "A store that already holds `held` (records an endpoint may point at)."
  [held]
  (let [saved (atom [])
        by-id (into {} (map (juxt :id identity)) held)]
    {:saved saved
     :store (reify store/ArxanaGraphStore
              (get-entity [_ id] {:ok (get by-id id)})
              (conditional-write! [_ command]
                (swap! saved conj (get-in command [:body :record]))
                {:ok {:created? true}}))}))

(defn- execute
  ([record] (execute record [population capability-a capability-b entity item]))
  ([record held]
   (let [{:keys [store saved]} (memory-store held)
         result (write/execute store {:principal/id "cascade-types-test"
                                      :message/id "cascade-types-test"}
                               :clusion/assert record)]
     {:result result :saved @saved})))

(defn- clusion [type-revision endpoints content]
  (records/make-clusion {:type-revision type-revision
                         :endpoints endpoints
                         :asserted-content content}))

(def population (clusion [:cascade/population 1] [] {:population/id "invented-pop"}))
(def capability-a (clusion [:cascade/capability 1] [] {:capability/id "invented-cap-a"}))
(def capability-b (clusion [:cascade/capability 1] [] {:capability/id "invented-cap-b"}))
(def entity (clusion [:lexicon/entity 1] [] {:entity/slug "invented-entity"}))
(def item (clusion [:workplan/item 1] [] {:item/id "invented-item"}))

(defn- of-record [target]
  (clusion [:cascade/of 1]
           [{:role :capability :kind :clusion :target {:clusion/id (:id capability-a)}}
            {:role :of :kind :clusion :target {:clusion/id (:id target)}}]
           {}))

(defn- enlarges-record [from to sign]
  (clusion [:cascade/enlarges 1]
           [{:role :from :kind :clusion :target {:clusion/id (:id from)}}
            {:role :to :kind :clusion :target {:clusion/id (:id to)}}]
           {:sign sign}))

(defn- builds-record [item-record]
  (clusion [:cascade/builds 1]
           [{:role :item :kind :clusion :target {:clusion/id (:id item-record)}}
            {:role :capability :kind :clusion :target {:clusion/id (:id capability-a)}}]
           {}))

(deftest declarations-present-with-roles-and-content-fields
  (let [population-decl (types/declaration [:cascade/population 1])
        capability-decl (types/declaration [:cascade/capability 1])
        of-decl (types/declaration [:cascade/of 1])
        enlarges-decl (types/declaration [:cascade/enlarges 1])
        builds-decl (types/declaration [:cascade/builds 1])]
    (is (= [] (:roles population-decl)))
    (is (= [:population/id] (:identity/content-fields population-decl)))
    (is (= [] (:roles capability-decl)))
    (is (= [:capability/id] (:identity/content-fields capability-decl)))
    (is (= [{:role :capability :endpoint/kinds #{:clusion}
             :endpoint/type-revisions #{[:cascade/capability 1]}}
            {:role :of :endpoint/kinds #{:clusion}
             :endpoint/type-revisions #{[:lexicon/entity 1] [:cascade/population 1]}}]
           (:roles of-decl)))
    (is (= [] (:identity/content-fields of-decl)))
    (is (= [{:role :from :endpoint/kinds #{:clusion}
             :endpoint/type-revisions #{[:cascade/capability 1]}}
            {:role :to :endpoint/kinds #{:clusion}
             :endpoint/type-revisions #{[:cascade/capability 1]}}]
           (:roles enlarges-decl)))
    (is (= [:sign] (:identity/content-fields enlarges-decl)))
    (is (= #{:plus :minus} (get-in enlarges-decl [:content/enums :sign])))
    (is (= [{:role :item :endpoint/kinds #{:clusion}
             :endpoint/type-revisions #{[:workplan/item 1]}}
            {:role :capability :endpoint/kinds #{:clusion}
             :endpoint/type-revisions #{[:cascade/capability 1]}}]
           (:roles builds-decl)))
    (is (= [] (:identity/content-fields builds-decl)))))

(deftest well-formed-records-validate-and-write
  (doseq [record [population capability-a
                  (of-record entity)
                  (of-record population)
                  (enlarges-record capability-a capability-b :plus)
                  (enlarges-record capability-a capability-b :minus)
                  (builds-record item)]]
    (let [{:keys [result saved]} (execute record)]
      (is (:ok result) (str "accepted: " (:type-revision record)))
      (is (= 1 (count saved))))))

(deftest bad-sign-is-refused-by-the-declared-enum
  (let [{:keys [result saved]} (execute (enlarges-record capability-a capability-b :maybe))]
    (is (= :arxana.clusion/invalid-content-enum (get-in result [:error :error/code])))
    (is (= {:type-revision [:cascade/enlarges 1]
            :field :sign :value :maybe :allowed #{:plus :minus}}
           (get-in result [:error :error/detail])))
    (is (empty? saved))))

(deftest wrong-endpoint-type-is-refused-at-the-write-boundary
  (doseq [[label record] [["enlarges to a lexicon entity" (enlarges-record capability-a entity :plus)]
                          ["enlarges from a population" (enlarges-record population capability-b :plus)]
                          ["builds from a capability, not an item" (builds-record capability-b)]
                          ["of an item" (of-record item)]]]
    (let [{:keys [result saved]} (execute record)]
      (is (= :arxana.composite/port-type-mismatch (get-in result [:error :error/code])) label)
      (is (empty? saved) label))))

(deftest endpoint-missing-from-the-store-is-refused
  ;; The same link that is accepted when its endpoints are stored is refused
  ;; when one of them is not: a loader must write the nodes first.
  (let [link (enlarges-record capability-a capability-b :plus)]
    (is (:ok (:result (execute link))))
    (let [{:keys [result saved]} (execute link [capability-a])]
      (is (= :arxana.composite/missing-target (get-in result [:error :error/code])))
      (is (empty? saved)))))
