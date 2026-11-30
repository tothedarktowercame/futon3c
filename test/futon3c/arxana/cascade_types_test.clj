(ns futon3c.arxana.cascade-types-test
  "E-kimi-task-472: the five cascade record types declared in the C1 registry.

  Endpoint :endpoint/type-revisions restrictions document the intended
  contract.  The existing write authority (futon3c.arxana.write) only checks
  them for declarations flagged :composition/typed-ports?; these plain
  clusions are not composites, so wrong-typed endpoints are accepted there
  today.  Those gap cases are asserted here as documentation, not refused."
  (:require [clojure.test :refer [deftest is]]
            [futon3c.arxana.records :as records]
            [futon3c.arxana.store :as store]
            [futon3c.arxana.type-registry :as types]
            [futon3c.arxana.write :as write]))

(defn- memory-store []
  (let [saved (atom [])]
    {:saved saved
     :store (reify store/ArxanaGraphStore
              (get-entity [_ _] {:ok nil})
              (conditional-write! [_ command]
                (swap! saved conj (get-in command [:body :record]))
                {:ok {:created? true}}))}))

(defn- execute [record]
  (let [{:keys [store saved]} (memory-store)
        result (write/execute store {:principal/id "cascade-types-test"
                                     :message/id "cascade-types-test"}
                              :clusion/assert record)]
    {:result result :saved @saved}))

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

(deftest endpoint-type-revision-gap-is-explicit
  ;; write.clj only enforces :endpoint/type-revisions for declarations with
  ;; :composition/typed-ports? (validate-composite!); these are plain clusions,
  ;; so wrong-typed endpoints pass the existing validation.  Asserted here so
  ;; the gap is visible; see the packet reply for the file/line.
  (is (not (:composition/typed-ports? (types/declaration [:cascade/enlarges 1]))))
  (is (not (:composition/typed-ports? (types/declaration [:cascade/builds 1]))))
  (let [{:keys [result]} (execute (enlarges-record capability-a entity :plus))]
    (is (:ok result) "wrong :to type is not refused by existing validation"))
  (let [{:keys [result]} (execute (builds-record capability-a))]
    (is (:ok result) "wrong :item type is not refused by existing validation")))
