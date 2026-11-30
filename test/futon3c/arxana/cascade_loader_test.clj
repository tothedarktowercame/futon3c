(ns futon3c.arxana.cascade-loader-test
  "E-kimi-task-473 acceptance.  Invented ids only; no real data, no network."
  (:require [clojure.test :refer [deftest is]]
            [futon3c.arxana.cascade-loader :as sut]
            [futon3c.arxana.records :as records]
            [futon3c.arxana.store :as store]
            [futon3c.arxana.write :as write]))

(def input
  {:as-of "2026-11-30T00:00:00.000Z"
   :producer "invented producer"
   :populations [{:id "pop-1" :title "Population One"}
                 {:id "pop-2" :title "Population Two"}]
   :capabilities [{:id "cap-a" :title "Cap A" :statement "..." :kind "benefit"}
                  {:id "cap-b" :title "Cap B" :kind "capability"}
                  {:id "cap-c" :title "Cap C" :kind "capability"}]
   :of [{:capability "cap-a" :population "pop-1"}
        {:capability "cap-b" :entity "inv-entity" :note "of note"}]
   :enlarges [{:from "cap-a" :to "cap-b" :sign :plus :note "enlarges note"}
              {:from "cap-b" :to "cap-c" :sign :minus}]
   :builds [{:item "inv-item" :capability "cap-a"}]})

(defn- node-clusion? [{:keys [kind record]}]
  (and (= kind :clusion)
       (contains? #{:cascade/population :cascade/capability}
                  (first (:type-revision record)))))

(defn- link-clusion? [{:keys [kind record]}]
  (and (= kind :clusion)
       (contains? #{:cascade/of :cascade/enlarges :cascade/builds}
                  (first (:type-revision record)))))

(deftest plan-counts-and-ordering
  (let [{:keys [records]} (sut/plan input)]
    ;; 5 node clusions, 5 link clusions, 5 card attestations, 2 link-source
    ;; attestations (the :entity of-row's :note and the enlarges :note).
    (is (= 17 (count records)))
    (is (= [5 5 7]
           [(count (filter node-clusion? records))
            (count (filter link-clusion? records))
            (count (filter #(= :attestation (:kind %)) records))]))
    ;; nodes before links before attestations
    (is (every? node-clusion? (take 5 records)))
    (is (every? link-clusion? (take 5 (drop 5 records))))
    (is (every? #(= :attestation (:kind %)) (drop 10 records)))
    ;; exact duplicate rows dedupe to one record
    (let [dup (update input :of conj {:capability "cap-a" :population "pop-1"})]
      (is (= 17 (count (:records (sut/plan dup))))))))

;; b: every planned record passes the real validity code against an in-memory
;; store that holds the previously written records plus the pointed-at lexicon
;; entity and workplan item.
(defn- in-memory-store [held]
  (let [by-id (atom (into {} (map (juxt :id identity)) held))
        saved (atom [])]
    {:saved saved
     :ids by-id
     :store (reify store/ArxanaGraphStore
              (get-entity [_ id] {:ok (get @by-id id)})
              (conditional-write! [_ command]
                (let [record (get-in command [:body :record])]
                  (swap! saved conj record)
                  (swap! by-id assoc (:id record) record)
                  {:ok {:created? true}})))}))

(def pointed-at
  [(records/make-clusion {:type-revision [:lexicon/entity 1] :endpoints []
                          :asserted-content {:entity/slug "inv-entity"}})
   (records/make-clusion {:type-revision [:workplan/item 1] :endpoints []
                          :asserted-content {:item/id "inv-item"}})])

(deftest planned-records-pass-the-real-validity-code
  (let [{:keys [records]} (sut/plan input)
        {:keys [store saved]} (in-memory-store pointed-at)]
    (doseq [{:keys [kind record]} records]
      (let [result (write/execute store {:principal/id "cascade-loader-test"
                                         :message/id "cascade-loader-test"}
                                  (if (= kind :attestation)
                                    :evidence/append :clusion/assert)
                                  record)]
        (is (:ok result) (str "accepted: " (:type-revision record) " " (:id record)))))
    (is (= (count records) (count @saved)))))

;; c: each of the four check problems is reported and nothing is dispatched.
(deftest bad-inputs-report-and-dispatch-nothing
  (doseq [[label bad-input expected]
          [["unknown endpoint"
            (assoc-in input [:of 0 :capability] "missing-cap") :unknown-endpoint]
           ["duplicate id"
            (update input :capabilities conj {:id "cap-a" :title "dup"}) :duplicate-id]
           ["invalid sign"
            (assoc-in input [:enlarges 0 :sign] :maybe) :invalid-sign]
           ["missing key"
            (update input :builds conj {:capability "cap-a"}) :missing-key]]]
    (let [problems (sut/check bad-input)]
      (is (some #(= expected (:problem %)) problems) label))
    (let [dispatched (atom [])
          report (sut/materialise! (fn [m] (swap! dispatched conj m)
                                     {:ok {:created? true}})
                                   bad-input)]
      (is (empty? @dispatched) label)
      (is (seq (:problems report)) label))))

;; d: a node failure stops before any link is dispatched.
(deftest node-failure-stops-before-links
  (let [dispatched (atom [])
        dispatch! (fn [m]
                    (swap! dispatched conj m)
                    (if (= 2 (count @dispatched))
                      {:error {:error/code :invented/failure}}
                      {:ok {:created? true}}))
        report (sut/materialise! dispatch! input)]
    (is (= 1 (count (:failures report))))
    (is (every? (fn [m]
                  (contains? #{:cascade/population :cascade/capability}
                             (first (get-in m [:body :record :type-revision]))))
                @dispatched)
        "only node writes were dispatched")
    (is (= 1 (get-in report [:counts :records/created]))
        "only the first node was created before the failure stopped the load")))

;; e: the same input twice plans identical record ids (content-derived).
(deftest plan-ids-are-content-derived
  (is (= (map #(get-in % [:record :id]) (:records (sut/plan input)))
         (map #(get-in % [:record :id]) (:records (sut/plan input))))))

(deftest materialise-happy-path-counts
  (let [report (sut/materialise! (fn [_] {:ok {:created? true}}) input)]
    (is (empty? (:failures report)))
    (is (empty? (:problems report)))
    (is (= 17 (get-in report [:counts :records/planned])))
    (is (= 17 (get-in report [:counts :records/created])))
    (is (= {[:cascade/population 1] 2 [:cascade/capability 1] 3
            [:cascade/of 1] 2 [:cascade/enlarges 1] 2 [:cascade/builds 1] 1
            :attestations 7}
           (get-in report [:counts :planned-by-type])))))

;; Witnesses (added by claude-27 after review): one attestation per row on the
;; capability, refused before dispatch when it names no record, no date, or an
;; unknown capability.
(deftest witnesses-become-attestations-on-their-capability
  (let [cap-id (:id (first (:capabilities input)))
        with (assoc input :witnesses [{:capability cap-id :record "job invented-1"
                                       :on "2026-11-30" :shows "invented"}])
        added (remove (set (map #(get-in % [:record :id]) (:records (sut/plan input))))
                      (map #(get-in % [:record :id]) (:records (sut/plan with))))
        witness (first (filter #(= "cascade/witness" (get-in % [:record :method :id]))
                               (:records (sut/plan with))))]
    (is (= [] (sut/check with)))
    (is (= 1 (count added)))
    (is (= {:record "job invented-1" :on "2026-11-30" :shows "invented"}
           (get-in witness [:record :content])))
    (is (= :attestation (:kind witness)))))

(deftest bad-witnesses-are-reported-and-nothing-is-dispatched
  (let [cap-id (:id (first (:capabilities input)))]
    (doseq [[label row] [["no record" {:capability cap-id :on "2026-11-30"}]
                         ["no date" {:capability cap-id :record "job invented-1"}]
                         ["unknown capability" {:capability "no-such-capability"
                                                :record "job invented-1" :on "2026-11-30"}]]]
      (let [dispatched (atom [])
            report (sut/materialise! (fn [m] (swap! dispatched conj m) {:ok {:created? true}})
                                     (assoc input :witnesses [row]))]
        (is (seq (:problems report)) label)
        (is (empty? @dispatched) label)))))

;; :existing-* and :attest (claude-27, 2026-11-30): a further attestation under its own
;; method on a record already in the store, without writing that record or its card again.
(deftest attest-on-an-existing-capability-writes-one-attestation-and-no-node
  (let [in {:as-of "2026-11-30T00:00:00.000Z" :producer "invented"
            :existing-capabilities ["inv-existing"] :existing-populations ["inv-pop"]
            :attest [{:capability "inv-existing" :method "invented/placement" :step "one"}
                     {:population "inv-pop" :method "invented/loop" :motto "x"}]}
        recs (:records (sut/plan in))]
    (is (= [] (sut/check in)))
    (is (= 2 (count recs)))
    (is (every? #(= :attestation (:kind %)) recs))
    (is (= #{"invented/placement" "invented/loop"} (set (map #(get-in % [:record :method :id]) recs))))
    (is (= {:step "one"} (get-in (first (filter #(= "invented/placement" (get-in % [:record :method :id])) recs))
                                 [:record :content])))))

(deftest bad-attest-rows-are-reported
  (doseq [[label row] [["unknown capability" {:capability "nope" :method "invented/m"}]
                       ["no method" {:capability "inv-existing"}]
                       ["no subject" {:method "invented/m"}]
                       ["a card method, which would replace the record's card"
                        {:capability "inv-existing" :method "cascade/capability-card" :title "x"}]]]
    (let [dispatched (atom [])
          report (sut/materialise! (fn [m] (swap! dispatched conj m) {:ok {:created? true}})
                                   {:existing-capabilities ["inv-existing"] :attest [row]})]
      (is (seq (:problems report)) label)
      (is (empty? @dispatched) label))))
