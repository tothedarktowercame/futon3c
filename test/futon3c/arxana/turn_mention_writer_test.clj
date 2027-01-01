(ns futon3c.arxana.turn-mention-writer-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [futon3c.arxana.store-http :as http]
            [futon3c.arxana.store :as store]
            [futon3c.arxana.item-inventory :as items]
            [futon3c.arxana.read-cache :as cache]
            [futon3c.arxana.records :as records]
            [futon3c.arxana.turn-mention-writer :as writer]))

(def cfg {:graph-store :stub :item-ids ["M-toy"] :pause-ms 0
          :read-evidence (fn [_] {:evidence/body {:text "🈸 M-toy M-outside"}})
          :turn-store {:dir "/invented/turns"}})
(def turn {:evidence_id "toy-evidence" :id "turn-toy" :created_at "2026-01-01" :source_text "🈸 M-toy M-outside"})

(deftest one-field-batch-and-determinism
  (let [calls (atom [])]
    (with-redefs [http/append-batch! (fn [s mid rs] (swap! calls conj [s mid rs]) {:ok {}})]
      (is (= {:mentions 1 :requests 1} (writer/write-turn-mentions! cfg turn :source_text)))
      (let [rows (nth (first @calls) 2)]
        (is (= [:external-reference/assert :clusion/assert :evidence/append] (mapv :operation rows)))
        (is (= [2 7] (get-in rows [1 :record :asserted-content :mention/range])))
        (is (nil? (get-in rows [1 :record :asserted-content :mention/quote])))
        (is (= {:basis :exact :standing :verified :coverage :complete
                :producer "futon3c/turn-mentions" :method {:name :exact-item-token :version 2}}
               (select-keys (get-in rows [2 :record]) [:basis :standing :coverage :producer :method]))))
      (writer/write-turn-mentions! cfg turn :source_text)
      (is (= (first @calls) (second @calls)))
      (reset! calls [])
      (is (= {:mentions 0 :requests 0}
             (writer/write-turn-mentions! (assoc cfg :read-evidence (fn [_] {:evidence/body {:text "M-outside"}})) (assoc turn :source_text "M-outside") :source_text)))
      (is (empty? @calls)))))

(deftest large-field-splits-and-refusal-stops
  (let [calls (atom []) t (assoc turn :source_text (str/join " " (repeat 251 "M-toy")))]
    (with-redefs [http/append-batch! (fn [_ mid rs] (swap! calls conj [mid rs]) {:ok {}})]
      (is (= {:mentions 251 :requests 2} (writer/write-turn-mentions! (assoc cfg :read-evidence (fn [_] {:evidence/body {:text (:source_text t)}})) t :source_text)))
      (is (= [500 3] (mapv #(count (second %)) @calls)))
      (is (= 2 (count (set (map first @calls))))))
    (with-redefs [http/append-batch! (fn [& _] {:error :refused})]
      (is (thrown? clojure.lang.ExceptionInfo (writer/write-turn-mentions! (assoc cfg :read-evidence (fn [_] {:evidence/body {:text (:source_text t)}})) t :source_text))))))

(deftest dry-run-never-writes
  (with-redefs [http/append-batch! (fn [& _] (throw (AssertionError. "dry run wrote")))]
    (is (= {:turns 1 :fields 2 :mentions 2 :distinct-items 1 :planned-batch-requests 2}
           (writer/backfill! cfg [(assoc turn :reply_text "M-toy")])))))

(deftest inventory-requires-store-membership
  (let [c (records/make-clusion {:type-revision [:workplan/item 1] :endpoints []
                                 :asserted-content {:item/id "M-toy"}})]
    (with-redefs [items/current-items (fn [_] [{:id "M-toy"} {:id "M-absent"}])
                  store/get-entity (fn [_ id] (if (= id (:id c)) {:ok c}
                                                  {:error {:error/category :missing}}))]
      (is (= ["M-toy"] (writer/inventory {:graph-store :stub} "M-toy M-absent"))))))

(deftest refused-inventory-is-retried-and-expiry-rechecks-presence
  (let [clock (atom 1000)
        reads (atom 0)
        result (atom {:error {:error/category :failed}})
        c {:graph-store (Object.)}]
    (binding [cache/*enabled* true cache/*clock* #(deref clock)]
      (with-redefs [items/current-items (constantly [{:id "M-toy"}])
                    store/get-entity (fn [_ _] (swap! reads inc) @result)]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"item inventory read refused"
                              (writer/inventory c nil)))
        (reset! result {:ok (items/item-record "M-toy")})
        (is (= ["M-toy"] (writer/inventory c nil)))
        (reset! result {:error {:error/category :missing}})
        (swap! clock + 59999)
        (is (= ["M-toy"] (writer/inventory c nil)))
        (is (= 2 @reads))
        (swap! clock inc)
        (is (= [] (writer/inventory c nil)))
        (is (= 3 @reads))))))

(deftest batch-inventory-matches-the-uncached-read-and-rejects-incomplete-results
  (let [rows [{:id "M-a"} {:id "M-missing"} {:id "M-b"}]
        records (mapv (comp items/item-record :id) rows)
        present (into {} (map (juxt :id identity)) [(first records) (last records)])
        ids (mapv :id records)
        calls (atom [])
        reply (atom {:status :ok :truncated? false
                     :results (mapv (fn [id]
                                      (if-let [record (get present id)]
                                        {:status :ok :record-id id :record record}
                                        {:status :missing :record-id id}))
                                    (reverse ids))})
        c {:graph-store (reify store/ArxanaGraphStore
                          (bounded-query! [_ q] (swap! calls conj q) {:ok @reply}))}]
    (binding [cache/*enabled* true]
      (with-redefs [items/current-items (constantly rows)
                    store/get-entity (fn [_ id]
                                       (if-let [record (get present id)]
                                         {:ok record} {:error {:error/category :missing}}))]
        (let [fresh (writer/inventory (assoc c :graph-store (Object.)) nil)]
          (is (= ["M-a" "M-b"] fresh (writer/inventory c nil)))
          (is (= fresh (writer/inventory c nil)))
          (is (= [{:query/type :records-by-ids :record-ids ids}] @calls)))
        (cache/bump-epoch!)
        (let [complete @reply]
          (doseq [bad [(update complete :results pop)
                       (assoc complete :truncated? true)
                       (assoc-in complete [:results 0 :record] (first records))
                       (assoc-in complete [:results 0 :status] :refused)
                       (assoc-in complete [:results 0 :record-id] (first ids))
                       (assoc complete :status :stale-index)]]
            (reset! reply bad)
            (is (thrown? clojure.lang.ExceptionInfo (writer/inventory c nil))))
          (reset! reply complete)
          (is (= ["M-a" "M-b"] (writer/inventory c nil)))
          ;; Five ordinary refusals, five stale-index attempts, then recovery.
          (is (= 12 (count @calls))))))))

(deftest evidence-authority-quote-roles-and-unavailable
  (let [text "🈸 猴\n>>> M-toy\n>>>\nM-toy"
        c (assoc cfg :read-evidence (fn [_] {:evidence/body {:text text}}))
        plan (writer/plan-field c (assoc turn :source_text "QUOTE M-toy") :source_text)
        ref (:reference plan)]
    (is (= "futon1b/evidence" (:store/id ref)))
    (is (= "toy-evidence/body/text" (:record/id ref)))
    (is (= text (:text plan)))
    (is (= [:quoted :mentioned] (mapv #(get-in % [:asserted-content :mention/role]) (:mentions plan))))
    (is (= [[8 13] [18 23]] (mapv #(get-in % [:asserted-content :mention/range]) (:mentions plan))))
    (with-redefs [http/append-batch! (fn [& _] (throw (AssertionError. "unavailable evidence wrote")))]
      (is (= {:mentions 0 :requests 0}
             (writer/write-turn-mentions! (assoc cfg :read-evidence (fn [_] (throw (Exception. "missing")))) turn :source_text))))))

(deftest reply-keeps-its-exact-turn-field-reference
  (let [p (writer/plan-field cfg (assoc turn :reply_text "M-toy") :reply_text)]
    (is (= "futon3c/turns" (get-in p [:reference :store/id])))
    (is (= "turn-toy/reply_text" (get-in p [:reference :record/id])))
    (is (= "M-toy" (:text p)))))

(deftest typed-reader-joins-both-turn-fields-through-reverse-index
  (let [t (assoc turn :reply_text "M-toy")
        plans (mapv #(writer/plan-field cfg t %) [:source_text :reply_text])
        mentions (mapv first (map :mentions plans))
        item (records/make-clusion {:type-revision [:workplan/item 1] :endpoints []
                                    :asserted-content {:item/id "M-toy"}})
        by-id (into {(:id item) item} (map (juxt :id identity)) mentions)]
    (with-redefs [store/bounded-query!
                  (fn [_ q]
                    {:ok {:status :ok :truncated? false
                          :edge-ids (->> mentions
                                         (filter #(= (:endpoint-id q)
                                                     (get-in % [:endpoints 1 :target :ref/id])))
                                         (mapv :id))}})
                  store/get-entity (fn [_ id] {:ok (get by-id id)})]
      (let [result (writer/read-turn-mentions cfg t)]
        (is (= 2 (count (:mentions result))))
        (is (= ["M-toy"] (:item-ids result)))))
    (with-redefs [store/bounded-query! (fn [& _] {:ok {:status :ok :truncated? false :edge-ids []}})]
      (is (= {:pending :mentions-not-written}
             (writer/read-turn-mentions cfg t))))))
