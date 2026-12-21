(ns futon3c.cascade.store-links-test
  "R1 and selection reading Cascade Live's links from the store (Joe,
  2026-11-30): a fake store answers the five queries store-links asks
  (:type-census, :records-by-type, :role-reverse, :records-by-ids,
  :attestations) from an in-memory set of records shaped as
  futon3c.arxana.cascade-loader writes them. Temp dirs only."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [futon3c.cascade.live-r1 :as live-r1]
            [futon3c.cascade.store-links :as sl])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

;; ---------------------------------------------------------------- a fake store

(defn- cid [kind x] (str "arxana:clusion:sha256:" kind "-" x))

(defn- node [t k v] {:id (cid (subs (str t) 1) v) :type-revision [t 1] :endpoints [] :asserted-content {k v}})

(defn- edge [t roles content]
  {:id (cid (subs (str t) 1) (pr-str roles)) :type-revision [t 1] :asserted-content content
   :endpoints (mapv (fn [[role target]] {:kind :clusion :role role :target {:clusion/id target}}) roles)})

(defn- cap [c] (cid "cascade/capability" c))
(defn- item [i] (cid "workplan/item" i))

(defn- store
  "Records for: populations P1 (people who run the stack) and P2; capabilities B01 (of P2),
  R-K7 (of P1), K7 (of a lexicon entity), K12 (of nothing), K3; links K7 -plus-> R-K7,
  K3 -minus-> B01, K3 -plus-> K7 (not a target); builds per `builds`; one witness on R-K7."
  [builds]
  (let [caps (map #(node :cascade/capability :capability/id %) ["B01" "R-K7" "K7" "K12" "K3"])
        pops (map #(node :cascade/population :population/id %) ["P1" "P2"])
        items (map #(node :workplan/item :item/id %) (distinct (map first builds)))
        of [(edge :cascade/of [[:capability (cap "B01")] [:of (cid "cascade/population" "P2")]] {})
            (edge :cascade/of [[:capability (cap "R-K7")] [:of (cid "cascade/population" "P1")]] {})
            (edge :cascade/of [[:capability (cap "K7")] [:of (cid "lexicon/entity" "futon1b")]] {})]
        enl [(edge :cascade/enlarges [[:from (cap "K7")] [:to (cap "R-K7")]] {:sign :plus})
             (edge :cascade/enlarges [[:from (cap "K3")] [:to (cap "B01")]] {:sign :minus})
             (edge :cascade/enlarges [[:from (cap "K3")] [:to (cap "K7")]] {:sign :plus})]
        bl (map (fn [[i c]] (edge :cascade/builds [[:item (item i)] [:capability (cap c)]] {})) builds)
        att {:id "att-w1" :subject-clusion-id (cap "R-K7") :method {:id "cascade/witness" :version 1}
             :event-time "2026-11-30T12:00:00Z" :content {:shows "a member did it"}}
        other {:id "att-c1" :subject-clusion-id (cap "R-K7") :method {:id "cascade/capability-card" :version 1}
               :event-time "2026-11-30T11:00:00Z" :content {}}]
    {:records (concat caps pops items of enl bl) :attestations [att other]}))

(defn- fake-ask
  "A query fn over (store builds). opts: :census-extra {type n} added to the census
  counts (a store that holds fewer than it counts), :page n (records-by-type page),
  :calls atom (query types asked, in order), :down? (every query throws)."
  [builds & {:keys [census-extra page calls down?] :or {page 200}}]
  (let [{:keys [records attestations]} (store builds)
        by-id (into {} (map (juxt :id identity)) (concat records attestations))
        of-type (fn [t] (filter #(= [t 1] (:type-revision %)) records))]
    (fn [q]
      (when calls (swap! calls conj (:query/type q)))
      (when down? (throw (ex-info "down" {:type :store-unread})))
      (case (:query/type q)
        :type-census {:status :ok
                      :types (for [t sl/link-types]
                               {:type-revision [t 1] :count (+ (count (of-type t)) (get census-extra t 0))})}
        :records-by-type (let [rs (of-type (first (:type-revision q)))]
                           {:status :ok :records (vec (take page rs)) :truncated? (> (count rs) page)})
        :role-reverse (let [ids (->> (of-type (first (:edge-type q)))
                                     (filter #(some (fn [e] (and (= (:endpoint-role q) (:role e))
                                                                 (= (:endpoint-id q) (get-in e [:target :clusion/id]))))
                                                    (:endpoints %)))
                                     (map :id))]
                        {:status :ok :total (count ids) :truncated? (> (count ids) (:limit q))
                         :edge-ids (vec (take (:limit q) ids))})
        :records-by-ids {:status :ok
                         :results (vec (for [i (:record-ids q)]
                                         (if-let [r (by-id i)] {:status :ok :record-id i :record r}
                                                 {:status :missing :record-id i})))}
        :attestations {:status :ok
                       :attestation-ids (vec (keep #(when (= (:subject-id q) (:subject-clusion-id %)) (:id %))
                                                   attestations))}))))

(def builds-fixture
  [["M-direct" "B01"]      ; builds a target directly
   ["M-store" "K7"]        ; K7 -plus-> R-K7
   ["M-measure" "K12"]     ; K12 enlarges nothing
   ["M-chain" "K3"]        ; K3 -minus-> B01 (not plus), K3 -plus-> K7 (not a target): one step only
   ["M-both" "B01"] ["M-both" "K7"]])

;; ---------------------------------------------------------------- tests

(deftest store-url-precedence
  (is (= "https://substrate.example/api/alpha/arxana/query"
         (sl/configured-url {"FUTON_SUBSTRATE_URL" "https://substrate.example/"
                             "FUTON1B_URL" "https://futon1b.example"})))
  (is (= "https://futon1b.example/api/alpha/arxana/query"
         (sl/configured-url {"FUTON1B_URL" "https://futon1b.example/"})))
  (is (= "http://localhost:7073/api/alpha/arxana/query"
         (sl/configured-url {})))
  (is (= "https://futon1b.example/api/alpha/arxana/query"
         (sl/configured-url {"FUTON_SUBSTRATE_URL" "" "FUTON1B_URL" "https://futon1b.example"}))))

(deftest read-graph-resolves-names
  (let [g (sl/read-graph (fake-ask builds-fixture))]
    (is (= :ok (:status g)))
    (is (= #{"B01" "R-K7"} (set (:targets g))) "targets: capabilities of a population, not of an entity")
    (is (= {:populations ["P2"]} (get-in g [:of "B01"])))
    (is (= {:entities 1} (get-in g [:of "K7"])))
    (is (= 6 (count (:builds g))))
    (is (some #{{:item "M-store" :capability "K7"}} (:builds g)))
    (is (= ["att-w1"] (mapv :id (get-in g [:witnesses "R-K7"])))
        "only cascade/witness attestations are witnesses")))

(deftest item-paths-from-the-store
  (let [paths (sl/item-paths (sl/read-graph (fake-ask builds-fixture)))]
    (is (= {:benefits ["B01"] :via [{:via :builds :target "capability:B01"}]} (paths "m-direct")))
    (is (= {:benefits ["R-K7"] :via [{:via :enlarges :target "capability:K7" :to "capability:R-K7"}]}
           (paths "m-store")))
    (is (= {:capability-without-population ["K12"]} (paths "m-measure"))
        "typed absence: the item builds a capability that enlarges nothing")
    (is (= {:capability-without-population ["K3"]} (paths "m-chain"))
        "a :minus link and a link to a non-target are not paths")
    (is (= ["B01" "R-K7"] (:benefits (paths "m-both"))))))

(deftest an-incomplete-read-is-not-a-partial-answer
  (testing "the census counts one more builds link than the store gives back"
    (let [g (sl/read-graph (fake-ask builds-fixture :census-extra {:cascade/builds 1}))]
      (is (= :incomplete (:status g)))
      (is (= [{:type :cascade/builds :census 7 :held 6}] (:why g)))))
  (testing "a type larger than one records-by-type page"
    (let [g (sl/read-graph (fake-ask builds-fixture :page 2))]
      (is (= :incomplete (:status g)))
      (is (some #(= :more-than-one-page (:reason %)) (:why g)))))
  (testing "a store that does not answer"
    (is (= :store-unread (:status (sl/read-graph (fake-ask builds-fixture :down? true)))))))

(defn- temp-dir []
  (str (Files/createTempDirectory "store-links-test" (into-array FileAttribute []))))

(defn- r1-opts
  "live-r1 opts over a temp records dir (empty), an A table with a witness row, and a
  seed + link file that disagree with the store (the store must win)."
  [ask]
  (let [root (temp-dir) records (io/file root "records")]
    (.mkdirs records)
    (spit (io/file root "A.edn")
          (pr-str {"capability witnessed" {:axis :avail :value :capability :r 3/4 :calibration :placeholder}}))
    (spit (io/file root "seed.edn") (pr-str {:cards [{:id "B01" :sources ["M-seed-only"]}]}))
    {:ask ask :records-dir (str records) :a-path (str (io/file root "A.edn"))
     :seed-path (str (io/file root "seed.edn"))
     :decisions-path (str (io/file root "none.json")) :reasons-path (str (io/file root "none.json"))}))

(deftest r1-answers-for-the-store-targets
  (live-r1/reset-graph!) (live-r1/reset-cache!)
  (let [opts (r1-opts (fake-ask builds-fixture))
        res (live-r1/answers opts)]
    (is (= :ok (:status res)))
    (is (= :store (:targets-from res)))
    (is (= #{"B01" "R-K7"} (set (keys (:benefits res)))) "R1 answers for the targets, not the seed cards")
    (is (= ["att-w1"] (get-in res [:benefits "R-K7" :used])) "a witness is read through its A row")
    ;; one reading at r = 3/4 on avail=capability: 6 states x 3/4 against 9 x 1/4 -> 2/3
    (is (= 2/3 (get-in res [:benefits "R-K7" :marginals :avail :capability])))
    (is (= 2/5 (get-in res [:benefits "B01" :marginals :avail :capability])) "no reading: uniform 6/15")
    (live-r1/reset-graph!) (live-r1/reset-cache!)
    (is (= {:status :linked :benefits ["B01" "R-K7"] :below (- 1 (* 2/5 2/3))}
           (select-keys (live-r1/item-r1 "M-both" opts) [:status :benefits :below])))
    (is (= {:capability-without-population ["K12"]} (:why (live-r1/item-r1 "M-measure" opts))))
    (is (= {:no-row true} (:why (live-r1/item-r1 "M-seed-only" opts)))
        "a link only the seed file has is not read: the store is the source")))

(deftest r1-refuses-when-the-store-is-unread
  (live-r1/reset-graph!) (live-r1/reset-cache!)
  (let [opts (r1-opts (fake-ask builds-fixture :down? true))]
    (is (= {:status :refused :reason :links-unread}
           (select-keys (live-r1/item-r1 "M-direct" opts) [:status :reason])))
    (is (= :links-unread (:status (live-r1/answers opts))))
    (is (thrown? clojure.lang.ExceptionInfo (live-r1/item-paths opts))
        "callers that walk the paths fail loudly, never see an empty map"))
  (live-r1/reset-graph!) (live-r1/reset-cache!)
  (let [opts (r1-opts (fake-ask builds-fixture :census-extra {:cascade/builds 1}))]
    (is (= :links-unread (:reason (live-r1/item-r1 "M-direct" opts))) "incomplete refuses too"))
  (live-r1/reset-graph!) (live-r1/reset-cache!))

(deftest one-click-reads-the-store-once
  (testing "selection asks item-r1 per item; the graph is read once, then the census is not
            asked again inside graph-check-ms"
    (live-r1/reset-graph!) (live-r1/reset-cache!)
    (let [calls (atom [])
          opts (r1-opts (fake-ask builds-fixture :calls calls))]
      (doseq [i ["M-direct" "M-store" "M-measure" "M-both" "M-nobody"]]
        (live-r1/item-r1 i opts))
      (is (= 1 (count (filter #{:type-census} @calls))))
      (is (= 5 (count (filter #{:role-reverse} @calls))) "one role-reverse per capability, once"))
    (live-r1/reset-graph!) (live-r1/reset-cache!)))
