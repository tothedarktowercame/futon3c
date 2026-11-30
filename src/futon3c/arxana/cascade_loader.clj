(ns futon3c.arxana.cascade-loader
  "E-kimi-task-473: load a prepared cascade capability file (EDN) as immutable
  Arxana records through the Arxana write service.  Dry-run by default: without
  --write nothing is sent.  Follows futon3c.arxana.lexicon-loader.

  Input shape (see E-kimi-task-473):
    {:as-of \"2026-11-30T00:00:00.000Z\"
     :producer \"cascade capability load v1\"
     :populations  [{:id ... :title ...}]
     :capabilities [{:id ... :title ... :statement ... :kind ...}]
     :of        [{:capability ... :population ...} {:capability ... :entity ...}]
     :enlarges  [{:from ... :to ... :sign :plus|:minus :note ...}]
     :builds    [{:item ... :capability ... :source ...}]
     :witnesses [{:capability ... :record ... :on ... :shows ...}]   ; optional
     :existing-capabilities [ids]  :existing-populations [ids]         ; optional: already stored
     :attest [{:capability|:population id :method \"my/method\" ...}]}   ; optional

  A witness row becomes one attestation on its capability, method id
  cascade/witness: one recorded instance of the capability in use.

  Nodes are written before links because the link types refuse an endpoint
  that is not yet stored (futon3c.arxana.write/validate-composite!).  Lexicon
  entities and workplan items are NOT written here; only their content-derived
  ids are computed so links can point at them."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [futon3c.arxana.json :as ajson]
            [futon3c.arxana.records :as records])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers
            HttpResponse$BodyHandlers]))

(def principal-id "cascade/capability-loader")
(def default-base-url "http://127.0.0.1:7094")

;; ---------------------------------------------------------------------------
;; record builders

(defn- clusion [type-revision endpoints content]
  (records/make-clusion {:type-revision type-revision
                         :endpoints endpoints
                         :asserted-content content}))

(defn- population-record [id]
  (clusion [:cascade/population 1] [] {:population/id id}))

(defn- capability-record [id]
  (clusion [:cascade/capability 1] [] {:capability/id id}))

(defn- entity-record
  "A :lexicon/entity 1 clusion from a slug, exactly as lexicon_loader's entity."
  [slug]
  (clusion [:lexicon/entity 1] [] {:entity/slug slug}))

(defn- item-record
  "A :workplan/item 1 clusion from an id, as item_inventory's item-record."
  [id]
  (clusion [:workplan/item 1] [] {:item/id id}))

(defn- endpoint [role record]
  {:role role :kind :clusion :target {:clusion/id (:id record)}})

(defn- attestation [subject producer method as-of content]
  (records/make-attestation
   (cond-> {:subject-clusion-id (:id subject) :producer producer :basis :model
            :method {:id method :version 1} :standing :unverified
            :coverage :complete :content content}
     as-of (assoc :event-time as-of))))

;; ---------------------------------------------------------------------------
;; check

(defn- duplicates [rows]
  (let [dup-ids (set (map first (filter #(> (val %) 1) (frequencies (map :id rows)))))]
    (filter #(contains? dup-ids (:id %)) rows)))

(defn check
  "Problems findable before anything is sent.  Each problem is a map with
  :problem and the offending row.  plan is only sound when check returns []."
  [input]
  (let [populations (:populations input)
        capabilities (:capabilities input)
        ;; :existing-populations / :existing-capabilities name records already in the
        ;; store: they may be pointed at and attested on, and are not written again.
        pop-ids (into (set (map :id populations)) (:existing-populations input))
        cap-ids (into (set (map :id capabilities)) (:existing-capabilities input))
        missing (fn [rows k] (keep (fn [row] (when-not (k row)
                                               {:problem :missing-key :key k :row row}))
                                   rows))
        unknown (fn [rows k ids] (keep (fn [row] (when (and (k row) (not (contains? ids (k row))))
                                                   {:problem :unknown-endpoint :role k :row row}))
                                       rows))
        dup (fn [rows] (map (fn [row] {:problem :duplicate-id :row row})
                            (duplicates rows)))]
    (vec
     (concat
      (missing populations :id)
      (missing capabilities :id)
      (dup populations)
      (dup capabilities)
      (mapcat (fn [row]
                (concat
                 (missing [row] :capability)
                 (when-not (or (:population row) (:entity row))
                   [{:problem :missing-key :key :population-or-entity :row row}])
                 (unknown [row] :capability cap-ids)
                 (when (:population row)
                   (unknown [row] :population pop-ids))))
              (:of input))
      (mapcat (fn [row]
                (concat
                 (mapcat #(missing [row] %) [:from :to])
                 (mapcat #(unknown [row] % cap-ids) [:from :to])
                 (if-not (:sign row)
                   [{:problem :missing-key :key :sign :row row}]
                   (when-not (#{:plus :minus} (:sign row))
                     [{:problem :invalid-sign :row row}]))))
              (:enlarges input))
      (mapcat (fn [row]
                (concat (missing [row] :item)
                        (missing [row] :capability)
                        (unknown [row] :capability cap-ids)))
              (:builds input))
      ;; A witness is one recorded instance of a capability in use: it must say
      ;; which capability, where the record is, and when.
      (mapcat (fn [row]
                (concat (mapcat #(missing [row] %) [:capability :record :on])
                        (unknown [row] :capability cap-ids)))
              (:witnesses input))
      ;; A further attestation, under its own method id, on a capability or a
      ;; population. Its own method keeps it from replacing the record's card.
      (mapcat (fn [row]
                (concat (missing [row] :method)
                        (when-not (or (:capability row) (:population row))
                          [{:problem :missing-key :key :capability-or-population :row row}])
                        (when (#{"cascade/capability-card" "cascade/population-card"} (:method row))
                          [{:problem :card-method-not-allowed :row row}])
                        (unknown [row] :capability cap-ids)
                        (unknown [row] :population pop-ids)))
              (:attest input))))))

;; ---------------------------------------------------------------------------
;; plan

(defn- link-record
  "The clusion for one link row, plus its extra keys (empty map when none)."
  [row cap-by-id pop-by-id]
  (cond
    (contains? row :sign)
    [(clusion [:cascade/enlarges 1]
              [(endpoint :from (cap-by-id (:from row)))
               (endpoint :to (cap-by-id (:to row)))]
              {:sign (:sign row)})
     (dissoc row :from :to :sign)]

    (contains? row :item)
    [(clusion [:cascade/builds 1]
              [(endpoint :item (item-record (:item row)))
               (endpoint :capability (cap-by-id (:capability row)))]
              {})
     (dissoc row :item :capability)]

    :else
    [(clusion [:cascade/of 1]
              [(endpoint :capability (cap-by-id (:capability row)))
               (endpoint :of (if (:population row)
                               (pop-by-id (:population row))
                               (entity-record (:entity row))))]
              {})
     (dissoc row :capability :population :entity)]))

(defn plan
  "The ordered records to write for a checked input: population and capability
  clusions first, then link clusions, then all attestations.  Exact duplicate
  records (same content-derived id) are written once.  Returns {:records [...]}
  where each entry is {:kind :clusion|:attestation :record record}."
  [input]
  (let [producer (:producer input)
        as-of (:as-of input)
        cap-by-id (into {} (map (fn [id] [id (capability-record id)])
                                (concat (map :id (:capabilities input)) (:existing-capabilities input))))
        pop-by-id (into {} (map (fn [id] [id (population-record id)])
                                (concat (map :id (:populations input)) (:existing-populations input))))
        ;; only the nodes this file declares are written; existing ones are pointed at
        node-clusions (concat (map pop-by-id (sort (map :id (:populations input))))
                              (map cap-by-id (sort (map :id (:capabilities input)))))
        node-attestations (concat
                           (map (fn [row]
                                  (attestation (pop-by-id (:id row)) producer
                                               "cascade/population-card" as-of
                                               (dissoc row :id)))
                                (:populations input))
                           (map (fn [row]
                                  (attestation (cap-by-id (:id row)) producer
                                               "cascade/capability-card" as-of
                                               (dissoc row :id)))
                                (:capabilities input)))
        link-rows (concat (:of input) (:enlarges input) (:builds input))
        links (map #(link-record % cap-by-id pop-by-id) link-rows)
        link-clusions (map first links)
        link-attestations (keep (fn [[link extras]]
                                  (when (seq extras)
                                    (attestation link producer "cascade/link-source"
                                                 as-of extras)))
                                links)
        witness-attestations (map (fn [row]
                                    (attestation (cap-by-id (:capability row)) producer
                                                 "cascade/witness" as-of
                                                 (dissoc row :capability)))
                                  (:witnesses input))
        records (concat (map (fn [r] {:kind :clusion :record r}) node-clusions)
                        (map (fn [r] {:kind :clusion :record r}) link-clusions)
                        (map (fn [r] {:kind :attestation :record r})
                             (concat node-attestations link-attestations
                                     witness-attestations
                                     (map (fn [row]
                                            (attestation (if (:capability row)
                                                           (cap-by-id (:capability row))
                                                           (pop-by-id (:population row)))
                                                         producer (:method row) as-of
                                                         (dissoc row :capability :population :method)))
                                          (:attest input)))))
        priority (fn [{:keys [kind record]}]
                   (if (= kind :attestation) 2
                       (case (first (:type-revision record))
                         (:cascade/population :cascade/capability) 0
                         1)))
        deduped (vals (into {} (map (juxt #(get-in % [:record :id]) identity) records)))]
    {:records (vec (sort-by (juxt priority #(get-in % [:record :id])) deduped))}))

;; ---------------------------------------------------------------------------
;; materialise

(defn- request [run-id {:keys [kind record]}]
  {:protocol/version "arxana.v1" :message/id (str "cascade-loader:" run-id ":" (:id record))
   :principal/id principal-id
   :operation (if (= kind :attestation) :evidence/append :clusion/assert)
   :body {:record record}})

(defn- node-record?
  "Population/capability clusions: a failure here stops the load before any
  link is sent."
  [{:keys [kind record]}]
  (and (= kind :clusion)
       (contains? #{:cascade/population :cascade/capability}
                  (first (:type-revision record)))))

(defn materialise!
  "Write the planned records through dispatch!.  Runs check first: problems
  mean nothing is dispatched.  Stops at the first failure among the node
  writes; link/attestation failures are collected.  Returns {:counts {...}
  :failures [...]}."
  [dispatch! input]
  (let [problems (check input)]
    (if (seq problems)
      {:problems problems :counts {:records/planned 0 :records/created 0} :failures []}
      (let [{:keys [records]} (plan input)
            nodes (filter node-record? records)
            rest-records (remove node-record? records)
            run-id (random-uuid)
            node-responses (reduce (fn [acc x]
                                     (let [r (dispatch! (request run-id x))]
                                       (if (:error r)
                                         (reduced (conj acc [x r]))
                                         (conj acc [x r]))))
                                   [] nodes)]
        (if (some (comp :error second) node-responses)
          {:problems []
           :counts {:records/planned (count records)
                    :records/created (count (filter #(true? (get-in % [1 :ok :created?]))
                                                    node-responses))}
           :failures (mapv (fn [[x r]] {:record/id (get-in x [:record :id])
                                        :error (:error r)})
                           (filter (comp :error second) node-responses))}
          (let [rest-responses (mapv (fn [x] [x (dispatch! (request run-id x))])
                                     rest-records)
                responses (into node-responses rest-responses)
                created (count (filter #(true? (get-in % [1 :ok :created?])) responses))
                planned-by-type (frequencies
                                 (map (fn [{:keys [kind record]}]
                                        (if (= kind :attestation)
                                          :attestations
                                          (:type-revision record)))
                                      records))
                created-by-type (frequencies
                                 (map (fn [[x _]]
                                        (if (= (:kind x) :attestation)
                                          :attestations
                                          (get-in x [:record :type-revision])))
                                      (filter #(true? (get-in % [1 :ok :created?])) responses)))]
            {:problems []
             :counts {:records/planned (count records)
                      :records/created created
                      :planned-by-type planned-by-type
                      :created-by-type created-by-type}
             :failures (mapv (fn [[x r]] {:record/id (get-in x [:record :id])
                                          :error (:error r)})
                             (filter (comp :error second) rest-responses))}))))))

;; ---------------------------------------------------------------------------
;; main

(defn http-dispatch [base-url]
  (let [client (HttpClient/newHttpClient)
        endpoint (str (str/replace base-url #"/$" "") "/arxana/v1")]
    (fn [message]
      (let [req (-> (HttpRequest/newBuilder (URI/create endpoint))
                    (.header "Content-Type" "application/json")
                    (.POST (HttpRequest$BodyPublishers/ofString (ajson/encode message)))
                    .build)
            response (.send client req (HttpResponse$BodyHandlers/ofString))]
        (when-not (<= 200 (.statusCode response) 299)
          (throw (ex-info "Arxana HTTP request failed" {:status (.statusCode response)})))
        (ajson/decode (.body response))))))

(defn -main [& args]
  (let [[input-file & flags] args
        write? (some #{"--write"} flags)
        base-url (first (remove #{"--write"} flags))
        input (edn/read-string (slurp input-file))
        problems (check input)]
    (if-not write?
      (do (println "dry run; nothing is sent")
          (println (pr-str {:problems problems
                            :counts (when (empty? problems)
                                      (let [{:keys [records]} (plan input)]
                                        {:records/planned (count records)
                                         :planned-by-type
                                         (frequencies
                                          (map (fn [{:keys [kind record]}]
                                                 (if (= kind :attestation)
                                                   :attestations
                                                   (:type-revision record)))
                                               records))}))}))
          (when (seq problems) (System/exit 1)))
      (let [report (materialise! (http-dispatch (or base-url default-base-url)) input)]
        (println (pr-str report))
        (when (or (seq (:problems report)) (seq (:failures report)))
          (System/exit 1))))))
