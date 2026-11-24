(ns futon3c.arxana.workplan-backlinks
  "Small exact-form backlink index. Search is a build input, never a page read."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [futon3c.arxana.records :as records])
  (:import [java.security MessageDigest]
           [java.math BigInteger]
           [java.util.regex Pattern]))

(def default-rules "resources/arxana/workplan/entity-backlink-rules.edn")
(def default-index "data/arxana/workplan/backlinks/entity-backlinks.edn")

(defn read-rules ([] (read-rules default-rules)) ([p] (edn/read-string (slurp p))))
(defn- sha256 [s]
  (format "%064x" (BigInteger. 1 (.digest (doto (MessageDigest/getInstance "SHA-256")
                                            (.update (.getBytes (str s) "UTF-8")))))))
(defn rule-records [rules]
  (mapv (fn [{:keys [entity/slug forms] as-of :rule/as-of}]
          (let [entity (records/make-clusion {:type-revision [:lexicon/entity 1] :endpoints []
                                               :asserted-content {:entity/slug slug}})
                rule (records/make-clusion {:type-revision [:workplan/entity-match-rule 1]
                                             :endpoints [{:role :entity :kind :clusion :target {:clusion/id (:id entity)}}]
                                             :asserted-content {:rule/id (str "entity-forms/" slug)}})
                ;; Readers take the newest forms attestation, and the index orders
                ;; attestations by event time, then by id.  Undated attestations all
                ;; tie at "", so "newest" fell to hash order (claude-14, 2026-11-24:
                ;; a disabled form could lose to the older enabled one).  A rule entry
                ;; that changes forms carries :rule/as-of (ISO milliseconds, e.g.
                ;; "2026-11-24T21:45:00.000Z": futon1b refuses other widths), which dates it.
                att (records/make-attestation (cond-> {:subject-clusion-id (:id rule) :producer "workplan/backlink-rules"
                                                       :basis :human :method {:id "workplan/entity-forms" :version 1}
                                                       :standing :verified :coverage :complete
                                                       :content {:entity/slug slug :forms forms :rule/revision 1}}
                                                as-of (assoc :event-time as-of)))
                catalog (records/make-clusion {:type-revision [:workplan/catalog 1] :endpoints []
                                                  :asserted-content {:catalog/id "entity-match-rules"}})
                member (records/make-clusion {:type-revision [:workplan/entity-rule-member 1]
                                                :endpoints [{:role :catalog :kind :clusion :target {:clusion/id (:id catalog)}}
                                                            {:role :rule :kind :clusion :target {:clusion/id (:id rule)}}]
                                                :asserted-content {}})]
            {:catalog catalog :entity entity :rule rule :member member :attestation att})) (:rules rules)))

(defn materialise-rules! [dispatch! rules]
  (mapv (fn [{:keys [catalog entity rule member attestation]}]
          ;; The entity may be named by no workplan item (kangaroo-pouch is
          ;; not), so the rule's endpoint target is asserted here too;
          ;; assert is idempotent for entities the workplan load wrote.
          [(dispatch! {:protocol/version "arxana.v1" :message/id (str "backlink-catalog:" (:id catalog))
                       :operation :clusion/assert :principal/id "workplan/backlink-builder" :body {:record catalog}})
           (dispatch! {:protocol/version "arxana.v1" :message/id (str "backlink-entity:" (:id entity))
                       :operation :clusion/assert :principal/id "workplan/backlink-builder" :body {:record entity}})
           (dispatch! {:protocol/version "arxana.v1" :message/id (str "backlink-rule:" (:id rule))
                       :operation :clusion/assert :principal/id "workplan/backlink-builder" :body {:record rule}})
           (dispatch! {:protocol/version "arxana.v1" :message/id (str "backlink-member:" (:id member))
                       :operation :clusion/assert :principal/id "workplan/backlink-builder" :body {:record member}})
           (dispatch! {:protocol/version "arxana.v1" :message/id (str "backlink-rule-att:" (:id attestation))
                       :operation :evidence/append :principal/id "workplan/backlink-builder" :body {:record attestation}})])
        (rule-records rules)))

(defn- whole-word-pattern [form]
  (re-pattern (str "(?<![\\p{L}\\p{N}_])" (Pattern/quote form) "(?![\\p{L}\\p{N}_])")))
(defn- cp [^String s n] (.codePointCount s 0 n))
(defn- cp-subs [^String s a b]
  (let [start (.offsetByCodePoints s 0 a) end (.offsetByCodePoints s 0 b)]
    (.substring s start end)))
(defn- occurrences [^String text form]
  (let [m (re-matcher (whole-word-pattern form) text)]
    (loop [out []]
      (if (.find m) (recur (conj out [(cp text (.start m)) (cp text (.end m))])) out))))

(defn build-index
  "Pure builder over recorded text-search responses (maps by exact form)."
  [rules responses]
  (let [enabled (for [{:keys [entity/slug forms]} (:rules rules)
                      {:keys [form/text enabled?]} forms :when enabled?]
                  [slug text])
        rows (for [[slug form] enabled
                   :let [response (get responses form)]
                   result (:results response)
                   :let [entry (:entry result) body (:evidence/body entry)
                         text (:text body) ranges (occurrences (or text "") form)]
                   :when (seq ranges)
                   range ranges]
               {:entity/slug slug :form form :evidence/id (:evidence/id entry)
                :role (:role body) :session/id (or (:session-id body) (:evidence/session-id entry))
                :time (or (:at body) (:evidence/at entry)) :codepoint-range range
                :snippet (let [[a b] range n (.codePointCount ^String text 0 (.length ^String text))
                               lo (max 0 (- a 45)) hi (min n (+ b 45))]
                           (cp-subs text lo hi))})
        stats (into {} (for [[slug form] enabled :let [rs (:results (get responses form))
                                                       kept (filter #(seq (occurrences (get-in % [:entry :evidence/body :text] "") form)) rs)]]
                         [form {:entity/slug slug :hits (count rs) :kept (count kept)
                                :dropped/metadata-only (- (count rs) (count kept))
                                :occurrences (reduce + (map #(count (occurrences (get-in % [:entry :evidence/body :text] "") form)) kept))}]))
        as-of (into (sorted-set) (keep #(get-in responses [% :index-as-of]) (map second enabled)))]
    {:format/version 1 :rules/hash (sha256 (pr-str rules)) :index/as-of (vec as-of)
     :stats stats :backlinks (vec (sort-by (juxt :entity/slug :time :evidence/id :codepoint-range) rows))}))

(defn write-index! [path index]
  (.mkdirs (.getParentFile (io/file path))) (spit path (str (pr-str index) "\n")) index)
(defn recorded-responses [dir]
  (into {} (for [form ["Agency" "Giraffe" "kangaroo" "Kangaroo"]]
             [form (edn/read-string (slurp (str dir "/" form ".json")))])))

(defn- ok! [r] (or (:ok r) (throw (ex-info "public read failed" {:response r}))))
(defn- entity! [read! id] (:record (ok! (read! :entity/get {:entity/id id}))))
(defn- query! [read! body] (ok! (read! :graph/query (assoc body :query/limit 200))))
(defn- reverse-ids [read! type role id]
  (:result/edge-ids (query! read! {:query/type :role-reverse :edge/type type
                                   :endpoint/role role :endpoint/id id :time/order :asc})))
(defn- attestations [read! id]
  (mapv #(entity! read! %) (:result/attestation-ids
                            (query! read! {:query/type :attestations :subject/id id :time/order :asc}))))
(defn- assessments [read! id]
  (:result/assessments (query! read! {:query/type :assessments :subject/id id :time/order :asc})))
(defn- endpoint [record role]
  (get-in (first (filter #(= role (:role %)) (:endpoints record))) [:target :clusion/id]))
(defn- catalog-record []
  (records/make-clusion {:type-revision [:workplan/catalog 1] :endpoints []
                         :asserted-content {:catalog/id "entity-match-rules"}}))
(defn- stored-rules [read!]
  (for [mid (reverse-ids read! [:workplan/entity-rule-member 1] :catalog (:id (catalog-record)))
        :let [m (entity! read! mid) r (entity! read! (endpoint m :rule))
              e (entity! read! (endpoint r :entity)) as (attestations read! (:id r))]]
    {:entity e :rule r :attestations as :member m}))
(defn entity-view [read! index-path {:keys [entity/slug query/limit]}]
  (let [rr (vec (stored-rules read!))
        available (->> rr (map #(get-in % [:entity :asserted-content :entity/slug])) sort vec)]
    (if-not slug
      {:result/status :complete :entities available}
      (let [{:keys [entity rule] rule-atts :attestations} (first (filter #(= slug (get-in % [:entity :asserted-content :entity/slug])) rr))
            introductions (mapv #(let [x (entity! read! %)] {:record x :attestations (attestations read! (:id x))})
                                (reverse-ids read! [:workplan/introduction 1] :entity (:id entity)))
            ;; Prepopulate, let Joe correct (Joe, 11-09: "it would be better if
            ;; we could find a way to prepopulate the graph and let me
            ;; correct it"): a proposed referent counts until Joe's latest
            ;; ruling rejects it.  The index returns assessments newest first
            ;; (it ignores :time/order; futon1b_arxana_index.clj), so the
            ;; latest ruling is `first`.
            referents (mapv (fn [rid] (let [x (entity! read! rid) aa (assessments read! rid)
                                            as (attestations read! rid)
                                            latest (:verdict (first aa))
                                            target-ep (first (filter #(= :target (:role %)) (:endpoints x)))
                                            target-id (get-in target-ep [:target :clusion/id])
                                            target (when target-id (:asserted-content (entity! read! target-id)))]
                                        {:record x :attestations as :assessments aa
                                         :target/slug (or (:entity/slug target)
                                                          (get-in target-ep [:target :ref/id]))
                                         :proposed-by (:producer (last as))
                                         :relation/raw (get-in (last as) [:content :relation/raw])
                                         :review/status (case latest :accepted :accepted :rejected :rejected :proposed)
                                         :effective/accepted? (not= :rejected latest)}))
                            (reverse-ids read! [:workplan/referent 1] :entity (:id entity)))
            ;; An introduced entity is on while it has an accepted referent,
            ;; or while a seeded rule switches its form on: a seed is a
            ;; deliberate definition too (Joe, 2026-11-16, on [[猴]] staying
            ;; dim while Giraffe, seeded, was linked: "Why do I have to treat
            ;; one animal differently from another?").  A seeded rule keeps
            ;; each form's own switch from its latest attestation, so
            ;; switching one form off takes effect.
            referent-ok? (boolean (some :effective/accepted? referents))
            ;; Newest first, as above: the current forms are the first attestation.
            stored-att (first rule-atts)
            index (edn/read-string (slurp index-path)) all (filterv #(= slug (:entity/slug %)) (:backlinks index))
            all (vec (sort-by :time #(compare %2 %1) all)) total (count all) limit (min 200 (max 1 (long (or limit 100))))
            shown (subvec all 0 (min limit total)) truncated? (< limit total)]
        (cond-> {:result/status (if truncated? :truncated :complete) :result/total total
                 :entity entity :rule rule :rule/attestation stored-att
                 :forms/effective (mapv #(assoc % :enabled? (if (seq introductions)
                                                              (or referent-ok? (true? (:enabled? %)))
                                                              (true? (:enabled? %))))
                                        (get-in stored-att [:content :forms]))
                 :introductions introductions :referents referents
                 :backlinks shown :dropped/metadata-only (reduce + (for [[_ s] (:stats index) :when (= slug (:entity/slug s))] (:dropped/metadata-only s)))
                 :index/as-of (:index/as-of index) :record/ids (vec (concat [(:id entity) (:id rule)] (map :id rule-atts)
                                                                            (map #(get-in % [:record :id]) introductions)
                                                                            (map #(get-in % [:record :id]) referents)))}
          truncated? (assoc :result/truncation :limit))))))

(defn entity-rules-view
  "Bounded Sessionista catalogue: every effective form in one projection."
  [read!]
  (let [rules (vec (stored-rules read!))]
    {:result/status :complete
     :result/total (count rules)
     :entities
     (mapv (fn [{:keys [entity] rule-atts :attestations}]
             (let [slug (get-in entity [:asserted-content :entity/slug])
                   introductions (reverse-ids read! [:workplan/introduction 1]
                                              :entity (:id entity))
                   referent-ids (reverse-ids read! [:workplan/referent 1]
                                             :entity (:id entity))
                   referent-ok? (boolean
                                 (some (fn [rid]
                                         (not= :rejected
                                               (:verdict (first (assessments read! rid)))))
                                       referent-ids))
                   forms (get-in (first rule-atts) [:content :forms])]
               {:entity/slug slug
                :introduced-without-referent? (boolean (and (seq introductions)
                                                            (not referent-ok?)
                                                            (not-any? #(true? (:enabled? %)) forms)))
                :forms (mapv (fn [form]
                               {:form/text (:form/text form)
                                :enabled? (if (seq introductions)
                                            (or referent-ok? (true? (:enabled? form)))
                                            (true? (:enabled? form)))})
                             forms)}))
           rules)}))

(defn -main [& [responses-dir output]]
  (let [rules (read-rules) index (build-index rules (recorded-responses (or responses-dir "test/resources/arxana/backlinks")))]
    (write-index! (or output default-index) index)
    (println (pr-str (select-keys index [:rules/hash :index/as-of :stats])))))
