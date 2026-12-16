(ns futon3c.arxana.pattern-feedback
  "猴's immutable link from a settled fixed-form pattern-use report to the
   focus, operator turn, and exact pattern revision that the report judged."
  (:require [futon3c.arxana.pattern-proposals :as proposals]
            [futon3c.arxana.records :as records]
            [futon3c.arxana.store-http :as http]
            [futon3c.arxana.turn-mention-writer :as mentions]
            [futon3c.circus.hou-store :as hou-store]))

(defn default-config [] (hou-store/default-config))

(defn- shown-render [turn pattern]
  (last (filter (fn [render]
                  (or (= pattern (some-> render :shown_text :pattern str))
                      (some #(= pattern (some-> % :pattern str))
                            (:shown_candidates render))))
                (:proposed_patterns turn))))

(defn- shown-reference [render pattern]
  (or (when (= pattern (some-> render :shown_text :pattern str))
        (:shown_text render))
      (first (filter #(= pattern (some-> % :pattern str))
                     (:shown_candidates render)))))

(defn- shown-ranking [render pattern]
  (first (filter #(= pattern (some-> (:id %) str)) (:ranked render))))

(defn plan
  "Build one feedback clusion and parser attestation, or a typed pending/refusal.
   Only a fixed-form use of the pattern whose text was shown is evidence."
  [cfg turn]
  (let [use (:pattern_use turn)
        pattern (some-> (:pattern use) str)
        render (shown-render turn pattern)
        shown (shown-reference render pattern)
        focus (last (:headers (hou-store/headers-for-turn cfg turn)))
        turn-ref (:reference (mentions/field-evidence cfg turn :source_text))
        library (or (:pattern-library cfg) proposals/default-library)
        pattern-ref (when (and pattern (:sha256 shown) (:path shown))
                      (records/make-external-reference
                       {:ref/kind :pattern-file :store/id pattern
                        :store/endpoint library :record/id (:path shown)
                        :schema/authority :futon3/pattern-library
                        :valid-time "content-addressed"
                        :revision/digest (:sha256 shown)}))]
    (cond
      (not= "line" (:source use)) {:pending :pattern-use-unavailable}
      (nil? render) {:failed :shown-pattern-mismatch}
      (nil? focus) {:pending :focus-header-absent}
      (nil? turn-ref) {:pending :operator-evidence-unavailable}
      (nil? pattern-ref) {:failed :pattern-reference-unavailable}
      :else
      (let [lu (:lu_ranked turn)
            ranking (shown-ranking render pattern)
            feedback (records/make-clusion
                      {:type-revision [:pattern/feedback 2]
                       :endpoints [{:role :focus :kind :clusion
                                    :target {:clusion/id (:id focus)}}
                                   {:role :turn :kind :external-ref
                                    :target {:ref/id (:id turn-ref)}}
                                   {:role :pattern :kind :external-ref
                                    :target {:ref/id (:id pattern-ref)}}]
                       :asserted-content
                       {:pattern-id pattern
                        :outcome (:outcome use)
                        :rejection-kind (:rejection_kind use)
                        :text (:text use)
                        :shown-source (:shown_source render)
                        :candidate-ids (vec (or (map :id (:ranked render))
                                                (:candidate_ids lu) []))
                        :shown-rank (:rank ranking)
                        :shown-score (:score ranking)
                        :at (:at use)}})
            att (records/make-attestation
                 {:subject-clusion-id (:id feedback) :producer "猴"
                  :basis :parser :standing :verified :coverage :complete
                  :method {:name :fixed-form-pattern-use :version 1}
                  :content {:turn-id (:id turn) :at (:at use)}
                  :source-refs [{:evidence/id (:evidence_id turn)}]})]
        {:feedback feedback
         :rows [{:operation :external-reference/assert :record turn-ref}
                {:operation :external-reference/assert :record pattern-ref}
                {:operation :clusion/assert :record feedback}
                {:operation :evidence/append :record att}]}))))

(defn write! [cfg turn]
  (let [{:keys [rows feedback] :as p} (plan cfg turn)]
    (if-not rows p
      (let [result (http/append-batch!
                    (:graph-store cfg) (str "pattern-feedback/" (:id feedback)) rows)]
        (if (:ok result)
          {:written (:id feedback)}
          {:failed :feedback-write-refused})))))
