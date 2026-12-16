(ns futon3c.arxana.pattern-rejection-cases
  "Review projection for ordinary and text pattern rejections.

   The turn record is the authority for the operator query and exact rendered
   candidate trace; :pattern_feedback supplies proof that 猴 published the
   linked ruling. Missing scores remain nil and receive an explicit coverage
   count. No diagnosis is inferred from rejection prose."
  (:require [futon3c.xiang.turn-store :as turn-store]))

(def diagnoses
  #{"unreviewed" "reranking-failure" "recall-failure"
    "abstention-failure" "text-defect"})

(defn- matching-render [record pattern]
  (last (filter #(or (= pattern (get-in % [:shown_text :pattern]))
                     (some (fn [shown] (= pattern (:pattern shown)))
                           (:shown_candidates %)))
                (:proposed_patterns record))))

(defn- shown-pattern [render pattern]
  (or (when (= pattern (get-in render [:shown_text :pattern]))
        (:shown_text render))
      (first (filter #(= pattern (:pattern %)) (:shown_candidates render)))))

(defn- candidate [row]
  (select-keys row [:id :rank :score :quote :source]))

(defn case-for
  "Project one turn-store ROW as a rejected retrieval case, or nil."
  [{:keys [id record]}]
  (let [use (:pattern_use record)
        feedback-id (get-in record [:pattern_feedback :written])]
    (when (and feedback-id (= "rejected" (:outcome use)))
      (let [pattern (:pattern use)
            render (matching-render record pattern)
            shown (shown-pattern render pattern)
            choice (:pattern_choice record)
            candidates (mapv candidate (:ranked render))
            score-count (count (filter (comp number? :score) candidates))
            raw-diagnosis (:pattern_case_diagnosis record)
            diagnosis (if (diagnoses raw-diagnosis) raw-diagnosis "unreviewed")]
        {:case-id feedback-id
         :feedback-id feedback-id
         :turn-id id
         :created-at (:created_at record)
         :query (:source_text record)
         :pattern-id pattern
         :pattern-digest (:sha256 shown)
         :choice-source (:source choice)
         :choice-reason (:text choice)
         :choice-candidate-ids (:candidate_ids choice)
         :retrieval-source (:shown_source render)
         :selected-rank (some #(when (= pattern (:id %)) (:rank %)) candidates)
         :selected-score (some #(when (= pattern (:id %)) (:score %)) candidates)
         :outcome (if (= "text" (:rejection_kind use))
                    "rejected-text" "rejected")
         :ruling (:text use)
         :diagnosis diagnosis
         :candidate-count (count candidates)
         :scored-candidate-count score-count
         :score-coverage (cond
                           (empty? candidates) "absent"
                           (= score-count (count candidates)) "complete"
                           (zero? score-count) "absent"
                           :else "partial")
         :candidates candidates
         :focus-status (if feedback-id "linked" "unlinked")}))))

(defn rejected-cases
  "Newest-first rejected cases from TURN-STORE."
  [store]
  (->> (turn-store/list-records store :limit Long/MAX_VALUE)
       (keep case-for)
       (sort-by (juxt #(or (:created-at %) "") :turn-id) #(compare %2 %1))
       vec))

(defn projection [store]
  (let [cases (rejected-cases store)]
    {:status :ok
     :case-count (count cases)
     :diagnoses (frequencies (map :diagnosis cases))
     :score-coverage (frequencies (map :score-coverage cases))
     :cases cases}))
