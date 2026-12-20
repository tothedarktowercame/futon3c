(ns futon3c.agency.pattern-board
  "Pure pattern-use board. The evidence basis is explicit so interim turn-use
   rows cannot be mistaken for graph-linked 猴 feedback."
  (:require [clojure.string :as str]))

(def outcomes [:applied :adapted :rejected-scope :rejected-text :obvious])

(defn- family [pattern]
  (first (str/split (str pattern) #"/" 2)))

(defn- renders [record]
  (filter #(seq (:patterns %)) (:proposed_patterns record)))

(defn- last-render [record] (last (renders record)))

(defn- candidate-ids [record render]
  (vec (distinct (or (seq (map :pattern (:shown_candidates render)))
                     (seq (get-in record [:lu_ranked :candidate_ids]))
                     (keep #(some-> % str (str/replace #"^~" "")) (:patterns render))))))

(defn- ranking [record pattern]
  (first (filter #(= (str pattern) (str (:id %)))
                 (concat (:ranked (last-render record))
                         (get-in record [:lu_ranked :ranked])))))

(defn- shown-reference [render pattern]
  (or (some #(when (= (str pattern) (str (:pattern %))) %) (:shown_candidates render))
      (when (= (str pattern) (str (get-in render [:shown_text :pattern])))
        (:shown_text render))))

(defn turn-use-observations
  "Normalize retained operator turns. No focus is inferred in this basis."
  [turn-rows]
  (mapcat
   (fn [{:keys [id record]}]
     (when (= "operator" (:origin record))
       (when-let [render (last-render record)]
         (let [use (:pattern_use record)
               choice (:pattern_choice record)
               ids (candidate-ids record render)
               primary (some-> (first (:patterns render)) str (str/replace #"^~" ""))
               pattern (or (:pattern use) primary)
               rank (ranking record pattern)
               shown (shown-reference render pattern)
               outcome (cond
                         (and (= "line" (:source choice)) (= "none" (:choice choice))) :none
                         (= "applied" (:outcome use)) :applied
                         (= "adapted" (:outcome use)) :adapted
                         (and (= "rejected" (:outcome use))
                              (= "text" (:rejection_kind use))) :rejected-text
                         (= "rejected" (:outcome use)) :rejected-scope
                         (= "obvious" (:outcome use)) :obvious)
               base {:basis :turn-use :turn-id id :session-id (:session_id record)
                     :focus-id nil :pattern pattern :primary primary :outcome outcome
                     :shown-sha256 (:sha256 shown) :shown-score (:score rank)
                     :retrieval-source (or (get-in record [:lu_ranked :source])
                                           (:shown_source render))
                     :family (family pattern) :candidate-count (count ids)
                     :operator-text-length (count (str (:source_text record)))
                     :text (:text use)}]
           (for [shown-id ids]
             (assoc base :shown-pattern shown-id
                         :shown-primary? (= shown-id primary)
                         :outcome (when (= shown-id pattern) outcome)))))))
   turn-rows))

(defn feedback-observations
  "Normalize graph feedback joined by the caller to session/focus metadata."
  [records]
  (mapcat (fn [record]
            (let [content (:asserted-content record)
                  outcome (keyword (str (:outcome content)))
                  outcome (if (= outcome :rejected)
                            (if (= "text" (str (:rejection-kind content)))
                              :rejected-text :rejected-scope)
                            outcome)
                  ids (vec (or (seq (:candidate-ids content)) [(:pattern-id content)]))
                  primary (first ids)]
              (for [shown-id ids]
                {:basis :feedback :feedback-id (:id record)
                 :turn-id (:turn-id record) :session-id (:session-id record)
                 :focus-id (:focus-id record) :pattern (:pattern-id content)
                 :shown-pattern shown-id :shown-primary? (= shown-id primary)
                 :outcome (when (= shown-id (:pattern-id content)) outcome)
                 :shown-score (when (= shown-id (:pattern-id content)) (:shown-score content))
                 :candidate-count (count ids)
                 :shown-sha256 (:shown-sha256 record)}))) records))

(defn observations [{:keys [basis records]}]
  (case basis
    :turn-use (turn-use-observations records)
    :feedback (feedback-observations records)
    (throw (ex-info "unknown pattern board basis" {:basis basis}))))

(defn- distinct-count [xs k] (count (set (keep k xs))))

(defn board
  "One aggregate row per shown pattern plus per-turn offer observations."
  [source]
  (let [obs (vec (observations source))
        rows (->> obs (group-by :shown-pattern)
                  (map (fn [[pattern xs]]
                         (let [for-pattern (filter #(= pattern (:pattern %)) xs)
                               count-out #(count (filter (comp #{%} :outcome) for-pattern))]
                           {:basis (:basis source) :pattern pattern :shown (count xs)
                            :applied (count-out :applied) :adapted (count-out :adapted)
                            :rejected-scope (count-out :rejected-scope)
                            :rejected-text (count-out :rejected-text)
                            :obvious (count-out :obvious)
                            :none-while-primary (count (filter #(and (:shown-primary? %)
                                                                    (= :none (:outcome %))) xs))
                            :distinct-sessions (distinct-count xs :session-id)
                            :per-focus (when (= :feedback (:basis source))
                                         (frequencies (keep :focus-id xs)))})))
                  (sort-by :pattern) vec)
        offers (filterv #(contains? #{:none :rejected-scope :applied :adapted} (:outcome %)) obs)]
    {:basis (:basis source) :rows rows :offers offers :observations obs}))
