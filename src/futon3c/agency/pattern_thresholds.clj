(ns futon3c.agency.pattern-thresholds
  "Immutable diagnosis proposals from normalized pattern-board observations."
  (:require [futon3c.arxana.records :as records]))

(def session-threshold 3)

(defn- sessions [xs] (set (keep :session-id xs)))
(defn- evidence [xs] (vec (sort (keep :turn-id xs))))

(defn- proposal [basis kind pattern diagnosis threshold xs]
  (records/make-clusion
   {:type-revision [:pattern/threshold-proposal 1]
    :endpoints []
    :asserted-content {:basis basis :proposal/kind kind :pattern-id pattern
                       :diagnosis diagnosis :threshold threshold
                       :evidence-ids (evidence xs)}}))

(defn proposals
  "Pure threshold rules over normalized observations. Focus rules run only
   when genuine focus ids are present; turn-use rows never synthesize them."
  [basis observations]
  (let [by-pattern (group-by :pattern (filter :outcome observations))
        basic
        (mapcat
         (fn [[pattern xs]]
           (let [adapted (filter #(= :adapted (:outcome %)) xs)
                 text-bad (filter #(= :rejected-text (:outcome %)) xs)
                 obvious (filter #(= :obvious (:outcome %)) xs)
                 none (filter #(and (= :none (:outcome %)) (:shown-primary? %)) xs)
                 scope (filter #(= :rejected-scope (:outcome %)) xs)
                 by-focus (group-by :focus-id (filter :focus-id scope))
                 focused (filter :focus-id scope)]
             (concat
              (when (>= (count (sessions adapted)) session-threshold)
                [(proposal basis :rewrite-text pattern :adapted-repeatedly
                           session-threshold adapted)])
              (when (seq text-bad)
                [(proposal basis :text-fault pattern :rejected-text 1 text-bad)])
              (when (>= (count (sessions obvious)) session-threshold)
                [(proposal basis :retire-or-sharpen pattern :obvious-repeatedly
                           session-threshold obvious)])
              (when (>= (count (sessions none)) session-threshold)
                [(proposal basis :selection-fault pattern :none-while-primary
                           session-threshold none)])
              (when (= basis :feedback)
                (concat
                 (for [[focus rows] by-focus
                       :when (>= (count (sessions rows)) session-threshold)]
                   (proposal basis :selection-by-focus pattern
                             [:scope-rejected-within focus] session-threshold rows))
                 (when (>= (count (set (keep :focus-id focused))) session-threshold)
                   [(proposal basis :sharpen-if pattern :scope-rejected-across-focuses
                              session-threshold focused)]))))))
         by-pattern)
        offer-obs (filter #(contains? #{:none :rejected-scope :applied :adapted} (:outcome %))
                          observations)
        by-family (group-by :family offer-obs)
        offers (for [[family xs] by-family
                     :let [negative (filter #(contains? #{:none :rejected-scope} (:outcome %)) xs)
                           positive (filter #(contains? #{:applied :adapted} (:outcome %)) xs)]
                     :when (and (>= (count (sessions negative)) session-threshold)
                                (empty? positive))]
                 (proposal basis :offer-zero-candidates (str family "/*")
                           :negative-only-family session-threshold negative))]
    (vec (sort-by :id (concat basic offers)))))

(defn proposal-key [record]
  (let [c (:asserted-content record)]
    [(:basis c) (:proposal/kind c) (:pattern-id c)]))

(defn without-open
  "Keep only proposals whose basis/kind/pattern key has no open record."
  [proposals open-records]
  (let [open (set (map proposal-key open-records))]
    (filterv #(not (contains? open (proposal-key %))) proposals)))
