(ns scripts.pattern-board
  (:require [clojure.string :as str]
            [futon3c.agency.pattern-board :as board]
            [futon3c.xiang.turn-store :as turn-store]))

(def out "/home/joe/storage/c67/pattern-board-2026-12-20.md")
(defn cell [x] (str/replace (str (or x "")) #"[|\n\r]" " "))

(let [records (->> (turn-store/list-records (turn-store/store) :limit Long/MAX_VALUE)
                   (filterv #(not (neg? (compare (or (get-in % [:record :created_at]) "")
                                                 "2026-12-16T00:00:00Z")))))
      result (board/board {:basis :turn-use :records records})
      offers (:offers result)
      groups (group-by #(if (contains? #{:none :rejected-scope} (:outcome %))
                          :negative :positive) offers)
      summary (fn [xs]
                {:n (count xs)
                 :score-n (count (keep :shown-score xs))
                 :score-mean (when-let [ss (seq (keep :shown-score xs))]
                               (double (/ (reduce + ss) (count ss))))
                 :mean-candidates (when (seq xs) (double (/ (reduce + (map :candidate-count xs)) (count xs))))
                 :mean-text-length (when (seq xs) (double (/ (reduce + (map :operator-text-length xs)) (count xs))))
                 :sources (frequencies (map :retrieval-source xs))
                 :families (take 10 (sort-by (comp - val) (frequencies (map :family xs))))})
      lines (concat
             ["# Pattern board — 2026-12-20"
              "Basis: `:turn-use` (interim). No focus link or graph-verified revision link; retained shown SHA-256 is carried by observations."
              "Only `origin=operator` turns are included. Per-focus counts are unavailable and are not inferred from mission or session."
              ""
              "| Pattern | Shown | Applied | Adapted | Rejected scope | Rejected text | Obvious | None while primary | Sessions |"
              "|---|---:|---:|---:|---:|---:|---:|---:|---:|"]
             (map (fn [r] (str "| " (:pattern r) " | " (:shown r) " | " (:applied r) " | "
                               (:adapted r) " | " (:rejected-scope r) " | " (:rejected-text r)
                               " | " (:obvious r) " | " (:none-while-primary r) " | "
                               (:distinct-sessions r) " |")) (:rows result))
             ["" "## Offer comparison"
              (str "- Negative (`none` or scope-rejected): `" (pr-str (summary (:negative groups))) "`")
              (str "- Positive (applied or adapted): `" (pr-str (summary (:positive groups))) "`")
              "- Separation is descriptive only; threshold proposals may cite it, but no offer rule is applied."])]
  (spit out (str (str/join "\n" lines) "\n"))
  (prn {:path out :patterns (count (:rows result))
        :observations (count (:observations result))
        :offers (frequencies (map :outcome offers))}))
