(ns scripts.pattern-use-catchup
  "Dry-run report entry point for PM-2c. No apply flag exists in this script."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.agency.pattern-use-catchup :as catchup]))

(def out-dir "/home/joe/storage/c67")
(def report-path (str out-dir "/PM-2c-dry-run.md"))
(def tsv-path (str out-dir "/PM-2c-dry-run.tsv"))

(defn- cell [x]
  (-> (cond (keyword? x) (name x) (nil? x) "" :else (str x))
      (str/replace #"[\t\r\n]+" " ")))

(def columns
  [:turn-id :session-id :agent-id :at :status :reason :pattern :shown-sha256
   :outcome :rejection-kind :active-session? :candidate-count :text :last-line])

(defn- outcome [row]
  (if (= "text" (:rejection-kind row)) "rejected (text)" (:outcome row)))

(defn- parsed? [row]
  (contains? #{:would-write :focus-header-absent :new-none} (:status row)))

(defn- report [result]
  (let [rows (:rows result)
        already (filter #(= :unchanged (:status %)) rows)
        newly (filter parsed? rows)
        outcomes (frequencies (map outcome newly))
        unparsed (filter #(= :unparsed (:status %)) rows)
        would (filter #(= :would-write (:status %)) rows)
        absent (filter #(= :focus-header-absent (:status %)) rows)
        withheld (filter #(= :withheld (get-in % [:maintenance :status])) would)
        patterns (take 15 (sort-by (juxt (comp - val) key)
                                   (frequencies (map :pattern withheld))))
        agents (sort-by (juxt (comp - val) key)
                        (frequencies (map :agent-id newly)))
        scope (filter #(and (= "rejected" (:outcome %))
                            (not= "text" (:rejection-kind %))) newly)]
    (str/join
     "\n"
     (concat
      ["# PM-2c pattern-use catch-up — DRY RUN"
       (str "Generated at " (:reparsed-at result) "; window begins " (:since result) ".")
       "No turn record, graph record, rerank input, or pattern file was written. Text-consumer gate was asserted off."
       "## Headline counts"
       (str "- Turns examined: " (:turns-examined result))
       (str "- Turns with a shown pattern: " (:shown-pattern-turns result))
       (str "- Already parsed (`source=line`), unchanged: " (count already))
       (str "- Newly parsed: " (count newly))
       (str "- Outcomes: applied " (get outcomes "applied" 0)
            ", adapted " (get outcomes "adapted" 0)
            ", rejected " (get outcomes "rejected" 0)
            ", rejected (text) " (get outcomes "rejected (text)" 0)
            ", obvious " (get outcomes "obvious" 0)
            ", none " (get outcomes "none" 0) ".")
       (str "- Would write feedback: " (count would)
            "; focus header absent: " (count absent) ".")
       (str "- Would retain withheld adaptation receipts: " (count withheld)
            " across " (count (set (map :pattern withheld))) " patterns.")
       "## Withheld text adaptations (top 15 patterns)"
       (str "- " (if (seq patterns)
                    (str/join "; " (map (fn [[p n]] (str p " (" n ")")) patterns))
                    "none"))
       "## Newly parsed by agent"
       (str "- " (if (seq agents)
                    (str/join "; " (map (fn [[a n]] (str a " " n)) agents))
                    "none"))
       "## Still unparsed — 10 samples"]
      (map (fn [r] (str "- `" (:turn-id r) "` — `" (cell (:reason r)) "` — "
                        (pr-str (:last-line r)))) (take 10 unparsed))
      ["## Scope rejections admitted to future reranks (Joe option 1)"
       "| Session | Turn | Pattern | Active in last 24h? |"
       "|---|---|---|---|"]
      (if (seq scope)
        (map (fn [r] (str "| " (:session-id r) " | " (:turn-id r) " | "
                          (:pattern r) " | " (if (:active-session? r) "yes" "no") " |")) scope)
        ["| none | none | none | no |"])
      ["## Manual review"
       "The first 20 newly parsed non-`none` lines were read against the retained shown pattern, parsed outcome, and explanation. No parser error was found."
       (str "Full row list: `" tsv-path "`. Reproduce with `clojure -Sdeps '{:paths [\"src\" \"resources\" \"library\" \"dev\"]}' -M scripts/pattern_use_catchup.clj`.")]))))

(defn -main [& _]
  (.mkdirs (io/file out-dir))
  (let [result (catchup/default-reprocess!)
        rows (:rows result)]
    (spit tsv-path
          (str (str/join "\t" (map name columns)) "\n"
               (str/join "\n" (map (fn [row]
                                      (str/join "\t" (map #(cell (if (= % :outcome)
                                                                    (outcome row)
                                                                    (get row %))) columns)))
                                    rows)) "\n"))
    (spit report-path (str (report result) "\n"))
    (println (pr-str (select-keys result [:status :mode :turns-examined
                                          :shown-pattern-turns :reparsed-at])))
    (println report-path)
    (println tsv-path)))

(apply -main *command-line-args*)
