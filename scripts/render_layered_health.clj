(ns scripts.render-layered-health
  "Render aligned health for explicitly supplied materialised units.

   Usage: bb -cp src scripts/render_layered_health.clj OUT_DIR UNIT.edn...
   The documented report destination is ~/storage/c72/health/aligned/.
   DOT describes the first supplied unit; JSONL and Markdown describe all."
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [futon3c.diagramprover.causal.layered-health :as health]))

(def model-path "holes/excursions/causal/aligned/wm-layered-v1.json")
(def locator-path "holes/excursions/causal/aligned/wm-layered-v1.locators.edn")
(def recommended-output "~/storage/c72/health/aligned/")

(defn fail! [message data]
  (throw (ex-info message data)))

(defn sha256 [file]
  (let [digest (java.security.MessageDigest/getInstance "SHA-256")]
    (with-open [in (io/input-stream file)]
      (let [buffer (byte-array 65536)]
        (loop []
          (let [n (.read in buffer)]
            (when (pos? n)
              (.update digest buffer 0 n)
              (recur))))))
    (format "%064x" (java.math.BigInteger. 1 (.digest digest)))))

(defn git-revision []
  (let [{:keys [exit out err]} (shell/sh "git" "rev-parse" "HEAD")]
    (when-not (zero? exit)
      (fail! "cannot pin futon3c revision" {:stderr err :exit exit}))
    (str/trim out)))

(defn json-safe [value]
  (cond
    (map? value) (into {} (map (fn [[k v]] [(if (keyword? k) (name k) (str k))
                                             (json-safe v)])) value)
    (set? value) (mapv json-safe (sort-by pr-str value))
    (sequential? value) (mapv json-safe value)
    (keyword? value) (name value)
    (symbol? value) (str value)
    :else value))

(defn read-unit [path]
  (let [unit (edn/read-string {:default (fn [tag value] (tagged-literal tag value))}
                              (slurp path))]
    {:path path :sha256 (sha256 path) :unit unit}))

(defn variable-levels [model]
  (into {} (map (juxt :id #(keyword (:level %)))) (:variables model)))

(defn level-details [model unit level summary]
  (let [levels (variable-levels model)
        cells (for [[id cell] (:cells unit) :when (= level (get levels id))] [id cell])]
    (assoc (select-keys summary [:state :required :known :not-retained
                                :not-retained-reasons :not-used :verdicts :flags])
           :known-variables
           (into (sorted-map)
                 (for [[id cell] cells :when (= :known (:status cell))]
                   [id (select-keys cell [:evidence])]))
           :not-retained-variables
           (into (sorted-map)
                 (for [[id cell] cells :when (= :not-retained (:status cell))]
                   [id (:reason cell)]))
           :not-used-variables
           (vec (sort (for [[id cell] cells
                            :when (= :not-used-by-this-run (:status cell))]
                        id))))))

(defn report-row [model generated-at revision query unit]
  (let [levels (into (sorted-map)
                     (for [[level summary] (:levels-report unit)]
                       [level (level-details model unit level summary)]))]
    {:schema :diagramprover/layered-health-report-v1
     :generated-at generated-at
     :model {:id (get-in model [:meta :model_id]) :futon3c-revision revision}
     :query {:unit-file (:path query) :unit-file-sha256 (:sha256 query)}
     :unit (:id unit)
     :record-pin (:record unit)
     :totals {:required (reduce + (map :required (vals levels)))
              :known (reduce + (map :known (vals levels)))
              :not-retained (reduce + (map :not-retained (vals levels)))
              :not-used (reduce + (map :not-used (vals levels)))}
     :levels levels
     :flags (:flags unit)
     :explanations (:explanations unit)
     :unmapped-retained (:unmapped-retained unit)
     :unmapped-retained-warning "NOT evidence for any aligned variable"}))

(defn format-verdicts [verdicts]
  (str "pass=" (:pass verdicts) ", refuse=" (:refuse verdicts)
       ", unverifiable=" (:unverifiable verdicts)))

(defn fault-text [{:keys [kind reason]}]
  (str (name kind) (when reason (str " :" (name reason)))))

(defn path-text [{:keys [variables levels frontier]}]
  (str (str/join " <- " (map (fn [variable level]
                                 (str variable " (" (name level) ")"))
                               variables levels))
       ": " (str/join ", " (map fault-text (:faults frontier)))))

(def max-markdown-paths
  "Explanation paths enumerate every minimal route, so they multiply along
   the graph (772 for 512e33df). The md lists frontiers; report.jsonl keeps
   every path."
  25)

(defn frontier-summary
  "Distinct earliest frontiers of ROW's explanations: where to repair, with
   how many paths end there and which flagged or faulty starts reach it."
  [row]
  (->> (for [explanation (:explanations row)
             path (:paths explanation)]
         {:frontier (get-in path [:frontier :variable])
          :level (get-in path [:frontier :level])
          :faults (str/join ", " (map fault-text (get-in path [:frontier :faults])))
          :start (:variable explanation)})
       (group-by (juxt :frontier :level :faults))
       (map (fn [[[frontier level faults] rows]]
              {:frontier frontier :level level :faults faults :paths (count rows)
               :starts (vec (sort (distinct (map :start rows))))}))
       (sort-by (juxt #(- (:paths %)) :frontier))))

(defn frontier-summary-text [row]
  (let [paths (for [explanation (:explanations row) path (:paths explanation)] path)
        summary (frontier-summary row)]
    (if (empty? paths)
      "No explanation paths.\n"
      (str (count summary) " distinct frontiers, " (count paths)
           " minimal paths (every path is in report.jsonl).\n\n"
           "| Frontier | Level | Fault | Paths | Reached from |\n|---|---|---|---:|---|\n"
           (apply str
                  (for [{:keys [frontier level faults starts] n :paths} summary]
                    (str "| `" frontier "` | " (name level) " | " faults " | " n " | "
                         (str/join ", " (map #(str "`" % "`") starts)) " |\n")))
           (when (<= (count paths) max-markdown-paths)
             (str "\n#### Paths\n\n"
                  (apply str (for [path paths] (str "- " (path-text path) "\n")))))))))

(defn markdown-unit [row]
  (str
   "## Unit `" (:unit row) "`\n\n"
   "Record pin: `" (get-in row [:record-pin :path]) "` @ `"
   (get-in row [:record-pin :sha256]) "`\n\n"
   "Unit input: `" (get-in row [:query :unit-file]) "` @ `"
   (get-in row [:query :unit-file-sha256]) "`\n\n"
   "| Level | State | Required | Known | Not retained | Not used | Verdicts | Flags |\n"
   "|---|---:|---:|---:|---:|---:|---|---:|\n"
   (apply str
          (for [[level details] (:levels row)]
            (str "| " (name level) " | " (name (:state details)) " | "
                 (:required details) " | " (:known details) " | "
                 (:not-retained details) " | " (:not-used details) " | "
                 (format-verdicts (:verdicts details)) " | "
                 (count (:flags details)) " |\n")))
   "\nTotals (not-used excluded from required): required " (get-in row [:totals :required])
   ", known " (get-in row [:totals :known]) ", not retained "
   (get-in row [:totals :not-retained]) "; separately not used "
   (get-in row [:totals :not-used]) ".\n\n"
   "### Not-retained variables\n\n"
   (apply str
          (for [[level details] (:levels row)
                [variable reason] (:not-retained-variables details)]
            (str "- `" variable "` (" (name level) "): `:" (name reason) "`\n")))
   "\n### Earliest frontiers\n\n"
   (frontier-summary-text row)
   "\n### Unmapped retained observations — NOT evidence for any variable\n\n"
   "```clojure\n" (pr-str (:unmapped-retained row)) "\n```\n\n"))

(defn markdown-report [generated-at revision queries rows dot-unit]
  (str "# Aligned DiagramProver health report\n\n"
       "Generated: `" generated-at "`  \n"
       "Model revision: `" revision "`  \n"
       "Query: " (str/join ", " (map #(str "`" (:path %) "` @ `" (:sha256 %) "`") queries))
       "  \nDOT unit: `" dot-unit "` (first supplied unit).\n\n"
       (apply str (map markdown-unit rows))))

(def node-colours
  {:known "#b7e4c7" :not-retained "#f4a6a6" :not-used-by-this-run "#d9d9d9"})

(defn dot-escape [s]
  (-> (str s) (str/replace "\\" "\\\\") (str/replace "\"" "\\\"")))

(defn explanation-edges [unit]
  (set (for [explanation (:explanations unit)
             path (:paths explanation)
             [child parent] (partition 2 1 (:variables path))]
         [parent child])))

(defn dot-report [model unit]
  (let [highlighted (explanation-edges unit)]
    (str "digraph layered_health {\n  rankdir=LR;\n"
         "  label=\"unit " (dot-escape (:id unit)) "\";\n"
         (apply str
                (for [{:keys [id level]} (:variables model)
                      :let [status (get-in unit [:cells id :status])]]
                  (str "  \"" (dot-escape id) "\" [label=\"" (dot-escape id)
                       "\\n" level "\\n" (name status) "\", style=filled, fillcolor=\""
                       (get node-colours status "#ffffff") "\"];\n")))
         (apply str
                (for [{:keys [from to]} (:arrows model)
                      :let [highlight? (contains? highlighted [from to])]]
                  (str "  \"" (dot-escape from) "\" -> \"" (dot-escape to) "\""
                       (when highlight? " [color=\"#7b2cbf\", penwidth=3]") ";\n")))
         "}\n")))

(defn render! [out-dir unit-files]
  (when-not (seq unit-files)
    (fail! "at least one materialised unit file is required"
           {:recommended-output recommended-output}))
  (let [model (json/parse-string (slurp model-path) true)
        locators (edn/read-string (slurp locator-path))
        queries (mapv read-unit unit-files)
        evaluated (health/evaluate {:model model :locators locators
                                    :units (mapv :unit queries)})
        generated-at (str (java.time.Instant/now))
        revision (git-revision)
        units (:units evaluated)
        rows (mapv #(report-row model generated-at revision %1 %2) queries units)
        dir (io/file out-dir)]
    (.mkdirs dir)
    (spit (io/file dir "report.jsonl")
          (str (str/join "\n" (map #(json/generate-string (json-safe %)) rows)) "\n"))
    (spit (io/file dir "report.md")
          (markdown-report generated-at revision queries rows (:id (first units))))
    (spit (io/file dir "report.dot") (dot-report model (first units)))
    {:output-directory (.getCanonicalPath dir)
     :files ["report.jsonl" "report.md" "report.dot"]
     :units (mapv :id units)
     :dot-unit (:id (first units))}))

(defn -main [& args]
  (when (< (count args) 2)
    (fail! "usage: render_layered_health.clj OUT_DIR UNIT.edn..."
           {:recommended-output recommended-output :arguments args}))
  (prn (render! (first args) (vec (rest args)))))

(when (= *file* (System/getProperty "babashka.file"))
  (apply -main *command-line-args*))
