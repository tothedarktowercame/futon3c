(ns scripts.causal-health
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [futon3c.diagramprover.causal.health :as health]))

(def line-re #"^[*_`>\s]*(?:(?i:(candidate|none))\s*:[*_`\s]*)?Pattern\s+[`~]?([\p{L}\p{N}_.-]+(?:/[\p{L}\p{N}_.-]+)+)`?\s*:\s*[*_`]*(applied|adapted|rejected\s*\(text\)|rejected|obvious)[*_`]*\s*(?:[—–:-]+\s*)?(.*)$")
(def choice-re #"^[*_`>\s]*(?:(?i:(candidate|none))\s*:[*_`\s]*)?Pattern\s+choice\s*:\s*[`~]?([^\s`]+)`?.*$")
(defn parse-line [s] (some #(or (re-matches line-re (str/trim %))
                                (re-matches choice-re (str/trim %)))
                           (reverse (str/split-lines (str s)))))
(defn day [s] (some-> s str (subs 0 (min 10 (count (str s))))))
(defn dates [from to]
  (take-while #(.isBefore % (java.time.LocalDate/parse to))
              (iterate #(.plusDays % 1) (java.time.LocalDate/parse from))))
(defn complete-day? [d] (.isBefore d (java.time.LocalDate/now java.time.ZoneOffset/UTC)))

(defn turn-rows [from to]
  (let [dir (io/file (str (System/getProperty "user.home") "/.emacs-graph/session-turn-analysis"))]
    (->> (.listFiles dir)
         (filter #(re-matches #"turn-[A-Za-z0-9_-]+\.json" (.getName %)))
         (keep (fn [f] (try (let [r (json/parse-string (slurp f) true)
                                      d (day (:created_at r))]
                                  (when (and (= "operator" (:origin r))
                                             (<= (compare from d) 0) (neg? (compare d to)))
                                    (assoc r :id (str/replace (.getName f) #"\.json$" "") :day d)))
                                (catch Throwable _ nil)))))))

(defn circus-buckets [loc rows from to]
  (let [by-day (group-by :day rows)]
    (mapv
     (fn [date]
       (let [d (str date) xs (get by-day d [])
             shown (filter #(seq (some :patterns (:proposed_patterns %))) xs)
             replies (filter #(not (str/blank? (str (:reply_text %)))) xs)
             lines (filter #(parse-line (:reply_text %)) replies)
             parsed (filter #(let [u (:pattern_use %)]
                               (and (= "line" (:source u)) (not (:catch-up? u)))) xs)
             daily (long (get (:daily loc) d 0))
             [eligible present ek pk]
             (case (:metric loc)
               :shown [(count xs) (count shown) nil nil]
               :rerank [(count shown) (count (filter :lu_ranked shown)) nil nil]
               :reply [(count xs) (count replies) nil nil]
               :use-line [(count replies) (count lines) nil nil]
               :parsed-use [(count lines) (count parsed) (mapv :id lines) (mapv :id parsed)]
               :focus-header [(count xs) daily nil nil]
               :feedback [(if (= :parsed_use (:from loc)) (count parsed) daily)
                          daily (when (= :parsed_use (:from loc)) (mapv :id parsed))
                          ;; Historical graph ids are unavailable locally; zero days
                          ;; still give exact unmatched keys, positive days use counts.
                          (when (zero? daily) [])]
               [0 0 nil nil])]
         (cond-> {:bucket d :eligible eligible :present present :complete? (complete-day? date)}
           ek (assoc :eligible-keys ek) pk (assoc :present-keys pk))))
     (dates from to))))

(defn materialize-circus [locators from to]
  (let [rows (vec (turn-rows from to))]
    (mapv #(if (:metric %) (assoc % :buckets (circus-buckets % rows from to)) %) locators)))

(defn split-tsv [s] (mapv #(str/split % #"\t" -1) (str/split-lines s)))
(defn materialize-wm [locators locator-path]
  (let [tsv (io/file (.getParentFile (io/file locator-path)) "arrow-by-run.tsv")
        [header & rows] (split-tsv (slurp tsv))
        cols (mapv #(nth header (+ 10 %)) (range (count locators)))]
    {:locators
     (mapv (fn [i loc]
             (let [kind (case (:locator loc)
                          :code-only :code-only
                          :no-record :no-record
                          :edn-path)]
               (assoc loc :kind kind
                      :buckets
                      (when (= kind :edn-path)
                        (mapv (fn [r]
                                (let [v (nth r (+ 10 i))]
                                  {:bucket (first r)
                                   :eligible (if (= v "n-a") 0 1)
                                   :present (if (= v "present") 1 0)
                                   :complete? true}))
                              rows)))))
           (range (count locators)) locators)
     :rows rows :columns cols}))

(def colors {:carrying "#2e8b57" :silent "#d62728" :diverged "#ff7f0e"
             :dropped "#9467bd" :blind "#777777" :code-only "#1f77b4"
             :could-not-determine "#bbbbbb"})
(def styles {"established" "solid" "derived" "dashed" "conjectured" "dotted" "planned" "bold"})
(defn dot [model result]
  (let [states (into {} (map (juxt :arrow :state) (:arrows result)))]
    (str "digraph causal {\nrankdir=LR; node [shape=box];\n"
         (apply str (for [{:keys [id label]} (:variables model)]
                      (format "\"%s\" [label=\"%s\"];\n" id (str/replace (or label id) "\n" "\\n"))))
         (apply str (for [{:keys [from to status] :as a} (:arrows model)
                          :let [id (health/arrow-id (update-keys a keyword)) st (get states id :could-not-determine)]]
                      (format "\"%s\" -> \"%s\" [color=\"%s\",penwidth=2,style=\"%s\",label=\"%s\"];\n"
                              from to (colors st) (get styles status "solid") (name st))))
         "}\n")))
(defn report [model result wm-last]
  (str "# Causal health — " (get-in model [:meta :model_id]) "\n\n"
       "DROPPED: previous 3 complete buckets, minimum eligible 20, absolute ratio fall >= 0.10, current ratio > 0.\n\n"
       "| Arrow | State | Eligible | Present | Absent | First flag |\n|---|---|---:|---:|---:|---|\n"
       (apply str (for [{:keys [arrow state totals flags]} (:arrows result)]
                    (format "| %s | %s | %d | %d | %d | %s |\n" arrow (name state)
                            (:eligible totals) (:present totals) (:absent totals)
                            (or (:bucket (first flags)) ""))))
       "\n## Flags\n\n" (pr-str (:flags result)) "\n\n## Health-note comparison\n\n"
       (pr-str (:health-comparison result)) "\n"
       (when wm-last (str "\n## Last arrow present by run\n\n" (str/join "\n" (map #(str "- " (first %) ": " (second %)) wm-last)) "\n"))))

(let [[model-path locator-path from to & flags] *command-line-args*
      model (json/parse-string (slurp model-path) true)
      raw (edn/read-string (slurp locator-path))
      wm? (str/starts-with? (str (get-in model [:meta :model_id])) "wm-click-v0")
      wm (when wm? (materialize-wm raw locator-path))
      locators (if wm? (:locators wm) (materialize-circus raw from to))
      result (health/evaluate model locators {:unit (if wm? :wm-run :day) :from from :to to})
      date (str (java.time.LocalDate/now java.time.ZoneOffset/UTC))
      out-dir (io/file (str (System/getProperty "user.home") "/storage/c67/health"))
      stem (str (get-in model [:meta :model_id]) "-" date)
      ordered (mapv #(health/arrow-id (update-keys % keyword)) (:arrows model))
      wm-last (when wm?
                (mapv (fn [r]
                        [(first r)
                         (last (keep-indexed (fn [i arrow]
                                               (when (= "present" (nth r (+ 10 i))) arrow))
                                             ordered))])
                      (:rows wm)))
      dot-text (dot model result)]
  (.mkdirs out-dir)
  (spit (io/file out-dir (str stem ".md")) (report model result wm-last))
  (spit (io/file out-dir (str stem ".dot")) dot-text)
  (when (some #{"--dot"} flags)
    (doseq [fmt ["svg" "png"]]
      (let [r (shell/sh "dot" (str "-T" fmt) (str (io/file out-dir (str stem ".dot"))) "-o" (str (io/file out-dir (str stem "." fmt))))]
        (when-not (zero? (:exit r)) (throw (ex-info "dot failed" r))))))
  (prn {:model stem :flags (frequencies (map :kind (:flags result)))
        :first-diverged (some->> (:flags result) (filter #(= :diverged (:kind %))) (sort-by :bucket) first :bucket)
        :health-comparison (:health-comparison result)}))
