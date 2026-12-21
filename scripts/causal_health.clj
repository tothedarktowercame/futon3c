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
             maintenance (filter #(and (:pattern_maintenance %)
                                       (get-in % [:pattern_feedback :written])) xs)
             daily (long (get (:daily loc) d 0))
             eligible-daily (long (get (:eligible-daily loc) d 0))
             [eligible present ek pk]
             (case (:metric loc)
               :shown [(count xs) (count shown) nil nil]
               :rerank [(count shown) (count (filter :lu_ranked shown)) nil nil]
               :pattern-sha [(count shown) (count (filter #(get-in (last (filter (comp seq :patterns) (:proposed_patterns %)))
                                                                  [:shown_text :sha256]) shown)) nil nil]
               :reply [(count xs) (count replies) nil nil]
               :use-line [(count replies) (count lines) nil nil]
               :parsed-use [(count lines) (count parsed) (mapv :id lines) (mapv :id parsed)]
               :focus-header [(count xs) daily nil nil]
               :feedback [(if (= :parsed_use (:from loc)) (count parsed) eligible-daily)
                          daily (when (= :parsed_use (:from loc)) (mapv :id parsed))
                          ;; Historical graph ids are unavailable locally; zero days
                          ;; still give exact unmatched keys, positive days use counts.
                          (when (zero? daily) [])]
               :maintenance [eligible-daily (count maintenance) nil nil]
               [0 0 nil nil])]
         (cond-> {:bucket d :eligible eligible :present present :complete? (complete-day? date)
                  :absent (if (= :shown (:metric loc))
                            ;; A written empty render is a durable negative;
                            ;; no render leaves candidate production unknown.
                            (count (filter #(and (seq (:proposed_patterns %))
                                                 (not (seq (some :patterns (:proposed_patterns %))))) xs))
                            nil)
                  :unknown (when (= :shown (:metric loc))
                             (max 0 (- eligible present
                                       (count (filter #(and (seq (:proposed_patterns %))
                                                            (not (seq (some :patterns (:proposed_patterns %))))) xs)))))}
           ek (assoc :eligible-keys ek) pk (assoc :present-keys pk))))
     (dates from to))))

(defn materialize-circus [locators from to]
  (let [rows (vec (turn-rows from to))]
    (mapv #(if (:metric %) (assoc % :buckets (circus-buckets % rows from to)) %) locators)))

(defn topo-order [model]
  (let [nodes (set (map keyword (map :id (:variables model))))
        edges (map (fn [{:keys [from to]}] [(keyword from) (keyword to)]) (:arrows model))]
    (loop [left nodes out []]
      (if (empty? left) out
        (let [ready (sort (filter (fn [n] (not-any? (fn [[a b]] (and (left a) (= n b))) edges)) left))]
          (if (empty? ready) (into out (sort left))
            (recur (apply disj left ready) (into out ready))))))))

(defn wm-funnel [model wm]
  (let [order (topo-order model)
        presence (into {} (:node-presence wm))
        rows-by-id (into {} (map (juxt first identity) (:rows wm)))
        counts (into {} (map (fn [n] [n (count (filter #(get % n) (vals presence)))]) order))
        stops (group-by (fn [[_ ps]] (last (filter ps order))) presence)
        funnel (mapv (fn [n]
                       {:node n :runs (counts n)
                        :stops (frequencies (map #(nth (rows-by-id (first %)) 2) (get stops n)))}) order)
        missing (vec (for [{:keys [from to]} (:arrows model)
                           :let [f (keyword from) t (keyword to)]
                           :when (> (get counts t 0) (get counts f 0))]
                       {:from f :to t :upstream (get counts f 0) :downstream (get counts t 0)}))]
    {:funnel funnel :upstream-missing missing}))

(defn split-tsv [s] (mapv #(str/split % #"\t" -1) (str/split-lines s)))
(defn materialize-wm [locators locator-path]
  (let [tsv (io/file (.getParentFile (io/file locator-path)) "arrow-by-run.tsv")
        [header & rows] (split-tsv (slurp tsv))
        cols (mapv #(nth header (+ 10 %)) (range (count locators)))
        idx (zipmap (map #(health/arrow-id (update-keys % keyword)) locators) (range))
        value (fn [r arrow] (nth r (+ 10 (idx arrow))))
        present? (fn [r arrow] (= "present" (value r arrow)))
        reached? (fn [r node]
                   (case node
                     :mission_file true :pattern_library true
                     :open_wants (present? r "mission_file__open_wants")
                     :selection_g (or (present? r "open_wants__selection_g")
                                      (present? r "selection_g__selected_wants"))
                     :selected_wants (present? r "selected_wants__cascade")
                     :cascade (or (present? r "selected_wants__cascade")
                                  (present? r "pattern_library__cascade"))
                     :occurrence_squares (present? r "cascade__occurrence_squares")
                     :occurrence_decisions (present? r "cascade__occurrence_decisions")
                     :reviewer_patch (present? r "occurrence_decisions__reviewer_patch")
                     :implementation_commit (some #(contains? #{"present" "absent"} (value r %))
                                                  ["implementation_commit__author_use_claim"
                                                   "implementation_commit__checkbox_state"
                                                   "implementation_commit__demo_receipt"
                                                   "implementation_commit__reviewer_note"
                                                   "implementation_commit__terminal_outcome"])
                     :checkbox_state (present? r "implementation_commit__checkbox_state")
                     :demo_receipt (present? r "implementation_commit__demo_receipt")
                     :reviewer_note (present? r "implementation_commit__reviewer_note")
                     :terminal_outcome (present? r "implementation_commit__terminal_outcome")
                     :want_outcome (present? r "checkbox_state__want_outcome")
                     :pattern_applications (or (present? r "want_outcome__pattern_applications")
                                               (present? r "terminal_outcome__pattern_applications"))
                     :d_task_enactment (present? r "selection_path__d_task_enactment")
                     :pattern_evidence_prior (present? r "pattern_applications__pattern_evidence_prior")
                     :selection_path (present? r "selection_g__selection_path")
                     :next_cascade_choice (present? r "pattern_evidence_prior__next_cascade_choice")
                     false))]
    {:locators
     (mapv (fn [i loc]
             (let [id (health/arrow-id loc)
                   kind (cond (= id "author_request__implementation_commit") :no-record
                              :else (case (:locator loc)
                          :code-only :code-only
                          :no-record :no-record
                          :edn-path))]
               (assoc loc :kind kind
                      :buckets
                      (when (= kind :edn-path)
                        (mapv (fn [r]
                                (let [v (nth r (+ 10 i))
                                      eligible? (boolean (reached? r (:from loc)))]
                                  {:bucket (first r)
                                   :eligible (if eligible? 1 0)
                                   :present (if (and eligible? (= v "present")) 1 0)
                                   :complete? true}))
                              rows)))))
           (range (count locators)) locators)
     :rows rows :columns cols
     :node-presence (mapv (fn [r] [(first r) (into {} (map (fn [v] [v (boolean (reached? r v))])
                                                           (set (mapcat (juxt :from :to) locators))))]) rows)}))

(def colors {:carrying "#2e8b57" :silent "#d62728" :diverged "#ff7f0e"
             :dropped "#9467bd" :blind "#777777" :code-only "#1f77b4"
             :partial "#e6a700" :not-evaluated "#ffffff"
             :could-not-determine "#bbbbbb"})
(def styles {"established" "solid" "derived" "dashed" "conjectured" "dotted" "planned" "bold"})
(defn dot [model result]
  (let [states (into {} (map (juxt :arrow :state) (:arrows result)))]
    (str "digraph causal {\nrankdir=LR; node [shape=box];\n"
         (apply str (for [{:keys [id label]} (:variables model)]
                      (format "\"%s\" [label=\"%s\"];\n" id (str/replace (or label id) "\n" "\\n"))))
         (apply str (for [{:keys [from to status] :as a} (:arrows model)
                          :let [id (health/arrow-id (update-keys a keyword)) st (get states id :could-not-determine)]]
                      (let [row (first (filter #(= id (:arrow %)) (:arrows result)))
                            t (:totals row)]
                        (format "\"%s\" -> \"%s\" [color=\"%s\",penwidth=2,style=\"%s\",label=\"%s %d/%d\"];\n"
                                from to (colors st) (get styles status "solid") (name st)
                                (:present t) (:eligible t)))))
         "}\n")))
(defn report [model result wm-last funnel upstream-missing]
  (str "# Causal health — " (get-in model [:meta :model_id]) "\n\n"
       "DROPPED: previous 3 complete buckets, minimum eligible 20, absolute ratio fall >= 0.10, current ratio > 0.\n\n"
       "Carrying requires eligible >= 1 and present/eligible = 1.0; lower nonzero rates are partial.\n\n"
       "| Arrow | State | Rate | Eligible | Present | Absent | Could not determine | First flag / reason |\n|---|---|---:|---:|---:|---:|---:|---|\n"
       (apply str (for [{:keys [arrow state totals flags]} (:arrows result)]
                    (format "| %s | %s | %s | %d | %d | %d | %d | %s |\n" arrow (name state)
                            (if (pos? (:eligible totals)) (format "%.3f" (/ (double (:present totals)) (:eligible totals))) "")
                            (:eligible totals) (:present totals) (:absent totals) (:could-not-determine totals)
                            (or (:bucket (first flags)) (:not-evaluated-reason (first (filter #(= arrow (:arrow %)) (:arrows result)))) ""))))
       "\n## Flags\n\n" (pr-str (:flags result)) "\n\n## Health-note comparison\n\n"
       (pr-str (:health-comparison result)) "\n"
       (when wm-last (str "\n## Last arrow present by run\n\n" (str/join "\n" (map #(str "- " (first %) ": " (second %)) wm-last)) "\n"))
       (when funnel (str "\n## Run funnel\n\n| Node | Runs | Stops and terminal outcomes |\n|---|---:|---|\n"
                         (str/join "\n" (map (fn [{:keys [node runs stops]}]
                                                (str "| " (name node) " | " runs " | " (pr-str stops) " |")) funnel)) "\n"
                         "\nUpstream-missing findings: " (pr-str upstream-missing) "\n"))))

(let [[model-path locator-path from to & flags] *command-line-args*
      model (json/parse-string (slurp model-path) true)
      raw (edn/read-string (slurp locator-path))
      ;; WM branch only — DEPRECATED 2026-12-21: reference reader for pre-layered War Machine records. It does not implement adoption A0–A5, lifecycle action semantics, or aligned verdict provenance. Do not extend it or treat its health states as evidence about the new machine. Nothing here is deleted. Circus mode remains current.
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
      funnel-data (when wm? (wm-funnel model wm))
      dot-text (dot model result)]
  (.mkdirs out-dir)
  (spit (io/file out-dir (str stem ".md"))
        (report model result wm-last (:funnel funnel-data) (:upstream-missing funnel-data)))
  (spit (io/file out-dir (str stem ".dot")) dot-text)
  (when (some #{"--dot"} flags)
    (doseq [fmt ["svg" "png"]]
      (let [r (shell/sh "dot" (str "-T" fmt) (str (io/file out-dir (str stem ".dot"))) "-o" (str (io/file out-dir (str stem "." fmt))))]
        (when-not (zero? (:exit r)) (throw (ex-info "dot failed" r))))))
  (prn {:model stem :flags (frequencies (map :kind (:flags result)))
        :first-diverged (some->> (:flags result) (filter #(= :diverged (:kind %))) (sort-by :bucket) first :bucket)
        :health-comparison (:health-comparison result)}))
