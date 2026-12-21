;; DEPRECATED 2026-12-21: reference reader for pre-layered War Machine records. It does not implement adoption A0–A5, lifecycle action semantics, or aligned verdict provenance. Do not extend it or treat its health states as evidence about the new machine. Nothing here is deleted.
(ns scripts.wm-chart
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [futon3c.diagramprover.causal.health :as health]
            [futon3c.diagramprover.causal.wm-chart :as chart]))

(def caveat-arrows ["selection_g__selected_wants" "selection_g__selection_path"
                    "pattern_evidence_prior__next_cascade_choice"])
(defn split-tsv [s] (mapv #(str/split % #"\t" -1) (str/split-lines s)))
(defn read-run [path] (edn/read-string {:default (fn [_ v] v)} (slurp path)))
(defn sha256 [path]
  (with-open [in (java.io.FileInputStream. (io/file path))]
    (let [d (java.security.MessageDigest/getInstance "SHA-256") b (byte-array 65536)]
      (loop [] (let [n (.read in b)] (when (pos? n) (.update d b 0 n) (recur))))
      (format "%064x" (java.math.BigInteger. 1 (.digest d))))))
(defn git-head [dir] (str/trim (:out (shell/sh "git" "rev-parse" "HEAD" :dir dir))))

(defn present? [r idx arrow] (= "present" (nth r (+ 10 (idx arrow)))))
(defn reached? [r idx node]
  (let [p #(present? r idx %)]
    (case node
      :mission_file true :pattern_library true
      :open_wants (p "mission_file__open_wants")
      :selection_g (or (p "open_wants__selection_g") (p "selection_g__selected_wants"))
      :selected_wants (p "selected_wants__cascade")
      :cascade (or (p "selected_wants__cascade") (p "pattern_library__cascade"))
      :occurrence_squares (p "cascade__occurrence_squares")
      :occurrence_decisions (p "cascade__occurrence_decisions")
      :reviewer_patch (p "occurrence_decisions__reviewer_patch")
      :implementation_commit (some #(contains? #{"present" "absent"} (nth r (+ 10 (idx %))))
                                   ["implementation_commit__author_use_claim" "implementation_commit__checkbox_state"
                                    "implementation_commit__demo_receipt" "implementation_commit__reviewer_note"
                                    "implementation_commit__terminal_outcome"])
      :checkbox_state (p "implementation_commit__checkbox_state")
      :demo_receipt (p "implementation_commit__demo_receipt")
      :reviewer_note (p "implementation_commit__reviewer_note")
      :terminal_outcome (p "implementation_commit__terminal_outcome")
      :want_outcome (p "checkbox_state__want_outcome")
      :pattern_applications (or (p "want_outcome__pattern_applications") (p "terminal_outcome__pattern_applications"))
      :d_task_enactment (p "selection_path__d_task_enactment")
      :pattern_evidence_prior (p "pattern_applications__pattern_evidence_prior")
      :selection_path (p "selection_g__selection_path")
      :next_cascade_choice (p "pattern_evidence_prior__next_cascade_choice")
      false)))

(defn cell [raw eligible? locator]
  (cond
    (contains? #{:code-only :no-record} (:locator locator)) "not-recorded"
    (not eligible?) "not-eligible"
    (contains? #{"present" "absent" "could-not-determine"} raw) raw
    :else "not-recorded"))
(defn nval [s] (when (re-matches #"\d+" (str s)) (parse-long s)))
(defn shown-number [x] (if (number? x) x ""))
(defn before-cascade-summary [rows stage]
  (when (< (.indexOf chart/main-chain (keyword stage))
           (.indexOf chart/main-chain :cascade-built))
    (->> rows
         (map (fn [row]
                (str (:terminal-outcome row)
                     (when (string? (:stop-reason row))
                       (str "/" (:stop-reason row))))))
         frequencies
         sort
         (map (fn [[label n]] (str label "=" n)))
         (str/join "; "))))

(defn stage-presence [record]
  (let [canonical (get-in record [:want-selection :after-selection :entry :canonical-cascade])
        nodes (get-in canonical [:structural :nodes])]
    {:started (string? (:startedAt record))
     ;; No durable observation is written when the want census completes.
     :wants-censused false
     :selection-made
     (boolean (or (get-in record [:decision :chosen :id])
                  (get-in record [:decision :g-term-decomposition :chosen])
                  (get-in record [:outer/selection :cascade-id])))
     :cascade-built (map? canonical)
     :squares-answered (and (seq nodes) (every? #(map? (:square %)) nodes))
     :decisions-made (map? (:answer-delivery record))
     :patch-reviewed (map? (get-in record [:answer-delivery :patch]))
     :implementation-commit (string? (get-in record [:grounded-commit :sha]))
     :want-accounting (= :verified (get-in record [:cascade-feedback :mission-state
                                                    :execution-outcomes :status]))
     :applications-computed (vector? (get-in record [:cascade-feedback :patterns :applications]))
     :prior-published (= :recorded (get-in record [:cascade-feedback :publication :status]))}))

(defn certificate-counts [certificates]
  {:eligible (count (filter #(= "eligible" (:eligibility %)) (vals certificates)))
   :present (count (filter #(and (= "eligible" (:eligibility %))
                                 (= "present" (:produced %)))
                           (vals certificates)))
   :refused (count (filter #(and (= "eligible" (:eligibility %))
                                 (= "refused" (:produced %)))
                           (vals certificates)))
   :lean-checked (count (filter :lean-executed (vals certificates)))})

(let [[model-path locator-path tsv-path out-dir] *command-line-args*
      model (json/parse-string (slurp model-path) true)
      locators (edn/read-string (slurp locator-path))
      [_header & tsv-rows] (split-tsv (slurp tsv-path))
      ids (mapv #(health/arrow-id (update-keys % keyword)) locators)
      idx (zipmap ids (range))
      predictions (:predictions model)
      record-dir "/home/joe/code/futon2/data/wm-runs"
      terminal-files (chart/terminal-record-files record-dir)
      evaluator-dir "/home/joe/code/futon3c"
      evaluator-pin (git-head evaluator-dir)
      locator-sha (sha256 locator-path)
      rows
      (mapv
       (fn [r]
         (let [run-id (first r) path (str record-dir "/tick-run-record-" run-id ".edn") rec (read-run path)
               timing (:registered-run/timing rec) start (or (:started-at timing) (:startedAt rec))
               stage-presence (stage-presence rec)
               chain-result (chart/main-chain-depth chart/main-chain stage-presence
                                                     chart/main-chain-record-gaps)
               certificates (chart/certificate-summary rec stage-presence)
               usage (:registered-run/model-usage rec)
               counts (zipmap [:reached :progressed :blocked :untouched :checkbox-only] (map nval (subvec r 3 8)))
               selected (when (every? some? (vals counts)) (reduce + (vals counts)))
               application-path (cond (contains? (get-in rec [:cascade-feedback :patterns]) :applications)
                                      [:cascade-feedback :patterns :applications]
                                      (contains? (:d-task-enactment rec) :applications) [:d-task-enactment :applications]
                                      (contains? (:enactment-record rec) :applications) [:enactment-record :applications])
               applications (if application-path (count (get-in rec application-path)) chart/not-recorded)
               cascade (get-in rec [:want-selection :after-selection :entry :canonical-cascade])
               occurrences (or (some-> cascade :structural :nodes count)
                               (some-> cascade :precedence count))]
           {:run-id run-id :start-time (chart/recorded-or start) :terminal-outcome (nth r 2)
            :stop-reason (chart/recorded-or (or (get-in rec [:failure :reason]) (get-in rec [:terminal-receipt :reason])))
            :pins (chart/pins rec nil)
            :evaluator-pins {:futon3c-commit evaluator-pin :model-version (get-in model [:meta :version])
                             :locators-sha256 locator-sha}
            :depth (:depth chain-result)
            :out-of-order-present (:out-of-order-present chain-result)
            :main-chain-record-gaps (:record-gaps chain-result)
            :certificates certificates
            :arrows (into (sorted-map) (map-indexed (fn [i loc]
                         [(ids i) (cell (nth r (+ 10 i) "not-recorded")
                                        (reached? r idx (:from loc)) loc)]) locators))
            :counts (merge {:wants-selected (chart/recorded-or selected)
                            :cascade-occurrences (chart/recorded-or occurrences)
                            :use-rows chart/not-recorded :applications applications
                            :pattern-prior-changed
                            (if-let [diff (:pattern-graph-diff rec)]
                              (boolean (or (pos? (or (:uses diff) 0)) (pos? (or (:links diff) 0))))
                              chart/not-recorded)}
                           (update-vals counts chart/recorded-or))
            :cost {:author (chart/job-cost usage "wm-author" (get-in timing [:phase-wall-timings-ms :author-wait]))
                   :reviewer (chart/job-cost usage "wm-reviewer" (get-in timing [:phase-wall-timings-ms :reviewer-wait]))}
            :predictions (chart/prediction-score predictions start)}))
       tsv-rows)
      _ (chart/assert-row-count! rows terminal-files)
      out (io/file out-dir) _ (.mkdirs out)
      jsonl (io/file out "wm-chart.jsonl") trend (io/file out "wm-chart-trend.md")
      by-day (group-by #(subs (:start-time %) 0 10) (filter #(string? (:start-time %)) rows))]
  (spit jsonl (str (str/join "\n" (map json/generate-string rows)) "\n"))
  (spit trend
        (str "# WM chart trend\n\n"
             "Caveat: locator inconsistencies remain unaudited for `" (str/join "`, `" caveat-arrows) "`.\n\n"
             "Main-chain record gap: `wants-censused` has no at-stage record and is skipped for depth.\n\n"
             "| Run | Final stage | Outcome | Reached/selected | Blocked | Applications | Prior changed | Certs present/refused/eligible | Lean-checked | Tokens |\n|---|---|---|---:|---:|---:|---:|---:|---:|---:|\n"
             (str/join "\n" (for [r rows :let [c (:counts r) cost (:cost r)
                                                certs (certificate-counts (:certificates r))
                                                tokens (reduce + 0 (keep #(when (number? %) %)
                                                                         [(get-in cost [:author :total-tokens])
                                                                          (get-in cost [:reviewer :total-tokens])]))]]
                                  (format "| %s | %s | %s | %s/%s | %s | %s | %s | %d/%d/%d | %d | %d |" (:run-id r) (get-in r [:depth :stage]) (:terminal-outcome r)
                                          (shown-number (:reached c)) (shown-number (:wants-selected c))
                                          (shown-number (:blocked c)) (shown-number (:applications c))
                                          (if (boolean? (:pattern-prior-changed c)) (if (:pattern-prior-changed c) 1 0) "")
                                          (:present certs) (:refused certs) (:eligible certs)
                                          (:lean-checked certs) tokens)))
             "\n\n## Per-day final-stage counts\n\n| Day | Final stage | Runs | Early terminal outcomes / stop reasons |\n|---|---|---:|---|\n"
             (str/join "\n" (for [[d rs] (sort by-day)
                                    [stage stage-rows] (sort-by key (group-by #(get-in % [:depth :stage]) rs))]
                                  (format "| %s | %s | %d | %s |" d stage (count stage-rows)
                                          (or (before-cascade-summary stage-rows stage) "")))) "\n"))
  (prn {:rows (count rows) :jsonl (str jsonl) :trend (str trend)}))
