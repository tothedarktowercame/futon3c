(ns futon3c.agency.pattern-use-catchup
  "Deterministic audit/apply plan for historical fixed-form pattern uses.

   Dry-run is the public default. Every decision is made from the immutable
   turn record; missing candidate and shown-revision evidence stays missing."
  (:require [clojure.string :as str]
            [futon3c.agency.pattern-maintenance :as maintenance]
            [futon3c.agency.pattern-use :as pattern-use]
            [futon3c.arxana.pattern-feedback :as feedback]
            [futon3c.arxana.queries :as queries]
            [futon3c.xiang.turn-store :as turn-store]))

(def parser-commit "9b42cea96ee18c637d89694ffe1864374f7698b0")
(def default-since "2026-12-16T00:00:00Z")
(def ^:private valid-time-format
  (.withZone (java.time.format.DateTimeFormatter/ofPattern
              "yyyy-MM-dd'T'HH:mm:ss.SSSX")
             java.time.ZoneOffset/UTC))

(defn- instant [x]
  (when (seq (str x))
    (try (java.time.Instant/parse (str x)) (catch Throwable _ nil))))

(defn- turn-at [record]
  (or (:reply_at record) (:created_at record) (:at record)))

(defn- settled? [record]
  (and (= "operator" (:origin record))
       (string? (:reply_text record))
       (or (contains? #{"analyzed" "drafted" "declared" "not-requested"}
                      (:analysis_status record))
           (:reply_at record))))

(defn- renders [record]
  (filterv #(seq (:patterns %)) (:proposed_patterns record)))

(defn- shown-reference [record pattern]
  (some (fn [render]
          (or (when (= pattern (some-> render :shown_text :pattern str))
                (:shown_text render))
              (some #(when (= pattern (some-> % :pattern str)) %) (:shown_candidates render))))
        (reverse (renders record))))

(defn- last-line [reply]
  (or (last (remove str/blank? (str/split-lines (str reply)))) ""))

(defn- all-focus-turn-ids [store valid-time]
  (loop [after nil out #{}]
    (let [page (queries/records-by-type
                store (cond-> {:type-revision [:hou/focus 1]
                               :valid-time valid-time :limit 200}
                        after (assoc :after after)))]
      (when-not (= :ok (:status page))
        (throw (ex-info "focus census failed"
                        {:reason :focus-query-failed :response page})))
      (let [out (into out (keep #(get-in % [:asserted-content :hou/turn]))
                      (:records page))]
        (if (:truncated? page)
          (if-let [cursor (:next-after page)]
            (recur cursor out)
            (throw (ex-info "truncated focus census lacked cursor"
                            {:reason :focus-query-incomplete})))
          out)))))

(defn- recent-session-ids [records now]
  (let [cutoff (.minus ^java.time.Instant now (java.time.Duration/ofHours 24))]
    (into #{} (keep (fn [{:keys [record]}]
                      (when-let [at (instant (turn-at record))]
                        (when (not (.isBefore at cutoff)) (:session_id record)))))
          records)))

(defn- catch-up-use [turn-id use reparsed-at]
  (assoc use :source "line" :catch-up? true :reparsed-at reparsed-at
             :parser-commit parser-commit
             :catch-up/key (str turn-id "|" (:pattern use))))

(defn- catch-up-choice [turn-id choice reparsed-at]
  (assoc choice :source "line" :catch-up? true :reparsed-at reparsed-at
                :parser-commit parser-commit
                :catch-up/key (str turn-id "|none")))

(defn classify-turn
  "Classify one retained turn without writing. FOCUS? is an exact focus-header
   census result, never a reconstructed relation."
  [{:keys [id record]} {:keys [focus? reparsed-at active-session?]}]
  (let [existing (:pattern_use record)
        existing-choice (:pattern_choice record)
        shown? (seq (renders record))
        parsed (when shown? (pattern-use/use-for record))
        choice (when shown? (pattern-use/choice-for record))
        use (when (= "line" (:source parsed)) (catch-up-use id parsed reparsed-at))
        none-choice (when (and (= "line" (:source choice)) (= "none" (:choice choice)))
                      (catch-up-choice id choice reparsed-at))
        shown (when use (shown-reference record (:pattern use)))
        base {:turn-id id :session-id (:session_id record) :agent-id (:agent_id record)
              :at (turn-at record) :last-line (last-line (:reply_text record))
              :active-session? (boolean active-session?)
              :candidate-count (when-let [ids (get-in record [:lu_ranked :candidate_ids])]
                                 (count ids))}]
    (cond
      (not shown?) (assoc base :status :not-shown)
      (= "line" (:source existing))
      (merge base {:status :unchanged :pattern (:pattern existing)
                   :outcome (:outcome existing) :rejection-kind (:rejection_kind existing)})
      (and (= "line" (:source existing-choice)) (= "none" (:choice existing-choice)))
      (merge base {:status :unchanged :outcome "none"})
      (and (= "line" (:source choice)) (= "none" (:choice choice)))
      (assoc base :status :new-none :outcome "none" :reason :choice-none
                  :proposed-choice none-choice)
      (nil? use)
      (assoc base :status :unparsed :reason (keyword (or (:source parsed)
                                                         (:source choice)
                                                         "no-fixed-form")))
      (or (nil? shown) (str/blank? (str (:sha256 shown))))
      (merge base {:status :unparsed :reason :shown-revision-absent
                   :pattern (:pattern use) :outcome (:outcome use)})
      (not focus?)
      (merge base {:status :focus-header-absent :reason :focus-header-absent
                   :pattern (:pattern use) :shown-sha256 (:sha256 shown)
                   :outcome (:outcome use) :rejection-kind (:rejection_kind use)
                   :text (:text use) :proposed-use use
                   :maintenance (maintenance/withheld-receipt
                                 (assoc record :id id :pattern_use use))})
      :else
      (merge base {:status :would-write :pattern (:pattern use)
                   :shown-sha256 (:sha256 shown) :outcome (:outcome use)
                   :rejection-kind (:rejection_kind use) :text (:text use)
                   :proposed-use use
                   :maintenance (maintenance/withheld-receipt
                                 (assoc record :id id :pattern_use use))}))))

(defn- apply-row! [{:keys [turn-store feedback-config feedback-write-fn]} row]
  (when (contains? #{:would-write :focus-header-absent :new-none} (:status row))
    (let [id (:turn-id row)
          original (turn-store/read-record turn-store id)]
      (if (or (= "line" (get-in original [:pattern_use :source]))
              (and (= :new-none (:status row))
                   (= "line" (get-in original [:pattern_choice :source]))
                   (= "none" (get-in original [:pattern_choice :choice]))))
        :unchanged
        (case (:status row)
          :new-none
          (do (turn-store/update-record! turn-store id
                                         #(assoc % :pattern_choice (:proposed-choice row)))
              :choice-written)

          :focus-header-absent
          (do (turn-store/update-record!
               turn-store id #(assoc % :pattern_use (:proposed-use row)
                                       :pattern_maintenance (:maintenance row)))
              :turn-use-written)

          :would-write
          (let [turn (assoc original :id id :pattern_use (:proposed-use row))
                result ((or feedback-write-fn feedback/write!) feedback-config turn)]
            (when-not (:written result)
              (throw (ex-info "catch-up feedback write refused"
                              {:reason :feedback-write-refused :turn-id id :result result})))
            (turn-store/update-record!
             turn-store id #(assoc % :pattern_use (:proposed-use row)
                                     :pattern_feedback result
                                     :pattern_maintenance (:maintenance row)))
            :feedback-written))))))

(defn reprocess!
  "Plan, or explicitly apply, historical pattern-use catch-up.

   :write? defaults false. The consumer gate must be off in both modes. Tests
   may supply :focus-turn-ids and write-port functions; production reads the
   canonical focus census."
  [{:keys [turn-store graph-store focus-turn-ids since now write?] :as opts}]
  (when (maintenance/text-consumer-enabled?)
    (throw (ex-info "pattern text consumer must be off for catch-up"
                    {:reason :text-consumer-gate-on})))
  (let [now (or now (java.time.Instant/now))
        reparsed-at (str now)
        since (or (instant since) (instant default-since))
        all (vec (turn-store/list-records turn-store :limit Long/MAX_VALUE))
        examined (filterv (fn [{:keys [record]}]
                            (and (settled? record)
                                 (when-let [at (instant (turn-at record))]
                                   (not (.isBefore at since))))) all)
        focus-ids (or focus-turn-ids
                      (all-focus-turn-ids graph-store (.format valid-time-format now)))
        active (recent-session-ids all now)
        rows (mapv (fn [{:keys [id record] :as turn-row}]
                     (let [row (classify-turn
                                turn-row {:focus? (contains? focus-ids id)
                                          :reparsed-at reparsed-at
                                          :active-session? (contains? active (:session_id record))})]
                       (if-not (= :would-write (:status row)) row
                         (let [turn (assoc record :id id :pattern_use (:proposed-use row))
                               plan ((or (:feedback-plan-fn opts) feedback/plan) opts turn)]
                           (if (:rows plan)
                             (assoc row :feedback-plan plan)
                             (assoc row :status :unparsed
                                        :reason (or (:pending plan) (:failed plan)
                                                    :feedback-plan-unavailable)))))))
                   examined)
        writes (if write?
                 (frequencies (keep #(apply-row! opts %) rows))
                 {})]
    {:status :ok :mode (if write? :write :dry-run) :since (str since)
     :reparsed-at reparsed-at :turns-examined (count examined)
     :shown-pattern-turns (count (remove #(= :not-shown (:status %)) rows))
     :rows rows :write-results writes}))

(defn default-reprocess! []
  (let [cfg (feedback/default-config)]
    (reprocess! (assoc cfg :turn-store (turn-store/store) :write? false
                       :feedback-config cfg))))
