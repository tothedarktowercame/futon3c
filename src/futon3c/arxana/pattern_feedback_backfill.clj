(ns futon3c.arxana.pattern-feedback-backfill
  "One-time, idempotent promotion of historical fixed-form pattern rulings.

   A turn is eligible only when its own record retains the exact shown pattern
   text revision and a real 猴 focus clusion exists for that turn. Evidence-only
   matches without those links are counted, never promoted by guesswork."
  (:require [futon3c.agency.pattern-use :as pattern-use]
            [futon3c.arxana.pattern-feedback :as feedback]
            [futon3c.arxana.queries :as queries]
            [futon3c.xiang.turn-store :as turn-store]))

(def ^:private valid-time-format
  (.withZone (java.time.format.DateTimeFormatter/ofPattern
              "yyyy-MM-dd'T'HH:mm:ss.SSSX")
             java.time.ZoneOffset/UTC))

(defn- all-focus-records [store valid-time]
  (loop [after nil records []]
    (let [page (queries/records-by-type
                store (cond-> {:type-revision [:hou/focus 1]
                               :valid-time valid-time :limit 200}
                        after (assoc :after after)))]
      (when-not (= :ok (:status page))
        (throw (ex-info "focus census failed"
                        {:reason :focus-query-failed :response page})))
      (let [records (into records (:records page))]
        (if (:truncated? page)
          (if-let [cursor (:next-after page)]
            (recur cursor records)
            (throw (ex-info "truncated focus census lacked cursor"
                            {:reason :focus-query-incomplete})))
          records)))))

(defn- historical-use [record]
  (let [parsed (pattern-use/use-for record)
        existing (:pattern_use record)]
    (when (= "line" (:source parsed))
      (assoc parsed :at (or (when (= "line" (:source existing)) (:at existing))
                            (:created_at record)
                            (:at parsed))))))

(defn- candidate [{:keys [id record]}]
  (when-let [use (historical-use record)]
    (let [turn (assoc record :id id :pattern_use use)
          shown? (boolean (some #(= (:pattern use)
                                    (get-in % [:shown_text :pattern]))
                                (:proposed_patterns record)))]
      {:id id :turn turn :shown? shown?
       :already-written? (boolean (get-in record [:pattern_feedback :written]))})))

(defn backfill!
  "Audit or write historical feedback. OPTS requires :graph-store and
   :turn-store; :write? defaults false. Returns counts and typed plan results."
  [{:keys [graph-store turn-store write?] :as cfg}]
  (let [valid-time (.format valid-time-format (java.time.Instant/now))
        focus-ids (into #{} (keep #(get-in % [:asserted-content :hou/turn]))
                        (all-focus-records graph-store valid-time))
        candidates (keep candidate (turn-store/list-records
                                    turn-store :limit Long/MAX_VALUE))
        eligible (filter #(and (:shown? %) (focus-ids (:id %))
                               (not (:already-written? %))) candidates)
        results
        (mapv (fn [{:keys [id turn]}]
                (let [plan (feedback/plan cfg turn)
                      result (if (and write? (:rows plan))
                               (feedback/write! cfg turn)
                               plan)]
                  (when (and write? (:written result))
                    (turn-store/update-record!
                     turn-store id #(assoc % :pattern_use (:pattern_use turn)
                                           :pattern_feedback result)))
                  {:id id :result (cond
                                    (:written result) :written
                                    (:rows result) :would-write
                                    (:pending result) (:pending result)
                                    (:failed result) (:failed result)
                                    :else :unknown)}))
              eligible)
        result-counts (frequencies (map :result results))]
    {:status :ok :mode (if write? :write :dry-run) :valid-time valid-time
     :turn-count (count (turn-store/list-records turn-store :limit Long/MAX_VALUE))
     :fixed-form-count (count candidates)
     :shown-revision-count (count (filter :shown? candidates))
     :focus-count (count focus-ids)
     :already-written-count (count (filter :already-written? candidates))
     :eligible-count (count eligible)
     :unlinked-count (count (remove #(and (:shown? %) (focus-ids (:id %)))
                                    candidates))
     :results result-counts
     :rows results}))

(defn default-backfill!
  "Run against the canonical turn and graph stores. Dry-run unless WRITE? true."
  ([] (default-backfill! false))
  ([write?]
   (let [cfg (feedback/default-config)]
     (backfill! (assoc cfg :turn-store (turn-store/store) :write? write?)))))
