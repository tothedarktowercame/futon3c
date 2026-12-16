(ns futon3c.agency.pattern-use
  "The Use record of M-pattern-donkey (DERIVE D2, D3): when a turn settles,
   read the agent's reply for the line the header asked for,

     Pattern <id>: applied | adapted | rejected | rejected (text) | obvious — <text>

   and write the result on the turn record as :pattern_use. Every settled turn
   whose header carried a pattern gets exactly one (I3); a missing line is a
   typed :source, never a missing field. A rejection without a reason is not
   accepted as a rejection (I4).

   The four outcome words are futon2.aif.pattern-application's, and
   turn-service/record-pattern-outcome! uses the same four. Both of those
   refuse a record without evidence ids the reply line cannot supply, so this
   field is the lighter record that a later step may promote."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.agency.pattern-maintenance :as maintenance]
            [futon3c.arxana.pattern-feedback :as pattern-feedback]
            [futon3c.xiang.turn-service :as turn-service]
            [futon3c.xiang.turn-store :as turn-store])
  (:import [java.time Instant]))

(def off-switch-path
  "D8's single switch: when this file exists no use is parsed or written."
  "/home/joe/code/data/minus40/pattern-mining-off")

(def ^:dynamic *off-switch-path* "Test seam over off-switch-path." nil)

(defn off? []
  (try (.isFile (io/file (str (or *off-switch-path* off-switch-path))))
       (catch Throwable _ false)))

(def ^:private line-re
  ;; Markdown emphasis or backticks around the id or the outcome word are
  ;; tolerated; the words and their order are fixed, and the id must be a
  ;; library id with a slash ("Pattern use: applied x/y" named a pattern
  ;; called "use" before this was required).
  #"^[*_`>\s]*Pattern\s+[`~]?([\p{L}\p{N}_.-]+(?:/[\p{L}\p{N}_.-]+)+)`?\s*:\s*[*_`]*(applied|adapted|rejected\s*\(text\)|rejected|obvious)[*_`]*\s*(?:[—–:-]+\s*)?(.*)$")

(defn parse-line
  "The last use line in REPLY as {:pattern :outcome :text}, or nil.
   Text faults retain outcome \"rejected\" and add :rejection_kind \"text\"."
  [reply]
  (some (fn [line]
          (when-let [[_ id raw-outcome text] (re-matches line-re (str/trim line))]
            (let [text-fault? (str/ends-with? raw-outcome "(text)")]
              (cond-> {:pattern id
                       :outcome (if text-fault? "rejected" raw-outcome)
                       :text (str/trim (str/replace (str text) #"[*_`]+$" ""))}
                text-fault? (assoc :rejection_kind "text")))))
        (reverse (str/split-lines (str reply)))))

(defn- plain-id [v]
  (some-> v str (str/replace #"^~" "") (str/replace #"\?$" "")))

(defn shown-pick
  "What the last header render on RECORD showed: {:pattern id :block? bool}, or
   nil when no render carried a pattern. :block? is true when the pattern's
   text was printed beside the request (prompt-line/note-shown-text!)."
  [record]
  (when-let [render (last (filter #(seq (:patterns %)) (:proposed_patterns record)))]
    {:pattern (plain-id (first (:patterns render)))
     :block? (boolean (:shown_text render))
     :source (:shown_source render)}))

(defn use-for
  "The Use for settled RECORD, or nil when its header carried no pattern."
  [record]
  (when-let [{:keys [pattern block?] :as pick} (shown-pick record)]
    (let [reply (str (:reply_text record))
          line (parse-line reply)
          base (cond-> {:pattern pattern :at (str (Instant/now))}
                 (:source pick) (assoc :pick_source (:source pick)))]
      (cond
        (str/blank? reply)
        (assoc base :source "no-reply")

        (and line (= "rejected" (:outcome line)) (str/blank? (:text line)))
        (assoc base :source "no-line" :reason "rejected-without-reason")

        (and line (= pattern (plain-id (:pattern line))))
        (cond-> (assoc base :source "line" :outcome (:outcome line) :text (:text line))
          (:rejection_kind line) (assoc :rejection_kind (:rejection_kind line)))

        line
        (assoc base :source "line-other-pattern" :line_pattern (:pattern line)
               :outcome (:outcome line) :text (:text line))

        (str/includes? reply pattern)
        (assoc base :source "named")

        (not block?)
        (assoc base :source "none-shown")

        :else
        (assoc base :source "no-line")))))

(defn settle!
  "Write :pattern_use on record ID in STORE. Returns the use, or nil."
  [store id]
  (when-let [record (and store (turn-store/record-id? (str id))
                         (turn-store/read-record store (str id)))]
    (when-let [use (use-for record)]
      (turn-store/update-record! store (str id) #(assoc % :pattern_use use))
      use)))

(def feedback-retry-delays
  "猴 focus publication and use parsing are asynchronous siblings. Retry the
   linked feedback write when focus has not landed yet; never guess its id."
  [0 5 30 120])

(defn- write-feedback!
  [opts store id delays]
  (when-let [writer (:feedback-writer opts)]
    (let [record (some-> (turn-store/read-record store (str id)) (assoc :id (str id)))
          configured (:feedback-config opts)
          config (if (fn? configured) (configured) configured)
          result (when record (writer config record))]
      (when result
        (turn-store/update-record! store (str id) #(assoc % :pattern_feedback result)))
      (when (and (:written result) (:maintenance-writer opts))
        (let [receipt ((:maintenance-writer opts)
                       (:pattern-library opts) record)]
          (turn-store/update-record! store (str id)
                                     #(assoc % :pattern_maintenance receipt))))
      (when (and (:pending result) (seq (next delays)) (:schedule! opts))
        ((:schedule! opts) (second delays)
         #(write-feedback! opts store id (next delays))))
      result)))

(defn handle-event
  "Turn-service listener body: on :settled, unless the mode is off. Never throws."
  [opts {:keys [event id]}]
  (when (and (= :settled event) id (not (off?)))
    (try
      (let [store (let [s (:store opts)] (if (fn? s) (s) s))]
        (when (settle! store id)
          (write-feedback! opts store id feedback-retry-delays)))
      (catch Throwable t
        (println (str "[pattern-use] failed for " id ": " (.getMessage t)))
        nil))))

(defn start!
  "Register the listener. OPTS :store is a turn-store or a 0-arg fn."
  [opts]
  (turn-service/add-turn-listener!
   ::pattern-use
   (fn [event] ((resolve `handle-event) opts event)))
  nil)

(defn start-live! []
  (let [service (fn []
                  (try (some-> (requiring-resolve 'futon3c.transport.http/xiang-bell-service)
                               deref (apply []))
                       (catch Throwable _ nil)))]
    (start! {:store #(get-in (service) [:config :store])
             :schedule! (fn [delay thunk]
                          (when-let [schedule (get-in (service) [:config :schedule!])]
                            (schedule delay thunk)))
             :feedback-writer pattern-feedback/write!
             :maintenance-writer maintenance/adapt!
             :pattern-library "/home/joe/code/futon3/library"
             :feedback-config (fn []
                                (assoc (pattern-feedback/default-config)
                                       :turn-store
                                       (get-in (service) [:config :store])))})))
