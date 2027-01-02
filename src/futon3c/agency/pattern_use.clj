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
            [futon3c.circus.activity :as activity]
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

(def ^:private outcome-marks
  ;; Joe 2027-01-02: a 象 mark may stand for the outcome word. The stored
  ;; :outcome is always the canonical word; the mark rides as :mark. ㊩ is
  ;; the text-rejection, like the word form `rejected (text)`.
  {"㊣" {:outcome "applied"}
   "🈕" {:outcome "adapted" :adapt_kind "extend"}
   "㊟" {:outcome "adapted" :adapt_kind "qualify"}
   "🈚" {:outcome "rejected"}
   "㊩" {:outcome "rejected" :rejection_kind "text"}
   "🈰" {:outcome "obvious"}})

(def ^:private line-re
  ;; Markdown emphasis or backticks around the id or the outcome word are
  ;; tolerated; the words and their order are fixed, and the id must be a
  ;; library id with a slash ("Pattern use: applied x/y" named a pattern
  ;; called "use" before this was required).
  #"^[*_`>\s]*(?:(?i:(candidate|none))\s*:[*_`\s]*)?Pattern\s+[`~]?([\p{L}\p{N}_.-]+(?:/[\p{L}\p{N}_.-]+)+)`?\s*:\s*[*_`]*(applied|adapted|rejected\s*\(text\)|rejected|obvious|㊣|🈕|㊟|🈚|㊩|🈰)[*_`]*\s*(?:[—–:-]+\s*)?(.*)$")

(def ^:private choice-line-re
  #"^[*_`>\s]*(?:(?i:(candidate|none))\s*:[*_`\s]*)?Pattern\s+choice\s*:\s*[`~]?([^\s`]+)`?\s*(?:[—–:-]+\s*)?(.*)$")

(defn- plain-id [v]
  (some-> v str (str/replace #"^~" "") (str/replace #"\?$" "")))

(def ^:dynamic *pattern-library*
  "Where redirect targets are checked: id a/b names the file a/b.flexiarg
   under this root (the same layout pattern-maintenance/locator resolves)."
  "/home/joe/code/futon3/library")

(def ^:private id-token-re
  ;; The id char class of line-re: family/name, both segments word-like.
  #"[\p{L}\p{N}_.-]+(?:/[\p{L}\p{N}_.-]+)+")

(defn- library-id? [id]
  (try (.isFile (io/file *pattern-library* (str id ".flexiarg")))
       (catch Throwable _ false)))

(defn split-redirect
  "Split captured line text at the first 🈘 (Joe's link-redirect mark,
   2027-01-02). Returns {:text before} and, when the mark is present,
   :redirect {:raw after :ids [library ids whose file exists]
   :missing [id-shaped tokens whose file does not]}. Raw \"none\" is the
   explicit no-target form. A trailing ㊡ <words> instead gives
   :redirect {:raw words :ids [] :missing [] :request true}: words for a
   wanted pattern are a request to source one. Without either mark there is
   no :redirect key."
  [text]
  (let [text (str text)
        r (str/index-of text "🈘")
        q (str/index-of text "㊡")]
    (cond
      ;; Trailing ㊡ <words>: the agent describes the pattern it wanted but
      ;; knows no id, so it asks for one to be sourced (Joe, 2027-01-02:
      ;; 🈘 takes an id, words are a ㊡ request).  ㊡ is one UTF-16 unit.
      (and q (or (nil? r) (< q r)))
      {:text (str/trim (subs text 0 q))
       :redirect {:raw (str/trim (subs text (inc q))) :ids [] :missing []
                  :request true}}
      r
      (let [before (str/trim (subs text 0 r))
            ;; (count "🈘") is 2 UTF-16 units: never split the surrogate pair.
            raw (str/trim (subs text (+ r (count "🈘"))))]
        (if (= "none" raw)
          {:text before :redirect {:raw "none" :ids [] :missing [] :none true}}
          (let [tokens (->> (re-seq id-token-re raw)
                            (map #(str/replace % #"^[^\p{L}\p{N}]+|[^\p{L}\p{N}]+$" ""))
                            (remove str/blank?) distinct)]
            {:text before
             :redirect {:raw raw
                        :ids (vec (filter library-id? tokens))
                        :missing (vec (remove library-id? tokens))}})))
      :else
      {:text (str/trim text)})))

(defn- observation-at [record]
  ;; Settlement may be replayed during a bounded catch-up.  The reply timestamp
  ;; is when the agent made the choice/ruling; parser wall-clock time is only a
  ;; fallback for legacy records that lack it.
  (or (:reply_at record) (str (Instant/now))))

(defn parse-choice-line [reply]
  (some (fn [line]
          (when-let [[_ _label raw text] (re-matches choice-line-re (str/trim line))]
            (let [{:keys [text redirect]}
                  (split-redirect (str/replace (str text) #"[*_`]+$" ""))
                  none-mark ({"㊡" {:mark "㊡" :request true}
                              "🈚" {:mark "🈚"}} raw)]
              (cond-> {:choice (if (or (= "none" raw) none-mark) "none" "pattern")
                       :pattern (when-not (or (= "none" raw) none-mark)
                                  (plain-id raw))
                       :text text}
                none-mark (merge none-mark)
                redirect (assoc :redirect redirect)))))
        (reverse (str/split-lines (str reply)))))

(defn parse-line
  "The last use line in REPLY as {:pattern :outcome :text}, or nil.
   Text faults retain outcome \"rejected\" and add :rejection_kind \"text\"."
  [reply]
  (some (fn [line]
          (when-let [[_ _label id raw-outcome text] (re-matches line-re (str/trim line))]
            (let [mark (get outcome-marks raw-outcome)
                  text-fault? (or (str/ends-with? raw-outcome "(text)")
                                  (= "text" (:rejection_kind mark)))
                  {:keys [text redirect]}
                  (split-redirect (str/replace (str text) #"[*_`]+$" ""))]
              (cond-> {:pattern id
                       :outcome (if mark (:outcome mark)
                                    (if text-fault? "rejected" raw-outcome))
                       :text text}
                text-fault? (assoc :rejection_kind "text")
                (:adapt_kind mark) (assoc :adapt_kind (:adapt_kind mark))
                mark (assoc :mark raw-outcome)
                redirect (assoc :redirect redirect)))))
        (reverse (str/split-lines (str reply)))))

(defn shown-pick
  "What the last header render on RECORD showed: {:pattern id :block? bool}, or
   nil when no render carried a pattern. :block? is true when the pattern's
   text was printed beside the request (prompt-line/note-shown-text!)."
  [record]
  (when-let [render (last (filter #(seq (:patterns %)) (:proposed_patterns record)))]
    {:pattern (plain-id (first (:patterns render)))
     :block? (boolean (:shown_text render))
     :source (:shown_source render)}))

(defn choice-for
  "The agent's candidate choice. A candidate verdict identifies its choice;
   the explicit choice line remains only for `none` and legacy two-line replies."
  [record]
  (when-let [render (last (filter #(seq (:patterns %)) (:proposed_patterns record)))]
    (let [explicit (parse-choice-line (:reply_text record))
          verdict (parse-line (:reply_text record))
          line (or explicit
                   (when verdict (cond-> {:choice "pattern" :pattern (:pattern verdict)
                                          :text (:text verdict)}
                                   (:mark verdict) (assoc :mark (:mark verdict))
                                   (:adapt_kind verdict) (assoc :adapt_kind (:adapt_kind verdict))
                                   (:redirect verdict) (assoc :redirect (:redirect verdict)))))
          line-source (if explicit "line" "verdict")
          candidate-ids (vec (keep #(some-> % :pattern plain-id)
                                   (:shown_candidates render)))
          base {:at (observation-at record) :candidate_ids candidate-ids
                :pick_source (:shown_source render)}]
      (cond
        (nil? line) (assoc base :source "no-line")
        (and (= "pattern" (:choice line))
             (not (some #{(:pattern line)} candidate-ids)))
        (cond-> (assoc base :source "not-candidate" :choice "pattern"
                       :pattern (:pattern line) :text (:text line))
          (:redirect line) (assoc :redirect (:redirect line)))
        :else (merge base line {:source line-source})))))

(defn use-for
  "The Use for settled RECORD, or nil when its header carried no pattern."
  [record]
  (let [choice (choice-for record)]
    (when-not (and (= "line" (:source choice)) (= "none" (:choice choice)))
      (when-let [{primary :pattern :as pick} (shown-pick record)]
        (let [pattern (if (and (#{"line" "verdict"} (:source choice))
                               (= "pattern" (:choice choice)))
                        (:pattern choice) primary)
              render (last (filter #(seq (:patterns %)) (:proposed_patterns record)))
              block? (boolean (if (= pattern primary)
                                (:shown_text render)
                                (some #(= pattern (:pattern %))
                                      (:shown_candidates render))))
              reply (str (:reply_text record))
          line (parse-line reply)
          base (cond-> {:pattern pattern :at (observation-at record)}
                 (:source pick) (assoc :pick_source (:source pick)))]
      (cond
        (str/blank? reply)
        (assoc base :source "no-reply")

        (and line (= "rejected" (:outcome line)) (str/blank? (:text line)))
        (assoc base :source "no-line" :reason "rejected-without-reason")

        (and line (= pattern (plain-id (:pattern line))))
        (cond-> (assoc base :source "line" :outcome (:outcome line) :text (:text line))
          (:rejection_kind line) (assoc :rejection_kind (:rejection_kind line))
          (:mark line) (assoc :mark (:mark line))
          (:adapt_kind line) (assoc :adapt_kind (:adapt_kind line))
          (:redirect line) (assoc :redirect (:redirect line)))

        line
        (cond-> (assoc base :source "line-other-pattern" :line_pattern (:pattern line)
                :outcome (:outcome line) :text (:text line))
          (:mark line) (assoc :mark (:mark line))
          (:adapt_kind line) (assoc :adapt_kind (:adapt_kind line))
          (:redirect line) (assoc :redirect (:redirect line)))

        (str/includes? reply pattern)
        (assoc base :source "named")

        (not block?)
        (assoc base :source "none-shown")

          :else
          (assoc base :source "no-line")))))))

(defn settle!
  "Write separate :pattern_choice and :pattern_use observations. Returns a map."
  [store id]
  (when-let [record (and store (turn-store/record-id? (str id))
                         (turn-store/read-record store (str id)))]
    (let [choice (choice-for record)
          use (use-for record)]
      (when (or choice use)
        (turn-store/update-record!
         store (str id) #(cond-> % choice (assoc :pattern_choice choice)
                                  use (assoc :pattern_use use)))
        {:choice choice :use use}))))

(def feedback-retry-delays
  "猴 focus publication and use parsing are asynchronous siblings. Retry the
   linked feedback write when focus has not landed yet; never guess its id."
  [0 5 30 120])

(def reconcile-delay-seconds
  "Delay between durable reconciliation passes after bounded sibling retries."
  300)

(defonce ^:private !reconcile-scheduled? (atom false))

(declare reconcile-focus-absent! schedule-reconcile!)

(defn- write-feedback!
  [opts store id delays]
  (activity/with-activity :hou {:turn (str id)}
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
      (when (and (:pending result) (empty? (next delays))
                 (not (:reconcile-pass? opts)))
        (schedule-reconcile! opts))
        result))))

(defn- focus-header-absent? [record]
  (contains? #{:focus-header-absent "focus-header-absent"}
             (get-in record [:pattern_feedback :pending])))

(defn reconcile-focus-absent!
  "Retry every durable :focus-header-absent turn once, without inventing a
   header or starting nested retries. Returns exact remaining reasons."
  [opts]
  (let [store (let [s (:store opts)] (if (fn? s) (s) s))
        ids (if store
              (->> (turn-store/list-records store :limit Long/MAX_VALUE)
                   (filter (comp focus-header-absent? :record))
                   (mapv :id))
              [])
        results (mapv #(write-feedback! (assoc opts :reconcile-pass? true)
                                        store % [0]) ids)
        written (count (filter :written results))
        pending-results (filter :pending results)]
    {:attempted (count ids)
     :written written
     :pending (count pending-results)
     :reasons (frequencies (map :pending pending-results))}))

(defn- schedule-reconcile! [opts]
  (when (and (:schedule! opts)
             (compare-and-set! !reconcile-scheduled? false true))
    ((:schedule! opts) reconcile-delay-seconds
     (fn []
       (reset! !reconcile-scheduled? false)
       (let [result (reconcile-focus-absent! opts)]
         (when (pos? (:pending result))
           (schedule-reconcile! opts)))))))

(defn handle-event
  "Turn-service listener body: on :settled, unless the mode is off. Never throws."
  [opts {:keys [event id]}]
  (when (and (= :settled event) id (not (off?)))
    (try
      (let [store (let [s (:store opts)] (if (fn? s) (s) s))]
        (when-let [{:keys [use]} (settle! store id)]
          (when use
            (write-feedback! opts store id feedback-retry-delays))))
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

(defn- live-service []
  (try (some-> (requiring-resolve 'futon3c.transport.http/xiang-bell-service)
               deref (apply []))
       (catch Throwable _ nil)))

(defn live-options
  "The canonical serving configuration shared by the listener and reconciler."
  []
  {:store #(get-in (live-service) [:config :store])
   :schedule! (fn [delay thunk]
                (when-let [schedule (get-in (live-service) [:config :schedule!])]
                  (schedule delay thunk)))
   :feedback-writer pattern-feedback/write!
   :maintenance-writer maintenance/consume!
   :pattern-library "/home/joe/code/futon3/library"
   :feedback-config (fn []
                      (assoc (pattern-feedback/default-config)
                             :turn-store
                             (get-in (live-service) [:config :store])))})

(defn reconcile-live!
  "Run one reconciliation pass and keep checking while exact headers are absent."
  []
  (let [opts (live-options)
        result (reconcile-focus-absent! opts)]
    (when (pos? (:pending result))
      (schedule-reconcile! opts))
    result))

(defn start-live! []
  (start! (live-options)))
