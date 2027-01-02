(ns futon3c.circus.librarian
  "蜴 as reference librarian (M-winged-serpent R4b-3): each open ㊡
  helpdesk request of kind \"pattern\" gets ONE recorded answer — either
  an existing library pattern id that fits the request's words, or
  \"none exists\" with a suggested new pattern name (a red link).
  Answers persist append-only in answers.jsonl; a request with an
  answer line is never asked again. Bug/process requests never reach
  the seat. Answers surface in the graph's \"helpdesk\".\"answers\" map
  (serpent_graph reads the file); showing the answer to the asker is
  R4b-3b, not this packet."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.circus.activity :as activity]
            [futon3c.circus.serpent-graph :as sg]))

(def ^:dynamic answers-path
  "The append-only librarian answer log (one JSON line per answered
  request). Tests override with with-redefs."
  "/home/joe/storage/serpent/answers.jsonl")

(def candidate-count
  "How many embedding candidates the seat is shown per request."
  12)

(def librarian-seat
  "The roster seat that answers pattern requests (on whistle-ask's
  roster with 驴-1 as fallback)."
  "驴-haiku")

(def ask-timeout-ms
  "Per-request ask timeout."
  120000)

(defn live-opts
  "The production wiring for answer-open-requests!: embedding search and
  whistle-ask resolved lazily so this ns stays light for the miner."
  []
  {:ask (fn [request]
          ((requiring-resolve 'futon3c.xiang.whistle-ask/ask-served)
           (assoc request :caller "librarian")))
   :search (fn [text n]
             ((requiring-resolve 'futon3c.xiang.lu-rerank/embedding-top)
              text n))
   :library "/home/joe/code/futon3/library"})

;; ------------------------------------------------------------- the seat call

(defn- conclusion-line
  "A candidate's one-line conclusion (the flexiarg's \"! conclusion:\"
  line, falling back to @title); nil when the file is missing."
  [library id]
  (let [f (io/file (str library "/" id ".flexiarg"))]
    (when (.isFile f)
      (let [lines (str/split-lines (slurp f))]
        (or (some (fn [^String ln]
                    (when (str/starts-with? ln "! conclusion:")
                      (str/trim (subs ln (count "! conclusion:")))))
                  lines)
            (some (fn [^String ln]
                    (when (str/starts-with? ln "@title")
                      (str/trim (subs ln (count "@title")))))
                  lines))))))

(defn- prompt
  [words candidates library]
  (str
   "A librarian task. You write one JSON reply; nothing else.\n\n"
   "An agent asked for a pattern the library does not obviously have. "
   "The request, in the agent's own words:\n" words "\n\n"
   "The closest existing patterns (embedding neighbours), each with its "
   "conclusion:\n"
   (str/join "\n" (map (fn [id]
                         (str "- " id ": "
                              (or (conclusion-line library id)
                                  "(no conclusion on file)")))
                       candidates))
   "\n\nIf one of these patterns fits the request, answer with it. If none "
   "does, answer \"none\" and suggest a name for the missing pattern "
   "(family/name, all-lowercase-hyphenated).\n\n"
   "Reply with strict JSON only, one object:\n"
   "{\"answer\": \"family/name\"} or {\"answer\": \"none\", \"suggested\": \"family/name\"}"))

(defn- parse-answer
  "The seat's reply as {\"kind\" ..}; nil when unparseable or malformed."
  [reply]
  (try
    (let [m (json/parse-string (str reply))]
      (when (map? m)
        (let [a (get m "answer")]
          (cond
            (= "none" a) (when (not (str/blank? (str (get m "suggested"))))
                           {"kind" "none" "suggested" (str (get m "suggested"))})
            (string? a) {"kind" "existing" "pattern" a}
            :else nil))))
    (catch Throwable _ nil)))

(defn answer-request
  "One recorded answer for REQ (a helpdesk request with \"id\" and
  \"raw\"): the seat (OPTS :ask, default live-opts) sees the request's
  words and the candidate conclusions and must answer with one shown id
  or none+suggested. An id not among the candidates is refused —
  recorded as a :librarian failure, NOT an answer (nil). Never throws."
  ([req] (answer-request req (live-opts)))
  ([req {:keys [ask search] :as opts}]
   (try
     (let [opts (merge {:library "/home/joe/code/futon3/library"} opts)
           candidates (vec (or (when search
                                 (search (str (get req "raw")) candidate-count))
                               []))
           t0 (System/nanoTime)
           {:keys [result seat]}
           (when (and ask (seq candidates))
             (ask {:seat librarian-seat
                   :prompt (prompt (str (get req "raw")) candidates
                                   (:library opts))
                   :timeout-ms ask-timeout-ms}))
           ms (quot (- (System/nanoTime) t0) 1000000)
           answer (parse-answer result)]
       (cond
         (nil? answer)
         (do (activity/record-failure! :librarian "librarian/bad-reply")
             nil)

         (and (= "existing" (get answer "kind"))
              (not (some #(= % (get answer "pattern")) candidates)))
         (do (activity/record-failure! :librarian "librarian/unshown-id")
             nil)

         :else
         {"id" (get req "id")
          "at" (str (java.time.Instant/now))
          "asker" (get req "asker")
          "session" (get req "session")
          "turn" (get req "turn")
          "answer" answer
          "candidates" candidates
          "seat" seat
          "ms" ms}))
     (catch Throwable t
       (activity/record-failure! :librarian
                                 (str "librarian/error " (.getMessage t)))
       nil))))

;; ------------------------------------------------------------- the pass

(defn- append-answer! [path entry]
  (let [f (io/file path)]
    (.mkdirs (.getParentFile f))
    (spit f (str (json/generate-string entry) "\n") :append true)))

(defn answer-open-requests!
  "Answer every open \"pattern\"-kind helpdesk request in GRAPH that has
  no recorded answer, appending each answer to the answers log. Bug and
  process requests never reach the seat. Returns {:asked n :answered n}
  (nil when the queue was empty). Never throws."
  ([graph] (answer-open-requests! graph (live-opts)))
  ([graph opts]
   (try
     (let [path (or (:answers-path opts) answers-path)
           answered (sg/load-answers-file path)
           open (vec (filter #(and (= "open" (get % "state"))
                                   (= "pattern" (get % "kind"))
                                   (not (contains? answered (get % "id"))))
                             (get-in graph ["helpdesk" "requests"])))]
       (when (seq open)
         (activity/with-activity :librarian {}
           (let [results (vec (keep #(answer-request % opts) open))]
             (doseq [r results]
               (append-answer! path r))
             (activity/add-detail! {:asked (count open)
                                    :answered (count results)})
             {:asked (count open) :answered (count results)}))))
     (catch Throwable t
       (activity/record-failure! :librarian
                                 (str "librarian/pass-error " (.getMessage t)))
       nil))))

;; ------------------------------------------------------------- R4b-3b: the asker sees the answer

(def ^:dynamic answers-shown-path
  "The append-only shown log (one JSON line per shown answer: {\"id\"
  \"agent\" \"shown_at\" \"turn\"}), so each answer is shown once. Tests
  override with with-redefs."
  "/home/joe/storage/serpent/answers-shown.jsonl")

(defn- shown-ids
  "The set of answer ids already shown. Malformed lines are skipped."
  [path]
  (let [f (io/file (or path ""))]
    (if-not (.isFile f)
      #{}
      (into #{}
            (keep (fn [line]
                    (when-not (str/blank? line)
                      (try (let [m (json/parse-string line false)]
                             (when (map? m) (get m "id")))
                           (catch Throwable _ nil)))))
            (str/split-lines (slurp f))))))

(defn- asker-of
  "The answer's asker. New lines carry \"asker\". Old lines (pre-R4b-3b)
  are matched through the request id, which for agent-named turns is
  \"<agent>-turn-N-pattern\": the asker is the id's prefix. Ids without
  that shape (\"turn-XXXXXX-pattern\") carry no asker and are SKIPPED —
  the alternative (the graph's helpdesk request) would read graph.json
  on every header, which the header budget forbids."
  [entry]
  (or (get entry "asker")
      (some->> (get entry "id")
               (re-matches #"([a-z0-9-]+)-turn-[0-9]+-pattern(-[0-9]+)?")
               second)))

(defonce ^:private !header-cache (atom nil))

(defn- cached-answers
  "The answers map and shown-ids set, cached by the two files' mtimes —
  this runs on every turn header and must cost milliseconds."
  [answers shown-path]
  (let [mtime (fn [p] (let [f (io/file (or p ""))]
                        (if (.isFile f) (.lastModified f) -1)))
        key [(str answers) (mtime answers) (str shown-path) (mtime shown-path)]]
    (if (= key (:key @!header-cache))
      (:val @!header-cache)
      (:val (reset! !header-cache
                    {:key key
                     :val {:answers (sg/load-answers-file answers)
                           :shown (shown-ids shown-path)}})))))

(defn unseen-answers-for
  "Answers whose asker is AGENT-ID and which are not yet in the shown
  log, oldest first. Reads only the two small jsonl files (mtime-cached)."
  ([agent-id] (unseen-answers-for agent-id answers-path answers-shown-path))
  ([agent-id answers shown-path]
   (let [{:keys [answers shown]} (cached-answers answers shown-path)]
     (into []
           (comp (filter #(and (= (str agent-id) (str (asker-of %)))
                               (not (contains? shown (get % "id")))))
                 (map #(assoc % "asker" (asker-of %))))
           (sort-by #(str (get % "at")) (vals answers))))))

(defn- answer-line [entry]
  (str "㊡ answered (蜴, request " (get entry "id") "): "
       (if (= "existing" (get-in entry ["answer" "kind"]))
         (str (get-in entry ["answer" "pattern"]) " fits")
         (str "no pattern exists; suggested name "
              (get-in entry ["answer" "suggested"]) " (a red link)"))
       "\n"))

(defn unseen-answers-block
  "The \"㊡ answered ...\" lines for AGENT-ID's unseen answers, each
  marked shown (appended to the shown log) as it is rendered, so an
  answer is shown once. Nil when nothing is unseen. Never throws: any
  failure leaves the header as it was."
  [agent-id turn-record-id]
  (try
    (when-let [unseen (not-empty (unseen-answers-for agent-id))]
      (doseq [a unseen]
        (let [f (io/file answers-shown-path)]
          (.mkdirs (.getParentFile f))
          (spit f (str (json/generate-string
                        {"id" (get a "id")
                         "agent" (str agent-id)
                         "shown_at" (str (java.time.Instant/now))
                         "turn" (some-> turn-record-id str)})
                       "\n")
                :append true)))
      (apply str (map answer-line unseen)))
    (catch Throwable _ nil)))
