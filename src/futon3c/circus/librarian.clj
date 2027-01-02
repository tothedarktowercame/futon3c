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

(def answers-path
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
