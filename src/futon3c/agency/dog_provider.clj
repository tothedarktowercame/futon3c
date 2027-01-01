(ns futon3c.agency.dog-provider
  "狗 pre-hook (M-repl-circus, \"狗: recall before the agent's turn, use
   checked after it\"): recall relevant minus40 memories for an agent turn
   that answers an operator turn, before the turn runs.

   Relevance is seeded from 驴's patterns for the turn (the top patterns'
   ids and titles, read from the record's .patterns.json at arrival time;
   11-11: \"it could either read the operator text patterns or wait for
   the 驴 patterns\") AND from the operator turn's own text keywords —
   both queries run and their items take the slots alternately (驴,
   keyword, 驴; see merge-items). The read is the same one m40_find makes:
   GET <minus40-store :7093>/api/alpha/evidence/text-search?q=... (the
   store's FTS5 sidecar; hits whose body is a claude-code memory are
   grouped by project/name, one item per memory). Dated directives
   (\"stop dispatches on 2026-10-23\") are dropped — a lapsed order is
   not a current fact.

   Measured 2026-11-11 over 10 real operator turns of session ed69fb38:
   p50 75 ms, max 101 ms — the max does not fit the default provider
   budget (100 ms), so the recall runs on a background thread when the
   象 turn record arrives (a turn-service :recorded listener, as 驴's
   rerank does), and the provider only READS the cache. A render that
   finds no cached result says \"memory: not ready\" rather than waiting
   or raising the budget.

   The recalled items ride the segment as :segment/dog-recall so
   prompt-line can write them onto the 象 turn record as :dog_recall
   (the post-hook packet reads that field). Absence is always typed:
   {:status \"not-ready\"|\"failed\"|\"none\"}.

   The post-hook (use-check, bury-candidates, bury-one!) runs at
   :settled: it writes the use check as :dog_use on the operator
   record, then buries Joe's rulings as new memories at once —
   ~/.claude/projects/狗/memory/<slug>.md plus the two store documents
   in ingest_hook's exact shape, POSTed to the minus40 store at :7093
   (paths /api/alpha/evidence and /api/alpha/hyperedge only). That is
   the ONE exception, made 2026-11-11 by the 2b packet, to this
   namespace's former \"never writes to the store\" rule: buried
   memories go to the store; every other minus40 access stays a GET.
   Nothing else under ~/.claude or ~/code/data/minus40 is written.

   Analysis seats get nothing (as for 驴). The off-switch file
   ~/code/data/minus40/dog-off (style of lu-off) disables the whole
   hook; dog-bury-off next to it disables only the bury write.

   Tests inject :request-fn (fn [url-string] -> parsed JSON map) so no
   test touches a real store."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [futon3c.agency.prompt-line :as prompt-line]
            [futon3c.arxana.dog-memory :as dog-memory]
            [futon3c.arxana.turn-mention-writer :as mention-writer]
            [futon3c.circus.activity :as activity]
            [futon3c.xiang.turn-service :as turn-service]
            [futon3c.xiang.turn-store :as turn-store])
  (:import [java.net URI URLEncoder]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.security MessageDigest]
           [java.time Duration Instant]
           [java.util.concurrent ExecutorService Executors ThreadFactory]))

(defn resolve-minus40-base
  "Env precedence for the memory-store base URL: FUTON_MEMORY_BASE, then the
   historical default (the minus40 store, user unit minus40-store on :7093).
   Joe's 2026-11-12 decision migrates that store into the live :7073
   (M-repl-circus MEM); the default stays :7093 until FUTON_MEMORY_BASE is
   set for the switch, so nothing changes until then. Pure (env-map in) so
   the precedence is testable."
  [env]
  (or (get env "FUTON_MEMORY_BASE") "http://127.0.0.1:7073"))

(def minus40-base
  "The memory store this provider reads and (bury only) writes. Resolution:
   FUTON_MEMORY_BASE if set, else the historical default :7093 (the minus40
   store, user unit minus40-store). The former rule \"never the live :7073\"
   is superseded by Joe's 2026-11-12 migration decision (M-repl-circus MEM,
   MEM-migration-discovery-2026-11-12.md) — the switch to :7073 is made by
   setting FUTON_MEMORY_BASE, not by editing this file."
  (resolve-minus40-base
   (let [env (into {} (System/getenv))
        prop (System/getProperty "FUTON_MEMORY_BASE")]
    ;; A JVM's environment is fixed at start, so a running futon3c cannot be
    ;; switched by exporting FUTON_MEMORY_BASE. The JVM system property of the
    ;; same name wins over the environment: (System/setProperty
    ;; "FUTON_MEMORY_BASE" url) and reload this namespace (claude-13, 11-12).
    (cond-> env prop (assoc "FUTON_MEMORY_BASE" prop)))))

(def off-switch-path
  "The 狗 off-switch, in the style of 驴's lu-off: when this file exists
   the listener and the provider do nothing."
  "/home/joe/code/data/minus40/dog-off")

(def max-items 3)
(def ^:private keyword-count 6)
(def ^:private search-limit 50)
(def ^:private recall-search-limit 10)
(def ^:private query-timeout-ms 5000)
(def ^:private lu-pattern-count 5)
(def ^:private lu-term-count 8)

(def ^:private stopwords
  #{"the" "a" "an" "and" "or" "of" "to" "in" "is" "it" "for" "on" "with"
    "that" "this" "are" "was" "be" "as" "at" "by" "from" "have" "has"
    "not" "but" "so" "we" "you" "i" "they" "them" "their" "our" "your"
    "he" "she" "his" "her" "its" "my" "me" "us" "do" "does" "did" "will"
    "would" "could" "should" "can" "may" "might" "if" "then" "than" "when"
    "what" "which" "who" "how" "all" "any" "each" "about" "into" "over"
    "such" "no" "yes" "up" "out" "just" "also" "now" "here" "there"})

(def defaults
  {:base minus40-base
   :off-switch off-switch-path
   :request-fn nil
   :store nil})

(defonce ^:private !recalls (atom {}))
(defonce ^:private !in-flight (atom #{}))

(defn reset-cache!
  "Testing seam: drop every cached recall and in-flight marker."
  []
  (reset! !recalls {})
  (reset! !in-flight #{}))

(defn cached-recall [record-id]
  (get @!recalls (str record-id)))

(def ^:dynamic *off-switch-path*
  "Seam over the off-switch file path so tests never touch the real one."
  nil)

(defn- off? [opts]
  (try (.isFile (io/file (str (or (:off-switch opts) *off-switch-path* off-switch-path))))
       (catch Throwable _ false)))

;; ------------------------------------------------------------- the arm
;; E-dog-helps §2 "Design: recalled but withheld" (packet B): on each
;; operator turn the recall is computed as now; a pure function of the
;; record id decides whether the recalled items reach the Prompt line.
;; Reproducible; nobody chooses it.

(def arm-off-switch-path
  "The arm off-switch, next to dog-off: when this file exists every turn
   is shown and the recall carries :arm \"shown-arm-off\", so the analysis
   can drop those turns."
  "/home/joe/code/data/minus40/dog-arm-off")

(def ^:dynamic *arm-off-switch-path* arm-off-switch-path)

(defn arm
  "Pure: \"withheld\" when the first byte of SHA-256(record-id as UTF-8) is
   below 77 (≈30%), else \"shown\". The off-switch is applied by
   arm-for-turn, not here."
  [record-id]
  (let [digest (.digest (MessageDigest/getInstance "SHA-256")
                        (.getBytes (str record-id) "UTF-8"))]
    (if (< (bit-and (aget digest 0) 0xff) 77) "withheld" "shown")))

(defn arm-for-turn
  "The turn's arm: \"shown-arm-off\" when the off-switch file exists, else
   (arm record-id)."
  [record-id]
  (if (try (.isFile (io/file *arm-off-switch-path*)) (catch Throwable _ false))
    "shown-arm-off"
    (arm record-id)))

;; ------------------------------------------------------------- the m40 read

(def ^:dynamic *request-fn*
  "Seam over the HTTP read (fn [url-string] -> parsed JSON map), so tests
   and the provider's own background kick never touch a real store. Nil
   means the production GET against :7093."
  nil)

(defn- default-request-fn
  "One read-only JSON GET against the minus40 store's FTS5 text-search."
  [^String url]
  (let [req (-> (HttpRequest/newBuilder (URI/create url))
                (.timeout (Duration/ofMillis query-timeout-ms))
                (.header "Accept" "application/json")
                (.method "GET" (HttpRequest$BodyPublishers/noBody))
                .build)
        resp (.send (HttpClient/newHttpClient) req
                    (HttpResponse$BodyHandlers/ofString))]
    (when (<= 200 (.statusCode resp) 299)
      (json/parse-string (.body resp) true))))

(defn- effective-request-fn [opts]
  (or (:request-fn opts) *request-fn* default-request-fn))

(defn- content-terms
  "FTS5-safe content terms of S, in order: stopwords dropped, words of 3
   letters or fewer dropped, duplicates dropped. Hyphens are kept (the
   store's FTS5 index tokenises them as the operator text did)."
  [s]
  (->> (str/split (str/replace (str s) #"[^0-9A-Za-z\-]+" " ") #"\s+")
       (filter #(and (> (count %) 3)
                     (not (contains? stopwords (str/lower-case %)))))
       distinct))

(defn keywords
  "The fast relevance query from the operator turn's text: the store's
   FTS5 sidecar treats a space-separated query as AND, so a whole turn
   matches only its own verbatim echoes (lu situations). Extract up to
   KEYWORD-COUNT distinctive content words (longest first, stopwords
   dropped, FTS5-significant characters stripped) and OR them."
  [text]
  (->> (content-terms text)
       (sort-by count >)
       (take keyword-count)
       (str/join " OR ")))

(defn lu-terms
  "驴's terms for RECORD-ID, the better-aimed seed: the top
   LU-PATTERN-COUNT patterns (by score) of the record's .patterns.json,
   their id name-parts and titles mined for content terms, up to
   LU-TERM-COUNT. When no patterns file exists, falls back to the
   record's own :lu_ranked :ranked ids. Nil when neither exists — the
   caller then falls back to the operator text's keywords."
  [store record-id]
  (let [record-id (str record-id)]
    (when (turn-store/record-id? record-id)
      (let [f (io/file (turn-store/pattern-candidates-path store record-id))]
        (if (.isFile f)
          (some->> (try (json/parse-string (slurp f) true)
                        (catch Throwable _ nil))
                   vals (apply concat)
                   (sort-by #(or (:score %) 0) >)
                   (take lu-pattern-count)
                   (mapcat (fn [p] (content-terms
                                    (str/lower-case
                                     ;; the id's name-part, not its family
                                     ;; ("operator" drags junk), plus title
                                     (str (peek (str/split (str (:id p)) #"/"))
                                          " " (:title p))))))
                   distinct (take lu-term-count) seq)
          (some->> (when store (turn-store/read-record store record-id))
                   :lu_ranked :ranked
                   (map :id)
                   (mapcat #(content-terms (str/lower-case (peek (str/split (str %) #"/")))))
                   distinct (take lu-term-count) seq))))))

(defn readable-project
  "A path-mangled project slug as a readable name: `-home-joe-code-voxterm`
   becomes `voxterm`. A plain project stays itself. The raw :memory
   handle is unchanged, so the item stays resolvable through m40_find in
   one call."
  [project]
  (let [p (str project)]
    (if (str/starts-with? p "-")
      (or (last (remove str/blank? (str/split p #"-"))) p)
      p)))

(defn- dated-directive?
  "A dated instruction is not a current fact: S (a memory's slug plus
   hook) names a directive verb bound to an ISO date ('stop dispatches
   on 2026-10-23', 'hold until <date>'). Such memories are DROPPED rather
   than tagged: offered at all, the prompt line presents them as current
   context, which is exactly the observed failure (a lapsed order
   recalled as a standing fact on a dispatch turn). An agent that needs
   the history can still find it through m40."
  ;; This is 狗's one recall-time relevance decision. A future typed expiry
  ;; belongs to the memory authority; until then every such drop is counted.
  [s]
  (let [s (str s)]
    (boolean (and (re-find #"\d{4}-\d{2}-\d{2}" s)
                  (re-find #"(?i)\b(stop|hold|until|pause|freeze|resume|defer|cancel)\b" s)))))

(defn- classify-memory-hit
  [hit]
  (let [body (get-in hit [:entry :evidence/body])]
    (cond
      (not (map? body)) {:drop :malformed}
      (not= "claude-code" (:source body)) {:drop :not-memory}
      :else
      (let [project (some-> (:project body) str)
            slug (some-> (:name body) str)
            hook (str (or (:hook body) ""))]
        (cond
          (or (str/blank? project) (str/blank? slug)) {:drop :incomplete}
          (dated-directive? (str slug " " hook)) {:drop :dated-directive}
          :else
          (let [words (->> (str/split (str/trim hook) #"\s+")
                           (remove str/blank?)
                           (take 8))]
            {:item {:memory (str project "/" slug)
                    :display (str (readable-project project) "/" slug)
                    :score (:score hit)
                    :why (if (seq words) (str/join " " words) "keyword match")}}))))))

(defn- memory-item
  "One text-search hit whose body is a claude-code memory, as
   {:memory \"<project>/<slug>\" :display \"<readable>/<slug>\" :score :why}.
   The why is the memory's hook trimmed to 8 words. Nil for non-memory
   hits (turn records and lu situations share the index) and for dated
   directives (see dated-directive?). String bodies are malformed, never
   parsed: the memory-sidecar contract supplies a typed map."
  [hit]
  (:item (classify-memory-hit hit)))

(defn- nonzero-counts [counts]
  (into {} (filter (comp pos? val)) counts))

(defn- recall-from-response
  "Group one typed sidecar response by memory and count every rejected hit."
  [response]
  (let [classified (mapv classify-memory-hit (:results response))
        items (->> classified (keep :item) (group-by :memory)
                   (map (fn [[_ rows]]
                          (first (sort-by #(or (:score %) Double/NEGATIVE_INFINITY) > rows))))
                   (sort-by #(or (:score %) Double/NEGATIVE_INFINITY) >)
                   (take max-items) vec)
        dropped (nonzero-counts (frequencies (keep :drop classified)))]
    {:items items :dropped dropped}))

(defn- search-memories
  "One text-search for QUERY, memory-grouped items."
  [request-fn base query]
  (let [url (str base
                 "/api/alpha/evidence/text-search?q="
                 (URLEncoder/encode query "UTF-8")
                 "&source=memory-sidecar&limit=" recall-search-limit)]
    (recall-from-response (or (request-fn url) {}))))

(defn- recall-branch [request-fn base source query]
  (if (str/blank? (str query))
    {:source source :attempted? false :items []}
    (try
      (let [{:keys [items dropped]} (search-memories request-fn base query)]
        {:source source :attempted? true :dropped dropped
         :items (mapv #(assoc % :source (name source)) items)})
      (catch Throwable t
        {:source source :attempted? true :error (.getMessage t) :items []}))))

(defn- merge-items
  "Merge 驴-seeded and keyword items into the MAX-ITEMS slots, ALTERNATING
   with 驴 first (驴, keyword, 驴, ...). An item whose :memory already has
   a slot is skipped, so a duplicate never takes two slots; when one
   source has no unseen items left the other fills the rest. 11-11 merge
   pass: 驴-fills-every-slot-first was the one regression cause (UkLbCu:
   three weak 驴 hits took all slots and the keyword query never ran;
   vsC2tD: a 驴 item displaced a relevant keyword hit), while ni2vBM
   showed the 驴 seed itself is worth a slot."
  [lu-items kw-items]
  (let [first-unseen (fn [items seen] (first (remove #(contains? seen (:memory %)) items)))]
    (loop [seen #{} out [] prefer-lu? true]
      (let [lu-item (first-unseen lu-items seen)
            kw-item (first-unseen kw-items seen)
            pick (cond (and prefer-lu? lu-item) lu-item
                       (and (not prefer-lu?) kw-item) kw-item
                       ;; one side exhausted (or all duplicates): the
                       ;; other fills the remaining slots
                       lu-item lu-item
                       :else kw-item)]
        (if (or (nil? pick) (= max-items (count out)))
          (vec out)
          (recur (conj seen (:memory pick)) (conj out pick) (not prefer-lu?)))))))

(defn recall
  "One 狗 recall for the operator turn TEXT. BOTH queries run: the
   驴-seeded one (OPTS :lu-terms, see lu-terms) and the operator text's
   keyword query; their items are merged into the slots alternately
   (驴, keyword, 驴 — see merge-items), so neither source can starve
   the other. Each item records which source produced it (:source
   \"lu\" or \"keywords\"). Returns {:at :items [{:memory :display :score
   :why :source}...] :query-ms :query :query-source}, with :status
   \"none\" when no memory matched, \"partial\" when one attempted search
   failed, and \"failed\" only when every attempted search failed. Never
   throws. OPTS as per defaults; :request-fn receives the query URL and
   returns the parsed JSON response."
  ([text] (recall text {}))
  ([text opts]
   (let [opts (merge defaults opts)
         t0 (System/nanoTime)
         elapsed #(quot (- (System/nanoTime) t0) 1000000)
         request-fn (effective-request-fn opts)
         base (or (:base opts) minus40-base)
         lu-query (some->> (seq (:lu-terms opts)) (str/join " OR "))
         kw-query (keywords text)]
     (try
       (if (and (str/blank? (or lu-query "")) (str/blank? kw-query))
         {:status "none" :at (str (Instant/now)) :query-ms (elapsed) :query ""
          :query-source "none" :items []}
         (let [;; Start both reads together. HTTP and deref bounds are the same,
               ;; so an injected reader cannot hold the recall thread forever.
               tasks {:lu (future (recall-branch request-fn base :lu lu-query))
                      :keywords (future (recall-branch request-fn base :keywords kw-query))}
               branches
               (into {}
                     (map (fn [[source task]]
                            (let [r (deref task query-timeout-ms ::timeout)]
                              (if (= ::timeout r)
                                (do (future-cancel task)
                                    [source {:source source :attempted? true
                                             :error "query-timeout" :items []}])
                                [source r]))))
                     tasks)
               lu-items (get-in branches [:lu :items])
               kw-items (get-in branches [:keywords :items])
               items (merge-items lu-items kw-items)
               attempted (filter :attempted? (vals branches))
               failures (filter :error attempted)
               successes (- (count attempted) (count failures))
               dropped (nonzero-counts
                        (apply merge-with + (map #(or (:dropped %) {}) attempted)))
               status (cond
                        (and (seq failures) (pos? successes)) "partial"
                        (and (seq failures) (zero? successes)) "failed"
                        (empty? items) "none")]
           (cond-> {:at (str (Instant/now)) :query-ms (elapsed)
                    :query (str/join " || " (remove str/blank? [lu-query kw-query]))
                    :query-source (let [sources (set (map :source items))]
                                    (cond (= sources #{"lu"}) "lu"
                                          (= sources #{"keywords"}) "keywords"
                                          (seq sources) "mixed"
                                          (and lu-query (not (str/blank? kw-query))) "mixed"
                                          lu-query "lu"
                                          :else "keywords"))
                    :items items :dropped dropped}
             status (assoc :status status)
             (seq failures) (assoc :failures
                                   (mapv #(select-keys % [:source :error]) failures)))))
       (catch Throwable t
         {:status "failed" :reason (str "recall-error: " (.getMessage t))
          :at (str (Instant/now)) :query-ms (elapsed)
          :query (str (or lu-query kw-query)) :items []})))))

;; ------------------------------------------------- arrival-time compute

(declare stamp-recall memory-projects-dir)

(defonce ^:private ^ExecutorService executor
  (Executors/newSingleThreadExecutor
   (reify ThreadFactory
     (newThread [_ r] (doto (Thread. ^Runnable r "dog-recall") (.setDaemon true))))))

(defonce ^:private ^ExecutorService gcc-executor
  (Executors/newSingleThreadExecutor
   (reify ThreadFactory
     (newThread [_ r] (doto (Thread. ^Runnable r "dog-gcc") (.setDaemon true))))))

(def ^:private failure-kinds
  #{"dog/use-check-error" "dog/bury-error" "dog/gcc-error"})

(defn- failure-receipt!
  [store record-id field kind throwable]
  (try
    (let [store (if (fn? store) (store) store)]
      (when store
        (activity/record-failure! :dog kind)
        (turn-store/update-record!
         store record-id
         (fn [record]
           (let [existing (get record field)]
             (if (or (nil? existing)
                     (and (map? existing) (= "failed" (:status existing))))
               (assoc record field
                      {:at (str (Instant/now))
                       :status "failed"
                       :failure_kind (if (contains? failure-kinds kind)
                                       kind "dog/gcc-error")
                       :error (.getMessage ^Throwable throwable)})
               record))))))
    (catch Throwable receipt-error
      (println (str "[dog] failure receipt failed for " record-id " "
                    (name field) ": " (.getMessage receipt-error))))))

(defn- schedule-gcc! [opts writer record-id field]
  (when writer
    (.submit gcc-executor
             ^Runnable
             (bound-fn []
               (try
                 (let [st (let [s (:store opts)] (if (fn? s) (s) s))]
                   (writer (or (:dog-memory-config opts)
                               (mention-writer/default-config)) st record-id))
                 (catch Throwable t
                   (println (str "[dog] GCC projection failed for " record-id ": "
                                 (.getMessage t)))
                   (failure-receipt! (:store opts) record-id field
                                     "dog/gcc-error" t)))))))

(defn- publish!
  "Cache RECALL for RECORD-ID. A typed absence is cached too, so the
   provider can record it; only a non-map is dropped."
  [record-id recall]
  (when (and (turn-store/record-id? (str record-id)) (map? recall))
    (swap! !recalls assoc (str record-id) recall))
  recall)

(defn prepare-async!
  "Kick the background recall for RECORD-ID's :source_text when it is
   not already cached or in flight. Returns immediately."
  [opts record-id]
  (let [record-id (str record-id)]
    (when (and (turn-store/record-id? record-id)
               (not (off? opts))
               (not (contains? @!recalls record-id))
               (not (contains? @!in-flight record-id)))
      (swap! !in-flight conj record-id)
      (.submit executor
               ^Runnable
               ;; bound-fn conveys the caller's dynamic bindings
               ;; (*request-fn*, prompt-line/*turn-record-store*) onto the
               ;; executor thread, as prompt-line's submit-provider does.
               (bound-fn []
                 (activity/with-activity :dog {:turn record-id}
                   (activity/add-detail! {:step "recall"})
                   (try
                     (let [store (let [s (:store opts)] (if (fn? s) (s) s))
                           record (when store (turn-store/read-record store record-id))]
                       (if (and (map? record)
                              (not (str/blank? (str (:source_text record)))))
                       (publish! record-id
                                 (stamp-recall
                                  (or (:memory-projects-dir opts) memory-projects-dir)
                                  (recall (:source_text record)
                                          (assoc opts :lu-terms
                                                 (try (lu-terms store record-id)
                                                      (catch Throwable _ nil))))
                                  record))
                       ;; No record or no operator text: a typed absence, so
                       ;; the render records it instead of re-kicking forever.
                       (publish! record-id
                                 {:status "none" :reason "no-source-text"
                                  :at (str (Instant/now)) :query-ms 0 :items []})))
                   (catch Throwable t
                     (publish! record-id
                               {:status "failed" :reason (str "prepare-error: " (.getMessage t))
                                :at (str (Instant/now)) :query-ms 0 :items []}))
                   (finally
                     (swap! !in-flight disj record-id))))))))
  nil)

(declare prepare-use-check! prepare-bury!)

(defn handle-event
  "One turn-service event. On :recorded, prepare the recall for the new
   record's source text on this namespace's own daemon thread. On
   :settled — the event that follows attach-happened!'s :reply_text
   write (settle-evidence! writes its packet once reading AND happened
   summary both exist, in either arrival order; the bounded no-reply
   path fires it after :settle-evidence-delay, where the use check
   records \"no-reply\") — run the post-hook use check for the settled
   record. Skips non-operator records and everything when the
   off-switch exists. Never throws."
  [opts {:keys [event id]}]
  (when (and (= :recorded event) id (not (off? opts)))
    (try
      (let [store (let [s (:store opts)] (if (fn? s) (s) s))]
        (when-let [record (and store
                               (turn-store/record-id? (str id))
                               (turn-store/read-record store (str id)))]
          (when (and (= "operator" (or (:origin record) "operator"))
                     (not (str/blank? (str (:source_text record)))))
            (prepare-async! opts (str id)))))
      (catch Throwable _ nil)))
  (when (and (= :settled event) id (not (off? opts)))
    (try
      (when (and (let [s (:store opts)] (if (fn? s) (s) s))
                 (turn-store/record-id? (str id)))
        (prepare-use-check! opts (str id)))
      (catch Throwable _ nil))))

(defn start!
  "Register the 狗 recall listener on turn-service events. OPTS as per
   defaults plus :store (turn-store, or a 0-arg fn resolved at event
   time). Re-registering replaces the listener."
  [opts]
  (turn-service/add-turn-listener!
   ::dog-recall
   (fn [event]
     (.submit executor ^Runnable #((resolve `handle-event) opts event))))
  nil)

(defn- live-service []
  (try (some-> (requiring-resolve 'futon3c.transport.http/xiang-bell-service) deref (apply []))
       (catch Throwable _ nil)))

(defn start-live!
  "Wire the listener to the running service."
  []
  (start! {:store (fn [] (some-> (live-service) :config :store))
           :late-gcc-writer dog-memory/write-late-turn!
           :use-gcc-writer dog-memory/write-use-turn!
           :buried-gcc-writer dog-memory/write-buried-turn!}))

;; ---------------------------------------------------------------- provider

;; ------------------------------------------------------- post-hook: use check

(def memory-projects-dir
  "Where a memory handle (\"project/slug\") lives on disk:
   <dir>/<project>/memory/<slug>.md. The file is the canonical source
   the minus40 store ingests, so reading it is an exact address (no FTS
   ambiguity) and puts no load on :7093 — the recall's :memory handles
   are exactly these project/slug pairs (verified against the live
   11-11 recalls: -home-joe*, zai-*, 象-* projects all resolve here)."
  (or (System/getenv "FUTON3C_CLAUDE_PROJECTS_ROOT")
      (str (System/getProperty "user.home") "/.claude/projects")))

(def bury-project
  "The dedicated minus40 project for memories 狗 buries: their files
   live under <memory-projects-dir>/狗/memory/, so no seat's own project
   or hand-maintained MEMORY.md index is touched (ingest_hook excludes
   MEMORY.md and memory_assert refuses it as a name)."
  "狗")

(def bury-off-switch-path
  "The bury off-switch, next to dog-off: when this file exists the bury
   write (file + store doc) does nothing. The recall and the use check
   are unaffected (dog-off still disables the whole hook)."
  "/home/joe/code/data/minus40/dog-bury-off")

(def ^:dynamic *bury-off-switch-path*
  "Seam over the bury off-switch path so tests never touch the real one."
  nil)

(defn- bury-off? [opts]
  (try (.isFile (io/file (str (or (:bury-off-switch opts) *bury-off-switch-path*
                                  bury-off-switch-path))))
       (catch Throwable _ false)))

(defn memory-body
  "The body of memory HANDLE (\"project/slug\") from its file under
   MEMORY-PROJECTS-DIR. Nil when the handle is malformed or the file is
   missing (the echo half of the use check then has nothing to measure;
   the named half still works)."
  ([handle] (memory-body memory-projects-dir handle))
  ([dir handle]
   (let [[project slug] (str/split (str handle) #"/" 2)]
     (when (and (seq project) (seq slug))
       (let [f (io/file (str dir) project "memory" (str slug ".md"))]
         (when (.isFile f) (slurp f)))))))

(defn- content-bigrams
  "The set of adjacent distinctive-content-word pairs of S: the same
   normalisation as content-terms (stopwords and ≤3-letter words
   dropped, FTS-significant characters stripped, lowercased) but keeping
   order and duplicates, then adjacent pairs."
  [s]
  (let [ws (->> (str/split (str/replace (str s) #"[^0-9A-Za-z\-]+" " ") #"\s+")
                (map str/lower-case)
                (filter #(and (> (count %) 3)
                              (not (contains? stopwords %)))))]
    (set (partition 2 1 ws))))

;; ------------------------------------------------------- packet C: strata
;; E-dog-helps §2 "Whether the seat could already see the memory": stamp
;; each recalled item at recall time with its stratum (project, frontmatter
;; type, seat-index membership, age). These cannot be rebuilt later —
;; memories are edited and seats move.

(defn- frontmatter-field
  "FIELD (e.g. \"type\", \"modified\") from a memory file's YAML-ish
   frontmatter, or nil."
  [text field]
  (some->> (re-find (re-pattern (str "(?m)^  " field ": (.+)$")) (str text))
           second str/trim))

(defn- memory-file [dir handle]
  (let [[project slug] (str/split (str handle) #"/" 2)]
    (when (and (seq project) (seq slug))
      (let [f (io/file (str dir) project "memory" (str slug ".md"))]
        (when (.isFile f) f)))))

(defn- age-days
  "Whole days since the memory was last modified: the frontmatter
   `modified` when present (it is the author's own claim), else the
   file's mtime. Nil with no file."
  ^Long [^java.io.File f text]
  (when f
    (let [modified (frontmatter-field text "modified")
          epoch (if (seq modified)
                  (try (.toEpochMilli (Instant/parse (str modified)))
                       (catch Throwable _ (.lastModified f)))
                  (.lastModified f))]
      (quot (- (System/currentTimeMillis) epoch) 86400000))))

(defn- seat-project-dir
  "The ~/.claude/projects/<dir> a Claude seat's session ran in, found by
   its transcript (<dir>/<session-id>.jsonl — the futon session id IS the
   Claude session uuid; verified 2026-11-12: ed69fb38 → -home-joe-code).
   Nil when no transcript matches."
  [projects-root session-id]
  (when (seq (str session-id))
    (some (fn [^java.io.File d]
            (let [f (io/file d (str session-id ".jsonl"))]
              (when (.isFile f) d)))
          (.listFiles (io/file projects-root)))))

(defn- in-seat-index
  "Whether the answering seat's own memory index (the MEMORY.md of the
   project directory its session ran in) lists this memory's slug.
   \"n/a\" for non-Claude seats, \"unknown\" when the session→project
   mapping fails, \"no-index\" when that project has no memory/MEMORY.md,
   true/false otherwise. Typed, never guessed."
  [projects-root record item]
  (let [agent (str (:agent_id record))]
    (if-not (str/starts-with? agent "claude")
      "n/a"
      (let [dir (seat-project-dir projects-root (:session_id record))]
        (if-not dir
          "unknown"
          ;; The index is <project>/memory/MEMORY.md (claude-13's review
          ;; of 31ca6884e: the first cut read <project>/MEMORY.md, which
          ;; never exists, and reported every item false).
          (let [idx (io/file dir "memory" "MEMORY.md")
                slug (second (str/split (str (:memory item)) #"/" 2))]
            (if-not (.isFile idx)
              "no-index"
              (str/includes? (slurp idx) (str slug ".md")))))))))

(defn stamp-item
  "Packet C: one recalled ITEM gains :project, :type (frontmatter
   metadata.type, \"unknown\" with no file), :in-seat-index, and
   :age-days (frontmatter `modified` when present, else file mtime).
   File reads only; no store queries."
  ([item record] (stamp-item memory-projects-dir item record))
  ([dir item record]
   (let [handle (:memory item)
         project (first (str/split (str handle) #"/" 2))
         f (memory-file dir handle)
         text (when f (slurp f))]
     (assoc item
            :project project
            :type (or (and f (frontmatter-field text "type")) "unknown")
            :in-seat-index (in-seat-index dir record item)
            :age-days (age-days f text)))))

(defn stamp-recall
  "Stamp every item of RECALL (packet C). Typed absences have no items."
  [dir recall record]
  (if (seq (:items recall))
    (update recall :items (fn [items] (mapv #(stamp-item dir % record) items)))
    recall))

(def echo-min-shared
  "Shared distinctive content bigrams needed for \"echoed\" (see use-check)."
  2)

(defn use-check
  "狗 post-hook, part 1 (Joe 2026-11-11: \"see whether any of these
   memories were actually used/useful\", reading the operator record).
   Pure: RECORD is the operator turn record (uses its :dog_recall items
   and :reply_text); MEMORY-BODIES maps each recalled :memory handle to
   its body text (see memory-body). Returns {:at :status \"ok\"
   :surfaced-memory-ids :used-memory-ids :items [{:memory :used :kind
   :evidence}]} — the id vectors deliberately carry the
   memory_contract/use-receipt field names (surfaced ⊇ used), so a
   later receipt writer can adopt the result without strain.

   :kind per item:
   - \"named\"   — the reply names the memory: its slug or full
                 project/slug handle appears verbatim in the reply text;
   - \"echoed\"  — the reply restates the memory's content, defined as
                 at least echo-min-shared (2) shared DISTINCTIVE
                 CONTENT BIGRAMS (see content-bigrams) between the reply
                 and the memory body. kimi-1's first cut (d415a2093) set
                 the threshold at 1: over the 12 operator turns of
                 2026-11-11 with dog_recall items and a reply (22
                 items), the 18 judged unused share 0 bigrams with their
                 reply. But the 3 judged used were all caught by name,
                 so no real item tested the echo half, and the first
                 live turn after loading (turn-WHNTlI, claude-13's
                 review) counted kinesis-vdrive-editing as echoed on the
                 one bigram \"mode line\" in a reply about a music
                 player's mode line. With its slug mentions removed, the
                 vsC2tD reply still shares 3 bigrams with
                 kimi-unique-requisition, so 2 keeps that case. (Raw
                 shared-TERM counts do not separate: judged-unused
                 items reach 28 shared terms on generic vocabulary.)
   - \"unused\"  — neither.
   An item whose body is unavailable can only be named or unused; its
   :evidence says so.

   Typed absences instead of :status \"ok\": \"no-recall\" (the record
   has no dog_recall items), \"no-reply\" (no :reply_text yet)."
  [record memory-bodies]
  (let [items (get-in record [:dog_recall :items])
        reply (str (:reply_text record))]
    (cond
      (not (seq items))
      {:at (str (Instant/now)) :status "no-recall" :items []}

      (str/blank? reply)
      {:at (str (Instant/now)) :status "no-reply"
       :surfaced-memory-ids (mapv :memory items) :items []}

      :else
      (let [reply-bigrams (content-bigrams reply)
            checked
            (mapv (fn [{:keys [memory]}]
                    (let [handle (str memory)
                          slug (peek (str/split handle #"/"))
                          body (get memory-bodies handle)]
                      (cond
                        (and (seq slug)
                             (or (str/includes? reply handle)
                                 (str/includes? reply slug)))
                        {:memory handle :used true :kind "named"
                         :evidence (str "reply names \"" slug "\"")}

                        (str/blank? (str body))
                        {:memory handle :used false :kind "unused"
                         :evidence "memory body unavailable; not named in reply"}

                        :else
                        (let [shared (seq (set/intersection
                                           reply-bigrams (content-bigrams body)))]
                          (if (<= echo-min-shared (count shared))
                            {:memory handle :used true :kind "echoed"
                             :evidence (str "shared bigrams: "
                                            (str/join ", "
                                                      (take 4 (map #(str "\"" (str/join " " %) "\"")
                                                                   shared))))}
                            {:memory handle :used false :kind "unused"
                             :evidence (if shared
                                         (str "one shared bigram (below " echo-min-shared "): "
                                              (str/join " " (first shared)) "; not named")
                                         "no shared distinctive bigrams; not named")})))))
                  items)]
        {:at (str (Instant/now)) :status "ok"
         :surfaced-memory-ids (mapv :memory checked)
         :used-memory-ids (vec (map :memory (filter :used checked)))
         :items checked}))))

(defn- prepare-use-check!
  "The post-hook for RECORD-ID, run on this namespace's executor: read
   the settled record, run use-check over its :dog_recall items and
   :reply_text, and write the result onto the record as :dog_use (as
   dog_recall is written by prompt-line). Records with no :dog_recall —
   most turns — are skipped; a dog_recall typed absence yields the
   \"no-recall\" dog_use. Never throws."
  [opts record-id]
  (.submit executor
           ^Runnable
           (bound-fn []
             (activity/with-activity :dog {:turn record-id}
               (activity/add-detail! {:step "use-check"})
               (try
                 (let [store (let [s (:store opts)] (if (fn? s) (s) s))
                       record (when store (turn-store/read-record store record-id))]
                   (when (map? record)
                   ;; Preserve what arrived after a not-ready render as a
                   ;; separate, explicitly undelivered fact.
                   (let [cached (cached-recall record-id)]
                     (when (and (= "not-ready"
                                   (try (get-in record [:dog_recall :status])
                                        (catch Throwable _ nil)))
                                (seq (:items cached))
                                (nil? (:dog_recall_late record)))
                       (turn-store/update-record!
                        store record-id
                        #(if (:dog_recall_late %) %
                           (assoc % :dog_recall_late (assoc cached :delivered false))))
                       (schedule-gcc! opts (:late-gcc-writer opts) record-id
                                      :dog_recall_late_gcc)))
                   ;; The renderer's GCC projection is normally complete long
                   ;; before :settled. One brief retry covers an in-flight write;
                   ;; the turn field is never a fallback.
                   (let [record (assoc record :id record-id)
                         marker (:dog_recall_gcc record)
                         _ (when-not marker (Thread/sleep 250))
                         record (if marker record (turn-store/read-record store record-id))
                         marker (:dog_recall_gcc record)
                         recall (if marker
                                  ((or (:recall-reader opts) dog-memory/read-recall)
                                   (or (:recall-config opts) (mention-writer/default-config))
                                   (assoc record :id record-id))
                                  {:status "pending" :items []})
                         items (:items recall)
                         bodies (into {} (keep (fn [{:keys [memory]}]
                                                 (when-let [b (memory-body memory)]
                                                   [(str memory) b])))
                                      items)
                         result (try (if (= "pending" (:status recall))
                                       {:at (str (Instant/now)) :status "pending" :items []}
                                       (use-check (assoc record :dog_recall recall) bodies))
                                     (catch Throwable t
                                       {:at (str (Instant/now)) :status "failed"
                                        :reason (str "use-check-error: " (.getMessage t))
                                        :items []}))]
                     (turn-store/update-record! store record-id
                                                #(assoc % :dog_use result))
                     (schedule-gcc! opts (:use-gcc-writer opts) record-id
                                    :dog_use_gcc))))
               (catch Throwable t
                 (println (str "[dog] use-check failed for " record-id ": "
                               (.getMessage t)))
                 (failure-receipt! (:store opts) record-id :dog_use
                                   "dog/use-check-error" t)))
           ;; Bury after dog_use: Joe's rulings on the settled turn
           ;; become memories at once (prepare-bury! skips non-operator
           ;; records and records its own typed absences as :dog_buried).
           (try
             (let [store (let [s (:store opts)] (if (fn? s) (s) s))
                   record (when store (turn-store/read-record store record-id))]
               (when (and (map? record)
                          (= "operator" (or (:origin record) "operator")))
                 (prepare-bury! opts record-id record)))
             (catch Throwable t
               (println (str "[dog] bury failed for " record-id ": "
                             (.getMessage t)))
               (failure-receipt! (:store opts) record-id :dog_buried
                                 "dog/bury-error" t)))))))

;; ------------------------------------------- post-hook part 2a: bury selection
;; Which memories a settled turn would bury, and (in the commit message /
;; review bell) where they would go. NO WRITES in this packet.

(def ^:private bury-act-kinds
  "Joe's rulings and directions, by 象 act kind (turn_record's vocabulary):
   :constrain, :disagree (his correction of the seat), :approve and
   :accept (approve-of-a-proposal — the vocabulary splits them:
   \"you're right\" vs \"go ahead\"), :redirect and :prioritize (added to
   claude-13's proposed four — in this vocabulary Joe's directions
   arrive as redirect, \"rather than / what we should do is\": the
   E-futon-questions ruling on turn-RgkbTi is a :redirect act, and
   6iW6zf's \"one breakout example would be better than diluting\" is
   :prioritize), and :ask-action EXCEPT questions (a request is a
   direction; \"Isn't this a little bit like beam search?\" is not).
   Not buried: status reports (:report), restatements, proposals
   (:propose is a suggestion, not a ruling), clarifying questions."
  #{:constrain :disagree :approve :accept :redirect :prioritize :ask-action})

(def ^:private assent-phrases
  "Assent and praise phrases stripped before an approval's content is
   measured (2b review): bare go-aheads and praise are not buried."
  ["ok" "okay" "yes" "please" "i'm happy for you to" "i'm happy" "i agree"
   "i approve" "that's great" "that's a good fit" "sounds good" "looks good"
   "good news" "you're right" "well done" "go ahead" "i'd say" "i think"
   "anyway" "good" "great" "nice" "so,"])

(def ^:private directive-markers
  "A word that makes an approval a DIRECTION (about future action), not
   assent about work already done."
  #{"continue" "should" "must" "need" "keep" "use" "rather" "instead"
    "enough" "accept" "move" "retain" "want" "prefer" "hold" "onboard"})

(def ^:private approval-min-content-terms 5)

(defn- approval-with-content?
  "2b rule: an :approve/:accept act is buried only when it carries
   content beyond assent — at least APPROVAL-MIN-CONTENT-TERMS
   distinctive content words after the assent-phrases are stripped, AND
   at least one directive-marker word. Justified from the 14-row 11-11
   table: the two must-bury approvals strip to 6–7 content terms with a
   marker (UkLbCu \"…continue the remaining packets with chained or
   parallel dispatches\" → 6 terms, marker continue; PeSYc2 \"proposal
   recurs is enough … we should onboard the 84\" → 7 terms, markers
   enough/accept/should); the five praise/go-ahead approvals strip to
   ≤3 terms (vsC2tD \"OK please send pattern-index packet 3\" → 3;
   63aK24's praise → 3; 6iW6zf's two → 2–3) or carry no marker
   (RgkbTi's praise → 7 terms but no directive word). Threshold 5 sits
   between 3 and 6.
   Deictic approvals (\"your 3-step plan is good\") never pass this test
   in the table, and the record's :reply_to is mark-based — it does not
   reach the earlier reply's text (checked turn-6iW6zf/63aK24/RgkbTi:
   :replies empty) — so the approved paragraph cannot be quoted from
   this record: deictic approvals are SKIPPED, not expanded."
  [text]
  (let [stripped (reduce (fn [s phrase]
                           (str/replace s (re-pattern (str "(?iu)\\b"
                                                           (java.util.regex.Pattern/quote phrase)
                                                           "\\b")) " "))
                         (str text) assent-phrases)
        terms (content-terms stripped)
        lowered (set (map str/lower-case terms))]
    (and (<= approval-min-content-terms (count terms))
         (boolean (seq (set/intersection lowered directive-markers))))))

(defn- bury-slug
  "A kebab slug for a buried memory: who, the ruling's date, then up to
   six distinctive content words of the quoted text."
  [who date text]
  (let [words (->> (content-terms text) (take 6) (map str/lower-case))]
    (str who "-" date (when (seq words) (str "-" (str/join "-" words))))))

(defn- act-text
  "Joe's full words for ACT: the span [:start :end) of the record's
   :source_text (offsets are Unicode code points, zero-based, end
   exclusive; the record's :offset_unit), falling back to the act's
   :text. The act's :text is cut at 120 characters with an ellipsis
   (claude-13's review of 4fc17816f: RgkbTi's excursion ruling was buried
   ending \"b/c it onl…\"), so it is not the verbatim quote."
  [record act]
  (let [src (str (:source_text record))
        {:keys [start end]} act
        n (.codePointCount src 0 (count src))]
    (str/trim
     (if (and (integer? start) (integer? end) (<= 0 start end n))
       (subs src (.offsetByCodePoints src 0 (int start))
             (.offsetByCodePoints src 0 (int end)))
       (str (:text act))))))

(defn- ruling-candidate
  "One bury candidate from operator ACT (index I) of RECORD: Joe's act
   text, quoted verbatim with its date."
  [record i act]
  (let [text (act-text record act)
        date (subs (str (:created_at record)) 0 (min 10 (count (str (:created_at record)))))
        kind (name (:kind act))
        ;; the record id rides each act as :record; :turn_id is the
        ;; session's turn counter, not the record id
        record-id (str (or (:record act) (:turn_id record)))]
    {:slug (bury-slug "joe" date text)
     :description (let [d (str "Joe " date " (" kind ", " record-id "): " text)]
                    (if (> (count d) 79) (str (subs d 0 76) "...") d))
     :body (str "status: buried by 狗 " date " from " record-id ", not yet used\n\n"
                "Joe " date ", " record-id " (" kind " act " (:id act) "), verbatim:\n\n\""
                text "\"")
     :basis {:record record-id :act-index i :act-id (str (:id act)) :kind kind
             :range (when (and (integer? (:start act)) (integer? (:end act)))
                      [(:start act) (:end act)])}}))

(defn- retraction-candidate
  "The reply's correction of itself after Joe said it was wrong: RECORD
   has an operator :disagree act and the reply carries a 🈹 (retract)
   mark. The candidate is the 🈹 paragraph — referent quote plus the
   correction — verbatim."
  [record]
  (let [reply (str (:reply_text record))
        disagree? (some #(and (= "operator" (:author %))
                              (= "disagree" (name (:kind %))))
                        (:acts record))
        idx (str/index-of reply "🈹")]
    (when (and disagree? idx)
      (let [end (or (str/index-of reply "\n\n" idx) (count reply))
            paragraph (str/trim (subs reply idx end))
            date (subs (str (:created_at record)) 0 (min 10 (count (str (:created_at record)))))
            record-id (str (or (some #(and (= "operator" (:author %)) (:record %))
                                   (:acts record))
                               (:turn_id record)))]
        {:slug (bury-slug "dog-retraction" date paragraph)
         :description (let [d (str "Retracted " date " (" record-id "): "
                                   (str/replace paragraph #"\s+" " "))]
                        (if (> (count d) 79) (str (subs d 0 76) "...") d))
         :body (str "status: buried by 狗 " date " from " record-id ", not yet used\n\n"
                    "The seat's reply on " record-id " retracted and corrected itself after Joe's "
                    "disagree, " date ", verbatim:\n\n\"" paragraph "\"")
         :basis {:record record-id :kind "retract"}}))))

(defn- candidate-check-text
  "The text a candidate is checked against minus40 with: Joe's words (the
   act span, or the retraction paragraph) — NOT the description+body, whose
   \"status: buried by 狗 <date> ... verbatim:\" wrapper shares boilerplate
   bigrams with every other buried memory of the same day and kind
   (observed 2026-11-12: UkLbCu's ruling matched 12 memories on wrapper
   text). The shared-bigrams test must be about the content."
  [record candidate]
  (let [acts (vec (:acts record))
        act-index (get-in candidate [:basis :act-index])]
    (if (integer? act-index)
      (act-text record (nth acts act-index))
      (some->> (re-find #"(?s)verbatim:\n\n\"(.*)\"\s*$" (:body candidate))
               second))))

(defn- said-again-entry
  "The packet-D record of one suppressed candidate: Joe's words, the act
   they came from, and the existing memories that already held them."
  [record candidate matches]
  {:act (get-in candidate [:basis :act-id])
   :kind (get-in candidate [:basis :kind])
   :range (get-in candidate [:basis :range])
   :text (candidate-check-text record candidate)
   :memory-ids (vec (distinct (map :memory matches)))
   :shared (vec (distinct (mapcat :shared matches)))})

(defn bury-split
  "bury-candidates with the suppressions kept: {:kept [...] :suppressed
   [said-again entries]}. A suppressed candidate is a \"said again\"
   event (E-dog-helps §3 metric D3): Joe ruled something a memory
   already held. OPTS :known-detail-fn (fn [candidate-text] → seq of
   {:memory :shared}); the legacy :known-fn (handles only) is accepted
   and adapted. nil checks nothing."
  ([record] (bury-split record {}))
  ([record {:keys [known-fn known-detail-fn]}]
   (let [acts (vec (:acts record))
         rulings (keep-indexed
                  (fn [i act]
                    (let [kind (some-> (:kind act) name keyword)
                          text (act-text record act)]
                      (when (and (= "operator" (:author act))
                                 (contains? bury-act-kinds kind)
                                 ;; a question is not a ruling
                                 (not (str/ends-with? text "?"))
                                 ;; bare assent and praise are not rulings
                                 (or (not (contains? #{:approve :accept} kind))
                                     (approval-with-content? text)))
                        (ruling-candidate record i act))))
                  acts)
         retraction (retraction-candidate record)
         candidates (cond-> (vec rulings) retraction (conj retraction))
         detail-fn (or known-detail-fn
                       (when known-fn
                         (fn [text] (mapv (fn [m] {:memory m :shared []})
                                          (known-fn text)))))]
     (if detail-fn
       (reduce (fn [acc c]
                 (let [matches (detail-fn (candidate-check-text record c))]
                   (if (seq matches)
                     (update acc :suppressed conj
                             (said-again-entry record c matches))
                     (update acc :kept conj c))))
               {:kept [] :suppressed []}
               candidates)
       {:kept candidates :suppressed []}))))

(defn bury-candidates
  "狗 post-hook, part 2a (SELECTION ONLY — no writes): the memories one
   settled operator RECORD would bury. Buries Joe's own rulings and
   directions — his acts of the bury-act-kinds, quoted verbatim with
   their date — plus the reply's 🈹 self-correction when Joe disagreed
   (retraction-candidate). Anything minus40 already returns for the
   same text is suppressed: OPTS :known-fn (fn [candidate-text] → seq
   of existing memory handles) is queried with the candidate's text —
   the same text-search the recall uses; nil (the pure default) checks
   nothing. Returns [{:slug :description :body :basis}] where :basis
   cites the record id and the act index. The suppressions themselves
   are kept by bury-split and recorded as dog_buried :said-again."
  ([record] (bury-candidates record {}))
  ([record opts] (:kept (bury-split record opts))))

(defn- search-memories-uncapped
  "All memory items minus40 returns for QUERY — no MAX-ITEMS cut.
   known-memories must see the whole store's answer, not the recall's
   top-3: a memory that already holds Joe's ruling can rank below the
   recall's display cut (observed 2026-11-12: the buried UkLbCu memory
   ranked 4th by FTS score and was never considered)."
  [request-fn base query]
  (let [url (str base
                 "/api/alpha/evidence/text-search?q="
                 (URLEncoder/encode query "UTF-8")
                 "&limit=" search-limit
                 ;; memories only: the live futon1b's text search defaults to
                 ;; scope=acts, which excludes them (2026-11-12 migration)
                 "&scope=all&tags=source%2Fclaude-code")]
    (->> (:results (or (request-fn url) {}))
         (keep memory-item)
         vec)))

(defn known-memories-detailed
  "known-memories with the evidence kept: [{:memory <handle> :shared
   [<shared distinctive bigrams>]}] — which existing memories matched
   TEXT and on what. The said-again record (packet D) needs both."
  [request-fn base text]
  (let [query (keywords text)
        text-bigrams (content-bigrams text)]
    (when-not (str/blank? query)
      (->> (search-memories-uncapped request-fn base query)
           (keep (fn [{:keys [memory]}]
                   (let [body (memory-body memory)
                         shared (when-not (str/blank? (str body))
                                  (set/intersection text-bigrams
                                                    (content-bigrams body)))]
                     (when (and shared (<= echo-min-shared (count shared)))
                       {:memory memory :shared (vec shared)}))))
           (vec)))))

(defn known-memories
  "The production :known-fn for bury-candidates: memories minus40 already
   returns for TEXT, run through the recall's own text-search (GET
   only), then confirmed by content — at least ECHO-MIN-SHARED (2)
   shared distinctive bigrams between TEXT and the existing memory's
   body. The 2a evaluation's probe used 1 bigram and suppressed the
   vDBr4L retraction on the generic pair \"question mode\"; 2 is the
   use check's echo threshold (turn-WHNTlI's single-bigram false
   positive is why that threshold exists)."
  [request-fn base text]
  (mapv :memory (known-memories-detailed request-fn base text)))

;; ---------------------------------------------------------------- bury write

(def ^:private minus40-author "minus40-import")

(defn- sha20 [^String s]
  (let [digest (.digest (java.security.MessageDigest/getInstance "SHA-256")
                        (.getBytes s "UTF-8"))]
    (subs (apply str (map #(format "%02x" %) digest)) 0 20)))

(defn- iso-millis
  "Instant MS as ingest_hook's iso(): yyyy-MM-ddTHH:mm:ss.SSSZ."
  [ms]
  (.format (.withZone (java.time.format.DateTimeFormatter/ofPattern
                       "yyyy-MM-dd'T'HH:mm:ss.SSS'Z'")
                      java.time.ZoneOffset/UTC)
           (java.time.Instant/ofEpochMilli ms)))

(defn bury-file-text
  "The exact file text for one buried memory CANDIDATE: frontmatter
   (name, description, metadata.type buried — the store indexes the
   type as the memory's :kind, which is what distinguishes a buried
   memory) then the candidate body (its first line is the status line)."
  [{:keys [slug description body]}]
  (str "---\nname: " slug "\ndescription: " description "\nmetadata:\n  type: buried\n---\n"
       body "\n"))

(defn bury-store-docs
  "The two store documents for one buried memory file, in the EXACT
   shape minus40's ingest_hook.py writes (its evidence_doc l.~160–175,
   version_doc l.~178–187; pinned by test against a real stored
   document fetched by GET): an :evidence entry whose body carries
   :source \"claude-code\" (what the recall's memory-item filter
   matches) plus a :memory/version hyperedge. The existing minus40
   entry points (ingest_hook.py run, m40_mcp.py memory_assert) all
   also write hook state/log under ~/code/data/minus40, which this
   packet's rules forbid — so the shape is re-implemented, author and
   sources included, and crystallise treats a buried memory exactly
   like a hook-ingested one."
  [{:keys [slug description]} text modified-ms]
  (let [project bury-project
        file (str slug ".md")
        mid (str "cc:" project "/" slug)
        at (iso-millis modified-ms)
        fm (str "name: " slug "\ndescription: " description "\nmetadata:\n  type: buried")
        body-text (let [i (str/index-of text "\n---\n")]
                    (subs text (+ i 5)))
        eid (str "e-m40-" (sha20 (str mid "\n" text)))
        evidence {:evidence/id eid
                  :evidence/type :memory
                  :evidence/claim-type :assert
                  :evidence/author minus40-author
                  :evidence/subject {:ref/type :memory :ref/id mid}
                  :evidence/at at
                  :evidence/body {:name slug
                                  :hook description
                                  :kind "buried"
                                  :body body-text
                                  :source "claude-code"
                                  :project project
                                  :file file
                                  :frontmatter fm
                                  :exact true
                                  :sources ["hook"]}
                  :evidence/tags [:memory :memory/assert :source/claude-code :memory/version]}
        version {:hx/id (str "hx-m40-version-" (sha20 mid))
                 :hx/type :memory/version
                 :hx/endpoints [mid eid]
                 :hx/props {:roles {:memory mid :version eid} :exact true :at at}
                 :hx/valid-time at}]
    [evidence version]))

(defn- post-edn!
  "One EDN POST to the minus40 store, as ingest_hook's post() does
   (content-type application/edn, x-penholder joe; 409 duplicate is a
   quiet reuse). Returns the HTTP status."
  [base path doc]
  (let [req (-> (HttpRequest/newBuilder (URI/create (str base path)))
                (.timeout (Duration/ofMillis query-timeout-ms))
                (.header "content-type" "application/edn")
                (.header "accept" "application/edn")
                (.header "x-penholder" "joe")
                (.method "POST" (HttpRequest$BodyPublishers/ofString (pr-str doc)))
                .build)
        resp (.send (HttpClient/newHttpClient) req (HttpResponse$BodyHandlers/ofString))]
    (.statusCode resp)))

(defn bury-one!
  "Write one bury CANDIDATE: the memory file under
   <bury-dir>/<slug>.md (NEVER overwriting — an existing slug is
   skipped and recorded) and then, at once, the store documents (so the
   next turn's recall finds the memory without waiting for some Claude
   seat's PostToolUse ingest_hook run). OPTS :bury-dir (default
   <memory-projects-dir>/狗/memory), :ingest-fn (fn [candidate text
   modified-ms] → HTTP statuses; default posts bury-store-docs to
   :7093). Returns {:slug :path :status \"buried\"|\"exists\"|\"failed\"}."
  [opts {:keys [slug basis] :as candidate}]
  (let [dir (io/file (str (or (:bury-dir opts)
                              (str memory-projects-dir "/" bury-project "/memory"))))
        path (io/file dir (str slug ".md"))]
    (if (.exists path)
      {:slug slug :path (str path) :status "exists" :basis basis}
      (try
        (let [text (bury-file-text candidate)]
          (.mkdirs dir)
          (spit path text)
          (let [modified-ms (.lastModified path)
                ingest (or (:ingest-fn opts)
                           (fn [cand t ms]
                             (mapv (fn [[path doc]] (post-edn! (or (:base opts) minus40-base) path doc))
                                   [[ "/api/alpha/evidence" (first (bury-store-docs cand t ms))]
                                    ["/api/alpha/hyperedge" (second (bury-store-docs cand t ms))]])))]
            (ingest candidate text modified-ms))
          {:slug slug :path (str path) :status "buried" :basis basis})
        (catch Throwable t
          {:slug slug :path (str path) :status "failed" :basis basis
           :reason (str "bury-error: " (.getMessage t))})))))

(defn- prepare-bury!
  "The bury half of the post-hook, run after dog_use is written: bury
   each kept candidate (suppress what minus40 already knows) and record
   :dog_buried on the record — {:status \"ok\" :items [...] :said-again [...]}
   or a typed absence: \"off\" (bury off-switch), \"none\" (no candidates),
   \"failed\". :said-again (packet D, E-dog-helps §3 D3) rides every
   settled turn — empty when nothing was suppressed, regardless of the
   arm. Never throws."
  [opts record-id record]
  (try
    (let [record-id (str record-id)
          store (let [s (:store opts)] (if (fn? s) (s) s))]
      (when (and store (turn-store/record-id? record-id))
        (let [result
              (cond
                (bury-off? opts) {:at (str (Instant/now)) :status "off" :items []}
                :else
                (let [request-fn (effective-request-fn opts)
                      base (or (:base opts) minus40-base)
                      {:keys [kept suppressed]}
                      (bury-split
                       record {:known-detail-fn
                               (fn [text]
                                 (known-memories-detailed request-fn base text))})]
                  ;; :said-again rides every settled turn (empty when none),
                  ;; regardless of the arm (packet D, E-dog-helps §3 D3).
                  (if (seq kept)
                    {:at (str (Instant/now)) :status "ok"
                     :items (mapv #(bury-one! opts %) kept)
                     :said-again suppressed}
                    {:at (str (Instant/now)) :status "none" :items []
                     :said-again suppressed})))]
          (turn-store/update-record! store record-id #(assoc % :dog_buried result))
          (schedule-gcc! opts (:buried-gcc-writer opts) record-id
                         :dog_buried_gcc))))
    (catch Throwable t
      (println (str "[dog] bury failed: " (.getMessage t)))
      (failure-receipt! (:store opts) (str record-id) :dog_buried
                        "dog/bury-error" t)))
  nil)

(defn prompt-fact
  "The Prompt-line fact for one 狗 :memory segment: `memory <header>` on
   a hit, `memory: not ready` while the background recall is pending,
   and NIL — the segment is omitted from the line — when the turn has
   no memory items (status \"none\"/\"failed\", or a payload-less
   segment). Omitting is the deliberate choice (claude-13's 11-11 merge
   requisition offered omit or `memory: none`): the typed absence still
   lands on the 象 turn record as :dog_recall, so the line stays clean
   and nothing is lost. When items exist but the header is missing —
   the shape that printed a bare `memory` on Joe's E-futon-questions
   turn (turn-RgkbTi, 2026-11-11: the live-loaded draft segment carried
   items yet the line ended in a bare label) — the label is rebuilt
   from the items rather than printed bare.

   A WITHHELD turn (E-dog-helps §2) renders NIL even with items: the
   seat must not be told anything was held back, so there is no memory
   fact at all, not even a marker. The recall still lands as
   :dog_recall with :arm \"withheld\"."
  [{:segment/keys [header dog-recall]}]
  (let [items (:items dog-recall)]
    (cond
      (= "withheld" (:arm dog-recall)) nil
      (not (str/blank? header)) (str "memory " header)
      (seq items) (str "memory "
                       (str/join ", " (map #(str "~" (or (:display %) (:memory %))) items)))
      (= "not-ready" (:status dog-recall)) "memory: not ready"
      :else nil)))

(defn- dog-segment
  "The :memory segment for one cached recall. Items (up to MAX-ITEMS)
   render as `memory ~<project>/<slug> (<why>)` via :segment/header; the
   whole recall rides :segment/dog-recall so prompt-line can record it
   as :dog_recall on the 象 turn record. A typed absence carries no
   header: \"not-ready\" renders as `memory: not ready`, \"none\" and
   \"failed\" stay off the line.

   The arm (E-dog-helps §2) rides every recall — items or typed absence
   — as :arm in the dog-recall payload. A \"withheld\" turn carries NO
   header, so prompt-fact renders nil and the line shows nothing."
  [{:keys [agent-id session-id]} record-id recall]
  (let [items (:items recall)
        status (:status recall)
        turn-arm (arm-for-turn record-id)
        header (when (and (seq items) (not= "withheld" turn-arm))
                 (let [shown (mapv #(str "~" (or (:display %) (:memory %)) " (" (:why %) ")") items)]
                   (str (first shown)
                        (when (< 1 (count shown))
                          (str "; also " (str/join ", " (rest shown)))))))]
    (cond-> {:segment/id :memory
             :segment/provider "futon3c.agency.dog-provider/provider"
             :segment/observed-at (str (or (:at recall) (Instant/now)))
             :segment/basis {:scope {:agent-id (str agent-id)
                                     :session-id (str session-id)
                                     :turn-record-id (str record-id)
                                     :basis-status (if (seq items) :dog-recall :dog-absence)}}
             :segment/dog-recall (assoc (select-keys recall [:at :items :query-ms :query-source
                                                              :status :reason :dropped])
                                        :arm turn-arm)}
      (seq header) (assoc :segment/header header)
      (= "not-ready" status) (assoc :segment/not-ready true))))

(defn provider
  "狗 pre-hook prompt-line provider. Reads only the recall cache (the
   recall itself was computed at the record's arrival; if it was not —
   no listener, a missed event — this kicks the background compute now
   and reports not-ready). Analysis seats and the off-switch get nil."
  [{:keys [agent-id turn-record-id] :as ctx}]
  (when-not (prompt-line/analysis-seat? agent-id)
    (when (and (not (off? nil))
               (turn-store/record-id? (some-> turn-record-id str)))
      (let [record-id (str turn-record-id)]
        (if-let [recall (cached-recall record-id)]
          (dog-segment ctx record-id recall)
          (do (prepare-async!
               {:store (fn [] (or prompt-line/*turn-record-store* (turn-store/store)))}
               record-id)
              (dog-segment ctx record-id
                           {:status "not-ready" :at (str (Instant/now))
                            :query-ms 0 :items []})))))))

(defn register! []
  (prompt-line/register-provider!
   {:segment/id :memory
    :provider "futon3c.agency.dog-provider/provider"
    :fn provider
    ;; Cache-only: never blocks on m40, so the default budget is plenty.
    :budget-ms 25}))

(register!)
