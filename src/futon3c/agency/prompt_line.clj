(ns futon3c.agency.prompt-line
  "Bounded, inspectable composition of prompt-line segments."
  (:require [clojure.string :as str]
            [futon3c.arxana.dog-memory :as dog-memory]
            [futon3c.arxana.turn-mention-writer :as mentions]
            [futon3c.xiang.turn-store :as turn-store])
  (:import [java.time Instant]
           [java.util.concurrent Callable ExecutorService Executors ThreadFactory
            TimeUnit TimeoutException ExecutionException]))

(def default-provider-budget-ms 100)
(def whole-render-budget-ms 250)

(defonce ^:private !providers (atom []))
(defonce ^:private !last-renders (atom {}))

(defonce ^:private ^ExecutorService dog-gcc-executor
  (Executors/newSingleThreadExecutor
   (reify ThreadFactory
     (newThread [_ r] (doto (Thread. ^Runnable r "dog-recall-gcc") (.setDaemon true))))))

(def ^:dynamic *dog-recall-gcc-writer* dog-memory/write-turn!)
(def ^:dynamic *dog-recall-gcc-config* nil)

(defn- schedule-dog-recall-gcc! [store id]
  (when *dog-recall-gcc-writer*
    (let [writer *dog-recall-gcc-writer*
          cfg (or *dog-recall-gcc-config* (mentions/default-config))]
      (.submit dog-gcc-executor ^Runnable #(writer cfg store id)))))

(defn reset-registry!
  "Testing seam. Clears providers and remembered renders."
  []
  (reset! !providers [])
  (reset! !last-renders {}))

(defn providers [] @!providers)

(defn analysis-seat?
  "True for the 象 turn-analysis seats (象, 象-sonnet, 象-kimi, …), the 馬
   reading seats (馬-sonnet) and the 驴 rerank seats (驴-haiku). They are kept
   out of the per-turn Prompt line so what they supply can be compared with
   the embedding's pattern rather than primed by it (Joe, 2026-09-28)."
  [agent-id]
  (let [a (str agent-id)]
    (or (= "象" a) (str/starts-with? a "象-")
        (str/starts-with? a "馬-") (str/starts-with? a "驴-"))))

(defn register-provider!
  [{:keys [segment/id provider fn budget-ms] :as registration}]
  (when-not (and (keyword? id) (not (str/blank? provider)) (ifn? fn))
    (throw (ex-info "Invalid prompt-line provider registration"
                    {:error/code :invalid-provider :registration registration})))
  (let [registration {:segment/id id :provider provider :fn fn
                      :budget-ms (long (or budget-ms default-provider-budget-ms))}]
    (loop []
      (let [before @!providers
            existing (some #(when (= id (:segment/id %)) %) before)]
        (cond
          (and existing (= provider (:provider existing)))
          (let [updated (mapv #(if (= id (:segment/id %)) registration %) before)]
            (if (compare-and-set! !providers before updated) registration (recur)))
          existing (throw (ex-info "Prompt-line segment already has a provider"
                                   {:error/code :duplicate-segment-provider
                                    :segment/id id
                                    :existing (:provider existing)
                                    :attempted provider}))
          (compare-and-set! !providers before (conj before registration)) registration
          :else (recur))))))

(defn- valid-segment?
  [registration segment]
  (let [id (:segment/id registration)
        marker (:segment/marker segment)
        pattern? (= :pattern id)]
    (and (map? segment)
         (= id (:segment/id segment))
         (= (:provider registration) (:segment/provider segment))
         (string? (:segment/observed-at segment))
         (map? (:segment/basis segment))
         (if pattern?
           (and (string? (:segment/value segment))
                (not (str/blank? (:segment/value segment)))
                (nil? marker))
           (and (nil? (:segment/value segment))
                (or (nil? marker)
                    (and (string? marker) (= 1 (count marker)))))))))

(defn- submit-provider
  [pool ctx registration]
  ;; bound-fn* conveys the caller's dynamic bindings (*turn-record-store*,
  ;; pattern-card-provider's *read-near* seams) onto the pool thread.
  (let [pf (bound-fn* (:fn registration))
        submitted-at (System/nanoTime)]
    [submitted-at
     (.submit pool
              ^Callable
              (fn []
                (try
                  {:value (pf (assoc ctx :budget-ms (:budget-ms registration)))
                   :completed-at (System/nanoTime)}
                  (catch Throwable t
                    {:error t :completed-at (System/nanoTime)}))))]))

(defn render
  "Render with the supplied ordered provider registrations. No registry state is read
   or written. Provider work runs concurrently and is bounded by both deadlines."
  [ctx provider-registrations]
  (let [rendered-at (str (or (:render-at ctx) (Instant/now)))
        ctx (assoc ctx :render-at rendered-at)
        started (System/nanoTime)
        deadline (+ started (* whole-render-budget-ms 1000000))
        pool (Executors/newFixedThreadPool (max 1 (count provider-registrations)))
        jobs (mapv (fn [p]
                     (let [[submitted-at job] (submit-provider pool ctx p)]
                       [p submitted-at job]))
                   provider-registrations)]
    (try
      (let [{:keys [segments omitted]}
            (reduce
             (fn [acc [registration submitted-at job]]
               (let [remaining-ms (max 0 (quot (- deadline (System/nanoTime)) 1000000))
                     wait-ms (min (long (:budget-ms registration)) remaining-ms)
                     id (:segment/id registration)]
                 (if (zero? wait-ms)
                   (do (.cancel job true)
                       (update acc :omitted conj {:segment/id id :reason :timeout}))
                   (try
                     (let [{:keys [value error completed-at]}
                           (.get job wait-ms TimeUnit/MILLISECONDS)
                           provider-elapsed-ms (quot (- completed-at submitted-at) 1000000)]
                       (cond
                         (> provider-elapsed-ms (:budget-ms registration))
                         (update acc :omitted conj {:segment/id id :reason :timeout})
                         error (update acc :omitted conj {:segment/id id :reason :error})
                         (nil? value) (update acc :omitted conj {:segment/id id :reason :nil})
                         (not (valid-segment? registration value))
                         (update acc :omitted conj {:segment/id id :reason :invalid})
                         :else (update acc :segments conj
                                       (assoc value :segment/rendered-at rendered-at))))
                     (catch TimeoutException _
                       (.cancel job true)
                       (update acc :omitted conj {:segment/id id :reason :timeout}))
                     (catch ExecutionException _
                       (update acc :omitted conj {:segment/id id :reason :error}))
                     (catch InterruptedException _
                       (.interrupt (Thread/currentThread))
                       (update acc :omitted conj {:segment/id id :reason :error}))))))
             {:segments [] :omitted []}
             jobs)
            pattern-value (some #(when (= :pattern (:segment/id %))
                                   (:segment/value %)) segments)
            markers (apply str (keep #(when-not (= :pattern (:segment/id %))
                                        (:segment/marker %)) segments))
            prompt (if (and (nil? pattern-value) (str/blank? markers))
                     "> "
                     (str "$" (or pattern-value "") markers "> "))]
        {:prompt prompt :segments segments :omitted omitted :rendered-at rendered-at})
      (finally
        (doseq [[_ _ job] jobs] (when-not (.isDone job) (.cancel job true)))
        (.shutdownNow pool)))))

(def ^:dynamic *turn-record-store*
  "Seam: the turn-record store render! writes proposed_patterns onto. Nil
   means the default store (FUTON3C_TURN_ANALYSIS_DIR, else the Emacs dir)."
  nil)

(defonce ^:private write-lock (Object.))

(defn- write-proposed-patterns!
  "Append THIS render onto turn-record ID's :proposed_patterns, a vector of
   renders in order, each {:patterns <the :pattern segments' values in render
   order, [] when none>, :at <that segment's :observed-at, else the render's
   :rendered-at>, :job_id <the invoke job id, nil when the caller had none>}.
   A record shown patterns twice (a retry) keeps both renders; the job id says
   which one the agent acted on. Malformed or unknown id: no write, no error.
   A failure here must never fail or delay the render (catch, log)."
  [turn-record-id job-id result]
  (try
    (let [id (some-> turn-record-id str)]
      (when (turn-store/record-id? id)
        (let [store (or *turn-record-store* (turn-store/store))
              pattern-segments (filter #(= :pattern (:segment/id %))
                                       (:segments result))
              shown (first pattern-segments)
              entry (cond-> {:patterns (vec (keep #(some-> (:segment/value %) str)
                                                  pattern-segments))
                             :at (or (some :segment/observed-at pattern-segments)
                                     (:rendered-at result))
                             :job_id (some-> job-id str)}
                      ;; The ranked list travels alongside :patterns (kept
                      ;; verbatim for the port exporter and ma-occurrence).
                      (:segment/ranked shown)
                      (assoc :ranked (:segment/ranked shown))
                      ;; Packet 2b: the 驴/m40 read (fallbacks and timeouts
                      ;; included), the embedding top 3 and which source was
                      ;; shown, so 馬 can score every source, shown or not.
                      (:segment/m40 shown)
                      (assoc :m40_ranked (:segment/m40 shown))
                      (:segment/embedding-ranked shown)
                      (assoc :embedding_ranked (:segment/embedding-ranked shown))
                      (:segment/shown-source shown)
                      (assoc :shown_source (:segment/shown-source shown)))]
          ;; update-record! is read-then-replace; serialise appends so two
          ;; renders for one record cannot drop each other's entry.
          (locking write-lock
            (when (turn-store/read-record store id)
              (turn-store/update-record!
               store id
               #(update % :proposed_patterns (fnil conj []) entry)))))))
    (catch Throwable t
      (println (str "[prompt-line] proposed_patterns write failed for "
                    (str turn-record-id) ": " (.getMessage t))))))

(defn note-shown-text!
  "Record on turn-record ID's render for JOB-ID (else its last render) which
   pattern text the header printed: {:pattern :path :sha256}, as :shown_text.
   M-pattern-donkey I5: a later reading can tell whether the pattern file has
   been edited since it was shown. No record or no render: no write. Never
   throws."
  [turn-record-id job-id shown]
  (try
    (let [id (some-> turn-record-id str)]
      (when (and (turn-store/record-id? id) (map? shown))
        (let [store (or *turn-record-store* (turn-store/store))
              job (some-> job-id str)]
          (locking write-lock
            (when (turn-store/read-record store id)
              (turn-store/update-record!
               store id
               (fn [record]
                 (let [renders (vec (:proposed_patterns record))
                       idx (or (last (keep-indexed
                                      (fn [i r] (when (and job (= job (:job_id r))) i))
                                      renders))
                               (when (seq renders) (dec (count renders))))]
                   (if idx
                     (assoc record :proposed_patterns
                            (assoc-in renders [idx :shown_text] shown))
                     record)))))))))
    (catch Throwable t
      (println (str "[prompt-line] shown_text write failed for "
                    (str turn-record-id) ": " (.getMessage t))))))

(defn note-shown-candidates!
  "Record the candidate cards printed for a render.  Each candidate is
   {:pattern :path :sha256}; content addresses keep a later choice attached to
   what the agent actually saw, including when it did not choose the primary."
  [turn-record-id job-id candidates]
  (try
    (let [id (some-> turn-record-id str)]
      (when (and (turn-store/record-id? id) (seq candidates))
        (let [store (or *turn-record-store* (turn-store/store))
              job (some-> job-id str)]
          (locking write-lock
            (when (turn-store/read-record store id)
              (turn-store/update-record!
               store id
               (fn [record]
                 (let [renders (vec (:proposed_patterns record))
                       idx (or (last (keep-indexed
                                      (fn [i r] (when (and job (= job (:job_id r))) i))
                                      renders))
                               (when (seq renders) (dec (count renders))))]
                   (if idx
                     (assoc record :proposed_patterns
                            (assoc-in renders [idx :shown_candidates]
                                      (vec candidates)))
                     record)))))))))
    (catch Throwable t
      (println (str "[prompt-line] shown_candidates write failed for "
                    (str turn-record-id) ": " (.getMessage t))))))

(defn- write-dog-recall!
  "Write the 狗 pre-hook recall of THIS render onto turn-record ID as
   :dog_recall — the :segment/dog-recall payload of the first :memory
   segment: {:at :items [{:memory :score :why}] :query-ms} on a hit, or a
   typed absence {:status \"not-ready\"|\"failed\"|\"none\"}. The post-hook
   packet reads this field, so a render with a :memory segment always
   records it, absence included; a render with no :memory segment at all
   (analysis seat, off-switch, no turn record) writes nothing. Failures
   here never fail or delay the render.

   Returns nil on a write (or when there is nothing to write), else a
   typed absence map {:error/code :dog-recall-not-recorded :reason ...}
   that render! surfaces on the render result (readable via
   prompt-line/last-render) and logs — a recall that reached no record
   must never vanish silently."
  [turn-record-id result]
  (try
    (let [id (some-> turn-record-id str)
          dog (some #(when (and (= :memory (:segment/id %))
                                (contains? % :segment/dog-recall))
                       (:segment/dog-recall %))
                    (:segments result))]
      (cond
        (nil? dog) nil
        (not (turn-store/record-id? id))
        (let [absence {:error/code :dog-recall-not-recorded
                       :reason "invalid-turn-record-id" :record-id id}]
          (println (str "[prompt-line] dog_recall not recorded: " absence))
          absence)
        :else
        (let [store (or *turn-record-store* (turn-store/store))]
          (locking write-lock
            (if (turn-store/read-record store id)
              (do (turn-store/update-record! store id #(assoc % :dog_recall dog))
                  ;; Only the rendered payload is projected. This runs after
                  ;; the turn-field write and never on the provider's 25 ms path.
                  (schedule-dog-recall-gcc! store id)
                  nil)
              (let [absence {:error/code :dog-recall-not-recorded
                             :reason "record-missing" :record-id id}]
                (println (str "[prompt-line] dog_recall not recorded: " absence))
                absence))))))
    (catch Throwable t
      (println (str "[prompt-line] dog_recall write failed for "
                    turn-record-id ": " (.getMessage t)))
      {:error/code :dog-recall-not-recorded
       :reason (str "write-error: " (.getMessage t))})))

(defn- dog-recall-segment?
  "True when a render's result carries a :memory segment with a
   :segment/dog-recall payload — i.e. a 狗 recall (or typed absence) that
   render! must land somewhere a reader can see."
  [result]
  (boolean (some #(and (= :memory (:segment/id %))
                       (contains? % :segment/dog-recall))
                 (:segments result))))

(defn render!
  [ctx]
  (let [agent (some-> (:agent-id ctx) str)
        session (some-> (:session-id ctx) str)]
    (when (or (str/blank? agent) (str/blank? session))
      (throw (ex-info "Prompt-line render needs exact agent and session"
                      {:error/code :missing-identity})))
    (let [result (render (assoc ctx :agent-id agent :session-id session) @!providers)
          ;; A dog recall that cannot reach its turn record is a typed
          ;; absence on the render result (readable via last-render) plus
          ;; a log line — never a silent skip. The two gaps: the render's
          ;; ctx lacks :turn-record-id, or the store lacks the record.
          dog-absence (when (dog-recall-segment? result)
                        (if (contains? ctx :turn-record-id)
                          (write-dog-recall! (:turn-record-id ctx) result)
                          (let [absence {:error/code :dog-recall-not-recorded
                                         :reason "no-turn-record-id"}]
                            (println (str "[prompt-line] dog_recall not recorded: " absence))
                            absence)))
          result (cond-> result dog-absence (assoc :dog-recall-not-recorded dog-absence))]
      (when (contains? ctx :turn-record-id)
        (write-proposed-patterns! (:turn-record-id ctx) (:job-id ctx) result))
      (swap! !last-renders assoc [agent session] result)
      result)))

(defn last-render [agent-id session-id]
  (get @!last-renders [(str agent-id) (str session-id)]))
