(ns futon3c.circus.activity
  "In-flight activity counters for the JVM-resident Circus animals
   (驴 :lu, 狗 :dog, 馬 :ma, 猴 :hou, 蜴 :serpent), for the Circus mode-line block
   (E-circus-in-practice, packet 2).

   Per animal: an in-flight count, last start and end (epoch ms), the
   last outcome (:ok or :failed with a short error string), and the
   (end-ms, ok?) pairs of the last 15 minutes, pruned on write.

   Two recording paths:
   - with-activity wraps a work span: increment on entry, decrement in
     finally, :ok on normal return, :failed (with the exception message)
     on throw — then rethrows. The wrapped site's behaviour is unchanged.
   - record-failure! marks a failure that the site reports as a typed
     receipt instead of throwing (狗's failure-receipt!, the
     :lu_ranked_failure / :ma_listener_failure / :mentions_failure
     writes). Called inside a with-activity span it flips that span's
     outcome to :failed; called outside a span it still lands in the
     recent window and last-outcome.

   No other state, no timers. The only I/O is the per-turn trace: on
   span end with-activity appends one JSON line via circus.trace
   (M-winged-serpent packet T1); a trace write failure never throws and
   is counted under :trace in snapshot. The HTTP endpoint (packet 3)
   serialises (snapshot)."
  (:require [futon3c.circus.trace :as trace]))

(def ^:private window-ms
  "How long an (end-ms, ok?) pair stays in :recent: 15 minutes."
  (* 15 60 1000))

(def animals [:lu :dog :ma :hou :serpent :librarian])

(defn- empty-animal []
  {:in-flight 0
   :last-start-ms nil
   :last-end-ms nil
   :last-outcome nil
   :recent []})

(defonce ^:private !state
  (atom (into {} (map (fn [a] [a (empty-animal)])) animals)))

(defn reset-activity!
  "Testing seam: drop all counters and history."
  []
  (reset! !state (into {} (map (fn [a] [a (empty-animal)])) animals))
  nil)

(defn ^:no-doc now-ms [] (System/currentTimeMillis))

(defn- prune
  "Keep only pairs ended within WINDOW-MS of NOW."
  [now recent]
  (filterv (fn [[end-ms _]] (>= end-ms (- now window-ms))) recent))

;; finish! keeps the counters; the trace line is written by with-activity
;; itself, which alone knows the span's start, context and detail.

(def ^:dynamic ^:no-doc *span*
  "The current with-activity span on this thread: an atom holding the
   receipt failure recorded inside it, or nil.  Thread-local, so a
   failure in one 狗 span (recall) cannot mark a concurrent 狗 span
   (use check) as failed, and a new span cannot clear another's."
  nil)

(def ^:dynamic ^:no-doc *span-detail*
  "The current with-activity span's detail map on this thread: an atom
   the body may merge into with add-detail! (e.g. 驴's pool size, 狗's
   step). Written as the span line's \"detail\". Thread-local like
   *span*."
  nil)

(defn add-detail!
  "Merge M into the current span's trace detail. Outside a span, a no-op.
   Never throws."
  [m]
  (try
    (when *span-detail* (swap! *span-detail* merge m))
    (catch Throwable _ nil))
  nil)

(defn ^:no-doc write-span-line!
  "One trace line for an ended span. Never throws."
  [animal turn start-ms end-ms ok? err detail]
  (trace/write-line!
   end-ms
   {"kind" "span"
    "animal" (name animal)
    "turn" (some-> turn str)
    "start" (trace/iso start-ms)
    "end" (trace/iso end-ms)
    "ms" (long (- end-ms start-ms))
    "outcome" (if ok? "ok" "failed")
    "failure" err
    "detail" (or detail {})})
  nil)

(defn ^:no-doc start! [animal]
  (swap! !state update animal
         (fn [s]
           (-> (or s (empty-animal))
               (update :in-flight inc)
               (assoc :last-start-ms (now-ms)))))
  nil)

(defn record-failure!
  "Record a failure the site reported as a typed receipt rather than a
   throw. REASON is a short string. Inside a with-activity span on this
   thread the span's outcome becomes :failed when it ends; outside one,
   the failure lands in :recent and :last-outcome at once. Never throws."
  [animal reason]
  (try
    (if-let [span *span*]
      (reset! span (str reason))
      (let [now (now-ms)]
        (swap! !state update animal
               (fn [s]
                 (let [s (or s (empty-animal))]
                   (assoc s
                          :last-end-ms now
                          :last-outcome {:status :failed :error (str reason)}
                          :recent (prune now (conj (:recent s) [now false]))))))))
    (catch Throwable _ nil))
  nil)

(defn ^:no-doc finish! [animal threw? error span-failure]
  (let [now (now-ms)
        ok? (and (not threw?) (nil? span-failure))
        err (or error span-failure)]
    (swap! !state update animal
           (fn [s]
             (-> s
                 (update :in-flight dec)
                 (assoc :last-end-ms now
                        :last-outcome (cond-> {:status (if ok? :ok :failed)}
                                        err (assoc :error err))
                        :recent (prune now (conj (:recent s) [now ok?])))))))
  nil)

(defmacro with-activity
  "Run BODY as ANIMAL's work: increment :in-flight on entry, decrement in
   finally, record :ok on normal return or :failed (with the exception
   message, or a receipt failure recorded inside BODY on this thread) on
   throw, then rethrow. Behaviour of BODY is unchanged.

   (with-activity :lu {:turn id} ...) carries a context map: on span end
   (ok or failed) one trace line is appended via circus.trace with the
   turn id, start/end/ms, outcome, failure message, and any detail the
   body merged with add-detail!."
  [animal & body]
  (let [[ctx body] (if (map? (first body))
                     [(first body) (rest body)]
                     [nil body])]
    `(let [animal# ~animal
           ctx# ~ctx
           start-ms# (now-ms)
           span# (atom nil)
           detail# (atom {})]
       (start! animal#)
       (try
         (let [ret# (binding [*span* span#
                              *span-detail* detail#]
                      ~@body)]
           (finish! animal# false nil @span#)
           (write-span-line! animal# (:turn ctx#) start-ms# (now-ms)
                             (nil? @span#) @span# @detail#)
           ret#)
         (catch Throwable t#
           (finish! animal# true (.getMessage t#) @span#)
           (write-span-line! animal# (:turn ctx#) start-ms# (now-ms)
                             false (or (.getMessage t#) @span#) @detail#)
           (throw t#))))))

(defn snapshot
  "A plain serialisable map of every animal's activity: :in-flight,
   :last-start-ms, :last-end-ms, :last-outcome, and :recent (the [end-ms
   ok?] pairs of the last 15 minutes). :trace carries the trace writer's
   swallowed write-failure count."
  []
  (let [now (now-ms)]
    (assoc (into {}
                 (map (fn [[animal s]]
                        [animal (-> s
                                    (update :recent #(prune now %)))]))
                 @!state)
           :trace {:write-failures (trace/write-failure-count)})))
