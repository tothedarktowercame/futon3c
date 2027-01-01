(ns futon3c.circus.activity
  "In-flight activity counters for the JVM-resident Circus animals
   (驴 :lu, 狗 :dog, 馬 :ma, 猴 :hou), for the Circus mode-line block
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

   No other state, no timers, no I/O. The HTTP endpoint (packet 3)
   serialises (snapshot).")

(def ^:private window-ms
  "How long an (end-ms, ok?) pair stays in :recent: 15 minutes."
  (* 15 60 1000))

(def animals [:lu :dog :ma :hou])

(defn- empty-animal []
  {:in-flight 0
   :last-start-ms nil
   :last-end-ms nil
   :last-outcome nil
   :failed-during? nil
   :recent []})

(defonce ^:private !state
  (atom (into {} (map (fn [a] [a (empty-animal)])) animals)))

(defn reset-activity!
  "Testing seam: drop all counters and history."
  []
  (reset! !state (into {} (map (fn [a] [a (empty-animal)])) animals))
  nil)

(defn- now-ms [] (System/currentTimeMillis))

(defn- prune
  "Keep only pairs ended within WINDOW-MS of NOW."
  [now recent]
  (filterv (fn [[end-ms _]] (>= end-ms (- now window-ms))) recent))

(defn ^:no-doc start! [animal]
  (swap! !state update animal
         (fn [s]
           (-> (or s (empty-animal))
               (update :in-flight inc)
               (assoc :last-start-ms (now-ms)
                      :failed-during? nil))))
  nil)

(defn record-failure!
  "Record a failure the site reported as a typed receipt rather than a
   throw. REASON is a short string. Inside a with-activity span the
   span's outcome becomes :failed; outside one, the failure still lands
   in :recent and :last-outcome. Never throws."
  [animal reason]
  (try
    (let [now (now-ms)]
      (swap! !state update animal
             (fn [s]
               (let [s (or s (empty-animal))]
                 (-> s
                     (assoc :failed-during? (str reason)
                            :last-end-ms now
                            :last-outcome {:status :failed :error (str reason)}
                            :recent (prune now (conj (:recent s) [now false]))))))))
    (catch Throwable _ nil))
  nil)

(defn ^:no-doc finish! [animal threw? error]
  (let [now (now-ms)]
    (swap! !state update animal
           (fn [s]
             (let [{:keys [failed-during? recent]} s
                   ok? (and (not threw?) (nil? failed-during?))
                   err (or error failed-during?)]
               (-> s
                   (update :in-flight dec)
                   (assoc :last-end-ms now
                          :last-outcome (cond-> {:status (if ok? :ok :failed)}
                                          err (assoc :error err))
                          :failed-during? nil
                          ;; record-failure! already appended this span's
                          ;; pair; only the plain outcome needs one.
                          :recent (if failed-during?
                                    (prune now recent)
                                    (prune now (conj recent [now ok?])))))))))
  nil)

(defmacro with-activity
  "Run BODY as ANIMAL's work: increment :in-flight on entry, decrement in
   finally, record :ok on normal return or :failed (with the exception
   message) on throw, then rethrow. Behaviour of BODY is unchanged."
  [animal & body]
  `(let [animal# ~animal]
     (start! animal#)
     (try
       (let [ret# (do ~@body)]
         (finish! animal# false nil)
         ret#)
       (catch Throwable t#
         (finish! animal# true (.getMessage t#))
         (throw t#)))))

(defn snapshot
  "A plain serialisable map of every animal's activity: :in-flight,
   :last-start-ms, :last-end-ms, :last-outcome, and :recent (the [end-ms
   ok?] pairs of the last 15 minutes)."
  []
  (let [now (now-ms)]
    (into {}
          (map (fn [[animal s]]
                 [animal (-> s
                             (dissoc :failed-during?)
                             (update :recent #(prune now %)))]))
          @!state)))
