(ns futon3c.xiang.ma-observer
  "馬 on turn finalisation: when a turn's finalising row is stored
   (futon3c.agency.turn-events :post), run scripts/ma_observe.py once for
   that session, for every agent except the Circus's own seats.
   Until 2027-01-01 an allow-list file (a rollout list from 2026-10-17,
   retired under ~/storage/data/minus40/) admitted five agents, none of the 23 active that day; Joe:
   \"ma-enabled sounds like a façade given that 馬 is supposed to track agent
   handoffs\". The list and its readers are gone; ma-observer-test fails if
   any source file names it again.
   Replaces the 20 s polling watcher (Joe, 2026-10-17: everything event
   driven). One daemon thread, so 馬's model calls (40-90 s) never pile up;
   events for a session already queued are coalesced, and a run picks up
   every finished, unobserved turn of the session anyway."
  (:require [clojure.java.shell :as shell]
            [clojure.string :as str]
            [futon3c.agency.turn-events :as turn-events]
            [futon3c.circus.activity :as activity])
  (:import [java.util.concurrent Executors ExecutorService ThreadFactory]))

(def script "/home/joe/code/futon3c/scripts/ma_observe.py")

(defonce ^:private ^ExecutorService executor
  (Executors/newSingleThreadExecutor
   (reify ThreadFactory
     (newThread [_ r] (doto (Thread. ^Runnable r "ma-observer") (.setDaemon true))))))

(defonce ^:private !queued (atom #{}))
(defonce !last (atom nil))

(def circus-seat-prefixes
  "Seats that ARE the Circus.  馬 observing them would observe itself."
  ["驴-" "象-" "狗-" "馬-" "猴-" "颈-"])

(defn observed-agent?
  "True for any agent author except a Circus seat."
  [agent]
  (and (string? agent)
       (not (str/blank? agent))
       (not (some #(str/starts-with? agent %) circus-seat-prefixes))))

(defn- run-script [session agent]
  (shell/sh "timeout" "600" "python3" "-I" "-u" script "once" session "--agent" agent))

(defonce ^{:doc "The process boundary; swappable so tests never start python."}
  !run (atom run-script))

(defn observe!
  "Queue 馬 for SESSION of AGENT (coalesced per session)."
  [session agent]
  (when (and session agent (not (contains? @!queued session)))
    (swap! !queued conj session)
    (.submit executor
             ^Runnable
             (fn []
               (swap! !queued disj session)
               ;; Counted as 馬's work in the Circus mode-line block.
               (activity/with-activity :ma
                 (let [t0 (System/currentTimeMillis)
                       r (try (@!run session agent) (catch Throwable e {:exit -1 :err (str e)}))]
                   (when-not (= 0 (:exit r))
                     (activity/record-failure! :ma (str "ma/observer exit " (:exit r) " (" agent ")")))
                   (reset! !last {:session session :agent agent :exit (:exit r)
                                  :ms (- (System/currentTimeMillis) t0)
                                  :out (some-> (:out r) str/trim (#(subs % (max 0 (- (count %) 400)))))})))))
    true))

(defn on-turn-final
  "The :post listener: queue 馬 for the finished turn's session."
  [{:keys [session-id author]}]
  (let [agent (some-> author str)]
    (when (observed-agent? agent)
      (observe! session-id agent))))

(turn-events/add-listener! ::ma :post #'on-turn-final)
