(ns futon3c.cascade.mission-list
  "Event-driven producer for the mission-list generator. Loading starts no work."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [futon3c.cascade.live-r1 :as live-r1])
  (:import [java.time Instant]
           [java.util.concurrent Executors ScheduledExecutorService TimeUnit ThreadFactory]))

(def ^:dynamic *code-root* (str (System/getProperty "user.home") "/code"))
(def ^:dynamic *output-dir* (str (System/getProperty "user.home") "/storage/cascade-live/mission-list"))
(def ^:dynamic *output-html* "/var/www/zone.hyperreal.enterprises/wip/mission-list.html")
(def ^:dynamic *script* (str (System/getProperty "user.home") "/code/futon3c/scripts/mission_list.py"))
(def ^:dynamic *r1-of* live-r1/item-r1)
(def ^:dynamic *run-script*
  (fn [r1 out html] (shell/sh "python3" *script* r1 out html)))

(defn mission-ids []
  (->> (.listFiles (io/file *code-root*))
       (filter #(and (.isDirectory %) (.startsWith (.getName %) "futon")))
       (mapcat (fn [repo]
                 (mapcat #(or (seq (.listFiles (io/file repo %))) [])
                         ["holes/missions" "holes"])))
       (filter #(and (.isFile %) (re-matches #"M-.*\.md" (.getName %))))
       (map #(subs (.getName %) 0 (- (count (.getName %)) 3)))
       distinct sort vec))

(defn r1-dump [r1-of ids]
  (mapv (fn [id]
          (try
            (let [r (r1-of id)]
              {:item id
               :status (if (keyword? (:status r)) (name (:status r)) (str (:status r)))
               :benefits (:benefits r)
               :via (pr-str (:via r))
               :below (when (number? (:below r)) (double (:below r)))
               ;; a refused answer carries :reason, an unlinked one :why; keep whichever is there
               :why (pr-str (or (:why r) (:reason r)))})
            (catch Throwable e
              {:item id :status "error" :why (or (ex-message e) (str e))})))
        ids))

(defn- append-log! [entry]
  (let [path (str *output-dir* "/refresh-log.edn")]
    (io/make-parents path)
    (spit path (str (pr-str entry) "\n") :append true)))

(defn refresh! [cause]
  (let [started (System/nanoTime)
        base {:at (str (Instant/now)) :cause (str cause)}]
    (try
      (let [ids (mission-ids)
            r1-path (str *output-dir* "/r1.json")]
        (io/make-parents r1-path)
        ;; A store read can fail for a moment; ask once more for any id that was refused or
        ;; errored, so a passing failure is not published as that mission's state
        ;; (first live refresh, 2026-12-04: one of 379 came back refused and was linked
        ;; when asked again).
        (let [first-pass (r1-dump *r1-of* ids)
              again (set (keep #(when (#{"refused" "error"} (:status %)) (:item %)) first-pass))
              second-pass (into {} (map (juxt :item identity)) (r1-dump *r1-of* (vec again)))]
          (spit r1-path (json/generate-string (mapv #(get second-pass (:item %) %) first-pass)
                                              {:pretty true})))
        (let [result (*run-script* r1-path *output-dir* *output-html*)
              entry (assoc base :missions (count ids)
                           :seconds (/ (- (System/nanoTime) started) 1.0e9)
                           :exit (:exit result))]
          (append-log! entry)
          entry))
      (catch Throwable e
        (let [entry (assoc base :error (or (ex-message e) (str e)))]
          (try (append-log! entry) (catch Throwable _))
          entry)))))

(defonce ^:private refresh-state (atom {:scheduled? false :running? false :again? false}))
(defonce ^:private scheduler
  (delay
    (Executors/newSingleThreadScheduledExecutor
     (reify ThreadFactory
       (newThread [_ runnable]
         (doto (Thread. runnable "mission-list-refresh") (.setDaemon true)))))))
(def ^:dynamic *schedule!*
  (fn [seconds f]
    (.schedule ^ScheduledExecutorService @scheduler ^Runnable f
               (long (* 1000 seconds)) TimeUnit/MILLISECONDS)))

(declare request-refresh!)
(defn- run-refresh [cause opts]
  (swap! refresh-state assoc :scheduled? false :running? true)
  (try (refresh! cause)
       (finally
         (let [again? (:again? (swap! refresh-state assoc :running? false))]
           (when again?
             (swap! refresh-state assoc :again? false)
             (request-refresh! cause opts))))))

(defn request-refresh!
  ([cause] (request-refresh! cause {}))
  ([cause {:keys [debounce-seconds] :or {debounce-seconds 30}}]
   (locking refresh-state
     (cond
       (:running? @refresh-state) (swap! refresh-state assoc :again? true)
       (:scheduled? @refresh-state) nil
       :else (do (swap! refresh-state assoc :scheduled? true)
                 (*schedule!* debounce-seconds #(run-refresh cause {:debounce-seconds debounce-seconds})))))
   :scheduled))
