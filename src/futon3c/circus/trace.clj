(ns futon3c.circus.trace
  "Per-turn end-to-end trace capture for the Circus (M-winged-serpent,
  packet T1): one JSONL file per UTC day under (trace-root), one line per
  span end ({\"kind\":\"span\"}) or turn event ({\"kind\":\"event\"}).

  The writer is a single lock; a write failure never throws into the
  animal or the turn service — it is swallowed and counted, and the
  counter is exposed in activity/snapshot. The reader (for
  GET /api/alpha/circus/trace) reads today's and yesterday's files only.

  All timestamps are ISO-8601 UTC with millisecond precision so that
  lexicographic order is time order."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io])
  (:import [java.time Instant ZoneOffset]
           [java.time.format DateTimeFormatter]))

(def ^:dynamic *trace-root*
  "Directory holding the YYYY-MM-DD.jsonl trace files, when bound. Unbound
  (nil), see trace-root."
  nil)

(defonce ^:private test-dir
  (delay (str (java.nio.file.Files/createTempDirectory
               "futon3c-circus-trace-"
               (make-array java.nio.file.attribute.FileAttribute 0)))))

(defn trace-root
  "*trace-root* when bound; under the test runner (-Dfuton3c.test-run=true,
  set by the :test aliases) a per-JVM temp dir, so no test writes into the
  live trace (2027-01-01: the first T1 test runs left turn-hou-fb / \"boom\"
  lines in ~/storage/circus-trace); otherwise ~/storage/circus-trace."
  []
  (or *trace-root*
      (when (= "true" (System/getProperty "futon3c.test-run")) @test-dir)
      "/home/joe/storage/circus-trace"))

(def ^:private ts-formatter
  (.. DateTimeFormatter (ofPattern "yyyy-MM-dd'T'HH:mm:ss.SSS'Z'")
      (withZone ZoneOffset/UTC)))

(def ^:private day-formatter
  (.. DateTimeFormatter/ISO_LOCAL_DATE
      (withZone ZoneOffset/UTC)))

(defn iso
  "Millisecond-precision ISO-8601 UTC string for epoch MS."
  [ms]
  (.format ts-formatter (Instant/ofEpochMilli (long ms))))

(defn- day-of [ms]
  (.format day-formatter (Instant/ofEpochMilli (long ms))))

(defonce ^:private !lock (Object.))
(defonce ^:private !write-failures (atom 0))

(defn write-failure-count
  "Trace lines that failed to be written since the JVM started (or the
  last reset-write-failures!). Exposed in activity/snapshot."
  []
  @!write-failures)

(defn reset-write-failures!
  "Testing seam."
  []
  (reset! !write-failures 0)
  nil)

(defn write-line!
  "Append LINE (a map) as one JSON line to the file for MS's UTC day.
  Never throws: a failure is counted and swallowed."
  [ms line]
  (try
    (let [root (trace-root)
          file (io/file root (str (day-of ms) ".jsonl"))]
      (locking !lock
        (.mkdirs (io/file root))
        (spit file (str (json/generate-string line) "\n") :append true)))
    (catch Throwable _
      (swap! !write-failures inc)))
  nil)

(defn- line-ms
  "The sort key of a parsed line: its event time, else its span start."
  [line]
  (or (get line "at") (get line "start") ""))

(defn- read-day-lines
  "Parsed lines of FILE whose compact-JSON \"turn\":\"KEY\" marker matches;
  unparseable lines are skipped. The substring pre-filter keeps the read
  linear and cheap: only a turn's own lines are JSON-parsed."
  [file key]
  (if-not (.isFile ^java.io.File file)
    []
    (with-open [r (io/reader file)]
      (into []
            (keep (fn [s]
                    (when (.contains ^String s key)
                      (try (json/parse-string s)
                           (catch Throwable _ nil)))))
            (line-seq r)))))

(defn trace-for-turn
  "The event and span lines for TURN-ID in today's and yesterday's trace
  files (UTC), ordered by time. Reads at most two files; never throws
  (an unreadable file reads as empty)."
  [turn-id]
  (let [now (System/currentTimeMillis)
        key (str "\"turn\":\"" turn-id "\"")
        files (mapv #(io/file (trace-root) (str (day-of %) ".jsonl"))
                    [(- now 86400000) now])]
    (try
      (->> (mapcat #(read-day-lines % key) files)
           (filter #(= (str turn-id) (str (get % "turn"))))
           (sort-by line-ms)
           vec)
      (catch Throwable _ []))))
