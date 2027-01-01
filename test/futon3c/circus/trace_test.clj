(ns futon3c.circus.trace-test
  "M-winged-serpent packet T1: per-turn trace capture. Core writer/reader
   behaviour, the with-activity span line, notify-turn!'s event line, the
   /api/alpha/circus/trace response, and one test per wired site asserting
   the site's span line carries the right turn id."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is use-fixtures]]
            [futon3c.agency.dog-provider :as dog]
            [futon3c.agency.pattern-use :as pattern-use]
            [futon3c.arxana.pattern-proposals :as proposals]
            [futon3c.circus.activity :as activity]
            [futon3c.circus.routes :as routes]
            [futon3c.circus.serpent :as serpent]
            [futon3c.circus.serpent-graph :as sg]
            [futon3c.circus.trace :as trace]
            [futon3c.xiang.lu-rerank :as lu]
            [futon3c.xiang.ma-occurrence :as mo]
            [futon3c.xiang.turn-service :as turn-service]
            [futon3c.xiang.turn-store :as ts]))

(defn- temp-dir [prefix]
  (str (java.nio.file.Files/createTempDirectory
        prefix (make-array java.nio.file.attribute.FileAttribute 0))))

(def ^:dynamic *dir* nil)

(use-fixtures :each
  (fn [f]
    (activity/reset-activity!)
    (trace/reset-write-failures!)
    (binding [*dir* (temp-dir "circus-trace-")]
      (binding [trace/*trace-root* *dir*]
        (try (f)
             (finally
               (activity/reset-activity!)
               (trace/reset-write-failures!)))))))

(defn- lines-in
  "All parsed trace lines under DIR (across day files)."
  [dir]
  (->> (.listFiles (io/file dir))
       (filter #(.isFile ^java.io.File %))
       (mapcat #(str/split-lines (slurp %)))
       (mapv #(json/parse-string %))))

(defn- spans-for [dir turn]
  (filterv #(and (= "span" (get % "kind")) (= turn (get % "turn")))
           (lines-in dir)))

(defn- await-lines
  "Poll (f) until non-empty or ~5 s pass."
  [f]
  (loop [n 0]
    (let [xs (f)]
      (if (or (seq xs) (>= n 250))
        xs
        (do (Thread/sleep 20) (recur (inc n)))))))

(defn- temp-store [prefix]
  (ts/store (temp-dir prefix)))

(defn- operator-record!
  [store id over]
  (ts/write-record-id!
   store id
   (merge {:origin "operator" :agent_id "claude-3" :session_id "sess-1"
           :turn_id id :created_at "2027-01-01T00:00:00Z"
           :source_text (str "operator words of " id " that a verbatim quote can be taken from")
           :reply_text "reply words"}
          over))
  store)

;; ------------------------------------------------------------------- core

(deftest a-span-with-a-turn-writes-exactly-one-line
  (activity/with-activity :dog {:turn "turn-core-1"}
    (activity/add-detail! {:step "recall"})
    :done)
  (let [lines (lines-in *dir*)]
    (is (= 1 (count lines)))
    (let [line (first lines)]
      (is (= "span" (get line "kind")))
      (is (= "dog" (get line "animal")))
      (is (= "turn-core-1" (get line "turn")))
      (is (string? (get line "start")))
      (is (string? (get line "end")))
      (is (number? (get line "ms")))
      (is (= "ok" (get line "outcome")))
      (is (nil? (get line "failure")))
      (is (= "recall" (get-in line ["detail" "step"]))))))

(deftest a-throwing-span-writes-failed-and-rethrows
  (is (thrown? clojure.lang.ExceptionInfo
               (activity/with-activity :ma {:turn "turn-core-2"}
                 (throw (ex-info "boom" {})))))
  (let [lines (lines-in *dir*)]
    (is (= 1 (count lines)))
    (let [line (first lines)]
      (is (= "failed" (get line "outcome")))
      (is (= "boom" (get line "failure")))
      (is (= "turn-core-2" (get line "turn"))))))

(deftest a-writer-failure-never-throws-and-is-counted
  ;; Root is an existing regular file: mkdirs/spit underneath it fails.
  (let [blocker (io/file *dir* "blocker")]
    (spit blocker "not a directory")
    (binding [trace/*trace-root* (str blocker)]
      (activity/with-activity :hou {:turn "turn-core-3"} :ok)
      (trace/write-line! (System/currentTimeMillis) {"kind" "event"}))
    (is (= 2 (trace/write-failure-count)))
    (is (= 2 (get-in (activity/snapshot) [:trace :write-failures])))))

(deftest notify-turn-writes-the-event-line
  (let [store (temp-store "trace-notify-")
        notify! @#'turn-service/notify-turn!
        svc {:config {:store store
                      :now-ms (fn [] (System/currentTimeMillis))
                      :schedule! (fn [_delay thunk] (thunk))}}]
    (operator-record! store "turn-evt-1" {})
    (notify! svc {:event :recorded :id "turn-evt-1"})
    (let [events (filterv #(= "event" (get % "kind")) (lines-in *dir*))]
      (is (= 1 (count events)))
      (is (= "turn-evt-1" (get (first events) "turn")))
      (is (= "recorded" (get (first events) "event")))
      (is (string? (get (first events) "at"))))))

(deftest the-endpoint-returns-one-turns-lines-in-order
  (trace/write-line! (System/currentTimeMillis)
                     {"kind" "event" "turn" "turn-a" "event" "recorded"
                      "at" (trace/iso (System/currentTimeMillis))})
  (activity/with-activity :lu {:turn "turn-a"} :ok)
  (activity/with-activity :dog {:turn "turn-b"} :ok)
  (let [{:keys [status body]} (routes/trace-response {} {"turn" "turn-a"})
        ;; json-ready stringifies the body's keys, as the HTTP layer expects.
        lines (get body "lines")]
    (is (= 200 status))
    (is (= 2 (count lines)) "turn-b's span is excluded")
    (is (= ["event" "span"] (mapv #(get % "kind") lines))
        "the event precedes the span")
    (is (every? #(= "turn-a" (get % "turn")) lines)))
  (let [{:keys [status body]} (routes/trace-response {} {})]
    (is (= 400 status))
    (is (some? (get body "error")))))

;; ---------------------------------------------------------------- wiring

(deftest lu-span-carries-the-turn-id
  (let [store (temp-store "lu-trace-")]
    (operator-record! store "turn-lu-trace" {})
    (with-redefs [lu/embedding-top (fn [& _] ["f/one" "f/two" "f/three"])
                  lu/load-graph (constantly nil)
                  proposals/write! (fn [& _] {:written 0})]
      (lu/handle-event {:store store :off-switch "/does/not/exist"
                        :ask (fn [_] {:failure_kind "model/quota" :http_status 429})}
                       {:event :recorded :id "turn-lu-trace"}))
    (let [spans (spans-for *dir* "turn-lu-trace")]
      (is (= 1 (count spans)))
      (is (= "lu" (get (first spans) "animal")))
      (is (number? (get-in (first spans) ["detail" "pool_n"])))
      (is (string? (get-in (first spans) ["detail" "source"]))))))

(deftest dog-recall-span-carries-the-turn-id
  (let [store (temp-store "dog-trace-")
        record-id "turn-dog-trace1"]
    (operator-record! store record-id {})
    (dog/prepare-async!
     {:store store :off-switch "/does/not/exist"
      :request-fn (fn [_url] {:items []})}
     record-id)
    (let [spans (await-lines #(spans-for *dir* record-id))]
      (is (= 1 (count spans)))
      (is (= "dog" (get (first spans) "animal")))
      (is (= "recall" (get-in (first spans) ["detail" "step"]))))))

(deftest dog-use-check-span-carries-the-turn-id
  (let [store (temp-store "dog-uc-trace-")
        record-id "turn-dog-trace2"
        prepare-use-check! @#'dog/prepare-use-check!]
    (operator-record! store record-id {})
    (prepare-use-check! {:store store :off-switch "/does/not/exist"} record-id)
    (let [spans (await-lines #(spans-for *dir* record-id))]
      (is (= 1 (count spans)))
      (is (= "dog" (get (first spans) "animal")))
      (is (= "use-check" (get-in (first spans) ["detail" "step"]))))))

(deftest ma-verdict-span-carries-the-turn-id
  (let [store (temp-store "ma-trace-")]
    (operator-record! store "turn-ma-trace" {:lu_ranked {:ranked [{:id "f/pat" :rank 1}]}})
    (with-redefs-fn {#'futon3c.xiang.ma-occurrence/verdict-map
                     (fn [& _]
                       {:version 1 :at "fixture-at" :reader "fixture"
                        :window [] :model_outcome {:failure_kind nil :batches []}
                        :patterns [{:pattern "f/pat" :status "void"}]})}
      (fn []
        (mo/verdict! {:store store
                      :proposal-reader
                      (fn [_ record]
                        {:ids (mapv (fn [r] (str (:id r)))
                                    (get-in record [:lu_ranked :ranked]))})}
                     "turn-ma-trace")))
    (let [spans (spans-for *dir* "turn-ma-trace")]
      (is (= 1 (count spans)))
      (is (= "ma" (get (first spans) "animal"))))))

(deftest hou-focus-span-carries-the-turn-id
  (let [store (temp-store "hou-trace-")
        write-hou @#'turn-service/write-hou-with-retry!]
    (operator-record! store "turn-hou-trace" {:analysis_status "analyzed"})
    (write-hou {:config {:store store
                         :hou-enabled? true
                         :hou-writer! (fn [_cfg _turn] {:written {:id "hou/focus/fake"}})
                         :hou-config {}
                         :schedule! (fn [_delay thunk] (thunk))}}
               {:id "turn-hou-trace"} nil)
    (let [spans (spans-for *dir* "turn-hou-trace")]
      (is (= 1 (count spans)))
      (is (= "hou" (get (first spans) "animal"))))))

(deftest hou-feedback-span-carries-the-turn-id
  (let [store (temp-store "hou-fb-trace-")]
    (operator-record! store "turn-hou-fb-tr"
                      {:analysis_status "analyzed"
                       :pattern_use {:source "line" :pattern "x/y"
                                     :outcome "applied" :text "yes"}})
    (let [write-feedback @#'pattern-use/write-feedback!]
      (write-feedback {:store store
                       :feedback-config {}
                       :feedback-writer (fn [_cfg _turn]
                                          {:written "feedback/turn-hou-fb-tr"})}
                      store "turn-hou-fb-tr" [0]))
    (let [spans (spans-for *dir* "turn-hou-fb-tr")]
      (is (= 1 (count spans)))
      (is (= "hou" (get (first spans) "animal"))))))

(deftest serpent-pass-span-carries-the-turn-id
  (with-redefs [sg/advance (fn [st _] st)
                sg/graph-value (fn [_] {"edges" []})]
    (with-redefs-fn {#'serpent/publish!
                     (fn [_graph] {:status :skipped :kind :serpent/same-sha})}
      (fn []
        (serpent/run-once! [] "turn-serpent-t1"))))
  (let [spans (spans-for *dir* "turn-serpent-t1")]
    (is (= 1 (count spans)))
    (let [span (first spans)]
      (is (= "serpent" (get span "animal")))
      (is (= "skipped" (get-in span ["detail" "status"])))
      (is (= "turn-serpent-t1" (get-in span ["detail" "requested-by"]))))))

(deftest test-runs-never-write-the-live-trace
  ;; The :test aliases set -Dfuton3c.test-run=true; an unbound root must then
  ;; resolve away from ~/storage/circus-trace.
  (is (= "true" (System/getProperty "futon3c.test-run")))
  (is (not (str/starts-with? (trace/trace-root) "/home/joe/storage"))))
