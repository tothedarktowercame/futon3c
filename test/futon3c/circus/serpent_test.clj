(ns futon3c.circus.serpent-test
  "蜴 step 1b: publish! layout and refusals, run-once! activity, pointer
  atomicity."
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [futon3c.circus.activity :as activity]
            [futon3c.circus.librarian :as librarian]
            [futon3c.circus.serpent :as serpent]
            [futon3c.circus.serpent-graph :as sg]
            [futon3c.circus.trace :as trace]
            [futon3c.xiang.lu-rerank :as lu])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:dynamic *root* nil)

(defn- tmp-root []
  (let [d (Files/createTempDirectory "serpent-1b" (make-array FileAttribute 0))]
    (str (.resolve d "mined-pattern-graph.json"))))

(defn- delete-recursive! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)]
      (delete-recursive! c)))
  (io/delete-file f true))

(defn fixture [f]
  (activity/reset-activity!)
  (let [r (tmp-root)]
    (binding [*root* r]
      ;; Every test writes its change record under the temp root: before
      ;; this, tests that publish wrote fixture lines into the real
      ;; ~/storage/serpent/changes.jsonl (five on 2027-01-02).
      (try (with-redefs [serpent/root r
                         serpent/changes-path (str r "/changes.jsonl")]
             (f))
           (finally (delete-recursive! (io/file (.getParent (io/file r)))))))))

(use-fixtures :each fixture)

;; ------------------------------------------------------------- fixtures

(defn- graph
  "A minimal build_graph-shaped value with RECORDS records and N edges of
  the given KIND."
  [records kind n]
  {"records" records
   "patterns" (inc n)
   "pattern_ids" (vec (map #(str "p/" %) (range (inc n))))
   "edges" (vec (for [i (range n)]
                  {"a" "p/0" "b" (str "p/" (inc i)) "kind" kind
                   "evidence" [{"at" (str "x" i)}]}))})

(defn- generations []
  (let [d (io/file (str *root* ".generations"))]
    (if (.isDirectory d) (vec (.list d)) [])))

(defn- publication []
  (edn/read-string (slurp (str *root* ".publication.edn"))))

;; ------------------------------------------------------------- tests

(deftest publish-then-lu-reads-it-through-the-pointer
  (let [g (graph 3 "why" 4)
        res (serpent/publish! g)]
    (is (= :published (:status res)))
    (let [pointer-path (str *root* ".publication.edn")
          path (lu/graph-path pointer-path)
          loaded (lu/load-graph path)]
      (is (= (:graph-path res) path))
      (is (= 4 (count (:edges loaded))))
      (is (= #{"why"} (set (map :kind (:edges loaded)))))
      (testing "pin has the counts"
        (let [pin (edn/read-string (slurp (:pin-path res)))]
          (is (= :wm/pattern-graph-pin-v1 (:schema pin)))
          (is (= 3 (:records pin)))
          (is (= 4 (:edge-count pin)))
          (is (= {"why" 4} (into {} (:per-kind pin)))))))))

(deftest same-sha-publishes-no-new-generation
  (let [g (graph 3 "why" 4)]
    (is (= :published (:status (serpent/publish! g))))
    (is (= :serpent/same-sha (:kind (serpent/publish! g))))
    (is (= 1 (count (generations))))))

(deftest shrunk-graph-is-refused-and-publication-unchanged
  (let [big (graph 10 "why" 20)
        pub1 (serpent/publish! big)]
    (is (= :published (:status pub1)))
    (testing "fewer records is refused"
      (let [res (serpent/publish! (graph 9 "why" 20))]
        (is (= :refused (:status res)))
        (is (= :serpent/shrunk (:kind res)))))
    (testing "a kind down by more than 10% is refused"
      (let [res (serpent/publish! (graph 10 "why" 17))]
        (is (= :refused (:status res)))))
    (testing "a kind down by 10% or less still publishes"
      (let [res (serpent/publish! (graph 10 "why" 19))]
        (is (= :published (:status res))))
      ;; restore the big publication
      (serpent/publish! big))
    (testing "the publication is unchanged after refusals"
      (is (= (:sha256 pub1) (:sha256 (publication)))))
    (testing "the refusal was recorded as a :serpent failure"
      (is (= :failed (get-in (activity/snapshot) [:serpent :last-outcome :status]))))))

(deftest run-once-advances-and-publishes-with-activity
  (let [dirs {:batches "/nonexistent-batches"
              :live ""
              :library "/nonexistent-library"
              :diffs "/nonexistent-diffs"}
        res (serpent/run-once! dirs)]
    (is (= :published (:status res)))
    (is (= 0 (get (edn/read-string (slurp (:pin-path res))) :records)))
    (let [s (get (activity/snapshot) :serpent)]
      (is (= 0 (:in-flight s)))
      (is (= :ok (get-in s [:last-outcome :status]))))))

(deftest concurrent-passes-run-one-at-a-time
  ;; 2027-01-02: a REPL run-once! beside the daemon's pass asked the
  ;; librarian about the same requests twice. Passes are serialised.
  (let [active (atom 0)
        peak (atom 0)
        dirs {:batches "/nonexistent-batches" :live ""
              :library "/nonexistent-library" :diffs "/nonexistent-diffs"}]
    (with-redefs [librarian/answer-open-requests!
                  (fn [& _]
                    (swap! peak max (swap! active inc))
                    (Thread/sleep 150)
                    (swap! active dec)
                    nil)]
      (let [fs (doall (repeatedly 3 #(future (serpent/run-once! dirs))))]
        (run! deref fs)
        (is (= 1 @peak))))))

(deftest run-once-in-flight-during-a-blocked-pass
  (let [entered (promise)
        release (promise)
        fake-state (assoc (sg/empty-state) :graph (graph 1 "why" 1))]
    (with-redefs [sg/advance (fn [state _dirs]
                               (deliver entered :in)
                               @release
                               (merge state fake-state))]
      (let [f (future (serpent/run-once!
                       {:batches "b" :live "" :library "l" :diffs "d"}))]
        @entered
        (is (= 1 (get-in (activity/snapshot) [:serpent :in-flight])))
        (deliver release :done)
        (is (= :published (:status @f)))
        (is (= 0 (get-in (activity/snapshot) [:serpent :in-flight])))))))

(deftest pointer-is-never-partial-during-repeated-publishes
  (testing "publication.edn always parses completely while alternating graphs"
    (let [ga (graph 10 "why" 20)
          gb (graph 11 "why" 22)
          stop (atom false)
          reader (future
                   (loop []
                     (when-not @stop
                       (let [f (io/file (str *root* ".publication.edn"))]
                         (when (.exists f)
                           ;; any read that returns content must be the full
                           ;; map; a partial write would throw or lose keys
                           (let [p (edn/read-string (slurp f))]
                             (is (= #{:schema :graph-path :pin-path :sha256}
                                    (set (keys p)))))))
                       (recur))))]
      (dotimes [_ 30]
        (serpent/publish! ga)
        (serpent/publish! gb))
      (reset! stop true)
      @reader)))

(deftest old-generations-are-pruned
  (doseq [n (range 1 6)]
    (is (= :published (:status (serpent/publish! (graph n "why" n))))))
  (is (= serpent/keep-generations (count (generations))))
  (testing "the published generation is always kept"
    (is (.isFile (io/file (:graph-path (publication)))))))

(deftest fewer-votes-than-the-pin-is-refused
  (let [with-votes (assoc (graph 10 "why" 5)
                          "votes" {"p/0" [{"outcome" "applied"} {"outcome" "rejected"}]
                                   "p/1" [{"outcome" "adapted"}]})
        pub1 (serpent/publish! with-votes)]
    (is (= :published (:status pub1)))
    (is (= 3 (:votes (edn/read-string (slurp (:pin-path pub1))))))
    (let [res (serpent/publish! (assoc (graph 10 "why" 5)
                                       "votes" {"p/0" [{"outcome" "applied"}]}))]
      (is (= :refused (:status res)))
      (is (= :serpent/shrunk (:kind res)))
      (is (= {:was 3 :now 1} (get-in res [:detail :votes]))))
    (is (= (:sha256 pub1) (:sha256 (publication))) "publication unchanged")))

(deftest turn-requests-during-a-pass-collapse-into-one-more-pass
  ;; Joe 2027-01-01: passes are turn-driven. Requests that arrive while a
  ;; pass runs must give exactly one more pass, not one per request and
  ;; not none.
  (let [calls (atom 0)
        first-started (promise)
        release (promise)
        done (promise)]
    (with-redefs [serpent/run-once! (fn [& _args]
                                      (when (= 1 (swap! calls inc))
                                        (deliver first-started true)
                                        @release)
                                      (when (= 2 @calls) (deliver done true))
                                      {:status :skipped})]
      (is (= :started (serpent/request-pass! "turn-a")))
      (is (true? (deref first-started 2000 false)))
      (is (= :queued (serpent/request-pass! "turn-b")))
      (is (= :queued (serpent/request-pass! "turn-c")))
      (deliver release true)
      (is (true? (deref done 2000 false)))
      (Thread/sleep 200)
      (is (= 2 @calls))
      (is (= :started (serpent/request-pass! "turn-d")) "idle again after the extra pass")
      (Thread/sleep 200)
      (is (= 3 @calls)))))

;; ------------------------------------------------------------- O1a: change record

(defn- vote-record [outcome]
  (json/generate-string
   {"origin" "operator" "session_id" "s1" "agent_id" "claude-1"
    "turn_id" "turn-t1" "created_at" "2027-01-04T10:00"
    "pattern_use" {"pattern" "p/a" "outcome" outcome "text" "reason"
                   "at" "2027-01-04T10:01"}}))

(deftest publishing-pass-appends-a-change-record
  (let [base (.getParent (io/file *root*))
        libf (io/file base "library/p/a.flexiarg")
        turnf (io/file base "turns/turn-t1.json")
        changes (str base "/changes.jsonl")
        dirs {:batches (str base "/no-batches") :live ""
              :library (str base "/library") :diffs (str base "/no-diffs")
              :turns (str base "/turns")}
        spans (atom [])]
    (.mkdirs (.getParentFile libf))
    (spit libf "@title a\n")
    (.mkdirs (.getParentFile turnf))
    (spit turnf (vote-record "applied"))
    (with-redefs [serpent/changes-path changes
                  trace/write-line!
                  (fn [_end-ms line] (swap! spans conj line) nil)]
      (reset! @#'serpent/!miner-state (sg/empty-state))
      (let [res1 (serpent/run-once! dirs)
            l1 (json/parse-string (slurp changes) false)]
        (is (= :published (:status res1)))
        (testing "the first pass has nothing to diff against: a compact bootstrap marker"
          (is (= {"bootstrap" true "patterns" 1 "turns" 1}
                 (select-keys l1 ["bootstrap" "patterns" "turns"])))
          (is (nil? (get l1 "changed")))
          (is (= (:sha256 res1) (get l1 "generation")))))
      (testing "a no-change pass writes nothing"
        (serpent/run-once! dirs)
        (is (= 1 (count (str/split-lines (slurp changes))))))
      (testing "a replaced file moves fit->reject and names its turn"
        (spit turnf (vote-record "rejected"))
        (.setLastModified turnf (+ 5000 (.lastModified turnf)))
        (let [res3 (serpent/run-once! dirs)]
          (is (= :published (:status res3)))
          (let [l2 (json/parse-string
                    (second (str/split-lines (slurp changes))) false)]
            (is (= #{{"pattern" "p/a" "field" "fit" "from" 1 "to" 0}
                     {"pattern" "p/a" "field" "reject" "from" 0 "to" 1}}
                   (set (get l2 "changed"))))
            (is (= ["turn-t1"] (get l2 "because")))
            (is (= 0 (get l2 "unchanged_patterns")))
            (testing "the span records the change count"
              (is (some #(= 2 (get-in % ["detail" :changes])) @spans)))))))))
