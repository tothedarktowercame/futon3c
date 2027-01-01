(ns futon3c.circus.serpent-graph-test
  "Cold-comparator test for 蜴 step 1a: incremental advance over 2-3
  passes must equal one full run of scripts/mined_pattern_graph.py on the
  final tree."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [futon3c.circus.serpent-graph :as sg])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private python-script
  (.getAbsolutePath (io/file "scripts" "mined_pattern_graph.py")))

(def ^:dynamic *root* nil)

(defn- tmp-dir []
  (str (Files/createTempDirectory "serpent-test" (make-array FileAttribute 0))))

(defn- delete-recursive! [^File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)]
      (delete-recursive! c)))
  (io/delete-file f true))

(defn fixture [f]
  (let [d (tmp-dir)]
    (binding [*root* d]
      (try (f)
           (finally (delete-recursive! (io/file d)))))))

(use-fixtures :each fixture)

;; ------------------------------------------------------------- fixture tree

(def ^:private patterns
  "Six library flexiargs: 象/a .. 象/e plus 名/f, with authored @why/@how."
  {"象/a" "@title a\n@why 象/b\n@how see 象/c and 名/f for the practice\n"
   "象/b" "@title b\n@why 象/c 象/d\n@how do it\n"
   "象/c" "@title c\n@how recites 象/a, which is not a citation\n@how mentions 名/f\n"
   "象/d" "@title d\n@why\n"
   "象/e" "@title e\n"
   "名/f" "@title f\n@why 象/e\n"})

(defn- write! [^String rel content]
  (let [f (io/file *root* rel)]
    (.mkdirs (.getParentFile f))
    (spit f content)
    f))

(defn- flexiarg-tree! []
  (doseq [[pid content] patterns]
    (write! (str "library/" pid ".flexiarg") content)))

(defn- analysis-json
  "One analysis record. frags: [[cites rejs] ...] -> sentences s0."
  [request-file frags]
  (json/generate-string
   {"request_file" request-file
    "sentences" [{"id" "s0"
                  "fragments"
                  (vec (map-indexed
                        (fn [_k [cites rejs]]
                          {"pattern_refs" (vec (map (fn [id] {"id" id}) cites))
                           "pattern_rejections"
                           (vec (map (fn [[id reason]]
                                       {"id" id "reason" reason})
                                     rejs))})
                        frags))}]}))

(defn- add-analysis!
  "Write an analysis plus its request file. Returns the analysis file."
  [^String rel {:keys [session created-at frags]}]
  (let [req-rel (str (.replaceFirst rel "\\.analysis\\.json$" "") ".request.json")
        _ (write! req-rel (json/generate-string {"session_id" session
                                                 "created_at" created-at}))
        req-name (last (str/split req-rel #"/"))]
    (write! rel (analysis-json req-name frags))))

(defn- diffs-tree! []
  (write! "diffs/d1.json"
          (json/generate-string
           {"schema" "pattern-graph-diff-v1"
            "source" {"run" "run-1" "target" "t"}
            "add_edges" [{"a" "象/a" "b" "象/e"
                          "evidence" [{"at" "run-1" "note" "kept"}]}]
            "add_uses" [{"pattern" "象/a" "position" 1 "wants" ["w"]}]}))
  ;; duplicate of run-1 under another name: must add nothing
  (write! "diffs/d2.json"
          (json/generate-string
           {"schema" "pattern-graph-diff-v1"
            "source" {"run" "run-1" "target" "t"}
            "add_edges" [{"a" "象/b" "b" "名/f" "evidence" [{"at" "dup"}]}]
            "add_uses" []})))

(defn- build-fixture-pass1! []
  ;; Session s1: turns t1,t2 (t3 arrives in pass 2, out of order).
  ;; Session s2: one turn with a rejection. Session s3: batch b2, pass 2.
  (flexiarg-tree!)
  (diffs-tree!)
  (add-analysis! "batches/b1/t1.analysis.json"
                 {:session "s1" :created-at "2026-01-01T10:00"
                  :frags [[["象/a" "象/b"] []]]})
  (add-analysis! "batches/b1/t2.analysis.json"
                 {:session "s1" :created-at "2026-01-01T11:00"
                  :frags [[["象/c"] []]]})
  (add-analysis! "live/turn-live1.json.analysis.json"
                 {:session "s2" :created-at "2026-01-02T09:00"
                  :frags [[["象/d" "象/e"] [["象/b" "too broad"]]]]}))

(defn- build-fixture-pass2! []
  ;; Adds: s1's third turn (in order), s2's second turn citing 象/b, and a
  ;; batch-b2 analysis in a new session s3.
  (add-analysis! "batches/b1/t3.analysis.json"
                 {:session "s1" :created-at "2026-01-01T12:00"
                  :frags [[["名/f" "象/d"] []]]})
  (add-analysis! "live/turn-live2.json.analysis.json"
                 {:session "s2" :created-at "2026-01-02T10:00"
                  :frags [[["象/b"] []]]})
  (add-analysis! "batches/b2/t4.analysis.json"
                 {:session "s3" :created-at "2026-01-03T08:00"
                  :frags [[["象/e" "名/f"] []]]}))

(defn- build-fixture-pass3-out-of-order! []
  ;; A turn of s1 whose created_at is EARLIER than s1's last mined turn:
  ;; it belongs between t2 and t3.
  (add-analysis! "batches/b2/t5.analysis.json"
                 {:session "s1" :created-at "2026-01-01T11:30"
                  :frags [[["象/e"] []]]}))

;; ------------------------------------------------------------- comparison

(defn- python-graph [root]
  (let [out (str root "/py-graph.json")
        {:keys [exit err]} (shell/sh "python3" python-script
                                     "--batches" (str root "/batches")
                                     "--live" (str root "/live")
                                     "--library" (str root "/library")
                                     "--diffs" (str root "/diffs")
                                     "--out" out
                                     "--raw-out")]
    (when-not (zero? exit)
      (throw (ex-info (str "python miner failed: " err) {:exit exit})))
    (json/parse-string (slurp out) false)))

(defn- edge-set
  "Edges as a set of {a b kind evidence-counts}; evidence order is not
  stable in the Python (set iteration), so compare evidence as a multiset:
  a set would hide an incremental pass that records the same evidence twice."
  [edges]
  (into #{}
        (map (fn [e]
               {"a" (get e "a") "b" (get e "b") "kind" (get e "kind")
                "evidence" (frequencies (get e "evidence"))}))
        edges))

(defn- same-graph? [clj-graph py-graph]
  (and (= (get clj-graph "records") (get py-graph "records"))
       (= (get clj-graph "patterns") (get py-graph "patterns"))
       (= (get clj-graph "pattern_ids") (get py-graph "pattern_ids"))
       (= (set (get clj-graph "uses")) (set (get py-graph "uses")))
       (= (edge-set (get clj-graph "edges"))
          (edge-set (get py-graph "edges")))))

(defn- advance* [state]
  (sg/advance state {:batches (str *root* "/batches")
                     :live (str *root* "/live")
                     :library (str *root* "/library")
                     :diffs (str *root* "/diffs")}))

;; ------------------------------------------------------------- tests

(deftest incremental-matches-python
  (build-fixture-pass1!)
  (let [s1 (advance* (sg/empty-state))]
    (is (some? (sg/graph-value s1)))
    (build-fixture-pass2!)
    (let [s2 (advance* s1)]
      (build-fixture-pass3-out-of-order!)
      (let [s3 (advance* s2)
            py (python-graph *root*)]
        (testing "records, patterns, uses, edges all equal the Python's"
          (is (same-graph? (sg/graph-value s3) py)))
        (testing "incremental pass read only the new files each time"
          (is (= 3 (count (:facts s1))))
          (is (= 6 (count (:facts s2))))
          (is (= 7 (count (:facts s3)))))
        (testing "out-of-order s1 turn is placed between t2 and t3"
          (let [next-in (filter #(= "next-in-session" (get % "kind"))
                                (get (sg/graph-value s3) "edges"))
                ats (into #{}
                          (mapcat #(get % "evidence"))
                          next-in)
                from-py (into #{}
                              (mapcat #(get % "evidence"))
                              (filter #(= "next-in-session" (get % "kind"))
                                      (get py "edges")))]
            (is (contains? ats {"at" "b2/t5.analysis.json -> b1/t3.analysis.json"}))
            (is (= ats from-py))))))))

(deftest mtime-change-replaces-old-evidence
  (build-fixture-pass1!)
  (let [s1 (advance* (sg/empty-state))
        f (io/file *root* "live/turn-live1.json.analysis.json")]
    ;; change the analysis: different cites; force a different mtime
    (add-analysis! "live/turn-live1.json.analysis.json"
                   {:session "s2" :created-at "2026-01-02T09:00"
                    :frags [[["象/d" "名/f"] []]]})
    (.setLastModified f (+ 5000 (.lastModified f)))
    (let [s2 (advance* s1)
          py (python-graph *root*)]
      (is (same-graph? (sg/graph-value s2) py))
      (testing "the old rejection evidence is gone"
        (is (not-any? (fn [e]
                        (and (= "rejected-beside" (get e "kind"))
                             (some #(str/includes? (str (get % "reason"))
                                                 "too broad")
                                   (get e "evidence"))))
                      (get (sg/graph-value s2) "edges")))))))

(deftest vanished-file-is-forgotten
  (build-fixture-pass1!)
  (let [s1 (advance* (sg/empty-state))]
    (io/delete-file (io/file *root* "live/turn-live1.json.analysis.json"))
    (let [s2 (advance* s1)
          py (python-graph *root*)]
      (is (same-graph? (sg/graph-value s2) py)))))
