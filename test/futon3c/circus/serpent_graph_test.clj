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

;; ------------------------------------------------------------- step 2a: votes

(defn- add-turn-record!
  [name {:keys [origin session agent turn-id at pu choice acts]}]
  (write! (str "turns/" name)
          (json/generate-string
           (merge {"origin" (or origin "operator")
                   "session_id" session
                   "agent_id" agent
                   "turn_id" turn-id
                   "created_at" at}
                  (when pu {"pattern_use" pu})
                  (when choice {"pattern_choice" choice})
                  (when acts {"acts" acts})))))

(defn- vote-fixture!
  "Three operator votes in two sessions (applied, scope rejection, text
  rejection), a non-operator record and a list-shaped file."
  []
  (flexiarg-tree!)
  (add-turn-record! "turn-a.json"
                    {:session "s1" :agent "claude-1" :turn-id "turn-a"
                     :at "2026-01-01T10:00"
                     :pu {"pattern" "象/a" "outcome" "applied"
                          "text" "fit the turn" "at" "2026-01-01T10:01"}
                     :choice {"candidate_ids" ["象/a" "象/b" "not/in-library"]}})
  (add-turn-record! "turn-b.json"
                    {:session "s1" :agent "claude-1" :turn-id "turn-b"
                     :at "2026-01-01T11:00"
                     :pu {"pattern" "象/b" "outcome" "rejected"
                          "text" "wrong scope" "at" "2026-01-01T11:01"}
                     :choice {"candidate_ids" ["象/a" "象/b"]}})
  (add-turn-record! "turn-c.json"
                    {:session "s2" :agent "codex-9" :turn-id "turn-c"
                     :at "2026-01-02T09:00"
                     :pu {"pattern" "象/b" "outcome" "rejected"
                          "rejection_kind" "text"
                          "text" "the IF misnames the actor"
                          "at" "2026-01-02T09:01"}
                     :choice {"candidate_ids" ["象/b" "象/c"]}})
  (add-turn-record! "turn-d.json"
                    {:origin "reply" :session "s2" :agent "codex-9"
                     :turn-id "turn-d" :at "2026-01-02T09:05"
                     :pu {"pattern" "象/d" "outcome" "applied" "text" "x"}})
  (write! "turns/turn-list.json" "[1,2,3]"))

(deftest votes-collected-across-sessions-incrementally
  (vote-fixture!)
  (let [dirs {:batches (str *root* "/batches")
              :live (str *root* "/live")
              :library (str *root* "/library")
              :diffs (str *root* "/diffs")
              :turns (str *root* "/turns")}
        s1 (sg/advance (sg/empty-state) dirs)
        v1 (get (sg/graph-value s1) "votes")]
    (testing "two patterns voted on; reply record and list file skipped"
      (is (= #{"象/a" "象/b"} (set (keys v1)))))
    (is (= [{"outcome" "applied" "text" "fit the turn" "rejection_kind" nil
             "session" "s1" "turn" "turn-a" "at" "2026-01-01T10:01"
             "agent" "claude-1" "intents" [] "offered_with" ["象/b"]}]
           (get v1 "象/a")))
    (testing "象/b's two votes sorted by at, both rejection kinds kept"
      (is (= [{"outcome" "rejected" "text" "wrong scope" "rejection_kind" nil
               "session" "s1" "turn" "turn-b" "at" "2026-01-01T11:01"
               "agent" "claude-1" "intents" [] "offered_with" ["象/a"]}
              {"outcome" "rejected" "text" "the IF misnames the actor"
               "rejection_kind" "text" "session" "s2" "turn" "turn-c"
               "at" "2026-01-02T09:01" "agent" "codex-9" "intents" []
               "offered_with" ["象/c"]}]
             (get v1 "象/b"))))
    (testing "a second pass with a new vote adds only it"
      (add-turn-record! "turn-e.json"
                        {:session "s2" :agent "codex-9" :turn-id "turn-e"
                         :at "2026-01-02T10:00"
                         :pu {"pattern" "象/a" "outcome" "adapted"
                              "text" "narrowed" "at" "2026-01-02T10:01"}})
      (let [s2 (sg/advance s1 dirs)
            v2 (get (sg/graph-value s2) "votes")]
        (is (= 2 (count (get v2 "象/a"))))
        (is (= "adapted" (get-in v2 ["象/a" 1 "outcome"])))
        (is (= 6 (count (:turn-cursor s2)))
            "one new file parsed; the five earlier ones cached")))))

(deftest changed-turn-record-replaces-its-vote
  (vote-fixture!)
  (let [dirs {:batches (str *root* "/batches") :live (str *root* "/live")
              :library (str *root* "/library") :diffs (str *root* "/diffs")
              :turns (str *root* "/turns")}
        s1 (sg/advance (sg/empty-state) dirs)
        f (io/file *root* "turns/turn-a.json")]
    (add-turn-record! "turn-a.json"
                      {:session "s1" :agent "claude-1" :turn-id "turn-a"
                       :at "2026-01-01T10:00"
                       :pu {"pattern" "象/c" "outcome" "obvious"
                            "text" "already knew" "at" "2026-01-01T10:02"}})
    (.setLastModified f (+ 5000 (.lastModified f)))
    (let [s2 (sg/advance s1 dirs)
          v2 (get (sg/graph-value s2) "votes")]
      (is (nil? (get v2 "象/a")) "the old vote is gone")
      (is (= [{"outcome" "obvious" "text" "already knew" "rejection_kind" nil
               "session" "s1" "turn" "turn-a" "at" "2026-01-01T10:02"
               "agent" "claude-1" "intents" [] "offered_with" []}]
             (get v2 "象/c")))
      (is (= 2 (count (get v2 "象/b"))) "untouched votes unchanged"))))

;; ------------------------------------------------------------- R2: redirects

(defn- redirect-fixture!
  "Five operator records exercising 🈘 mining plus one reply record that
  must be ignored: r1 rejected use redirecting to two ids; r2 rejected
  use with words-only redirect (missing names exercise the red-link
  rule); r3 choice-none with 3 candidates and one target; r4 a ㊡
  request; r5 (added by the second pass) replaces r1's redirect."
  []
  (flexiarg-tree!)
  (add-turn-record! "turn-r1.json"
                    {:session "s1" :agent "kimi-2" :turn-id "turn-r1"
                     :at "2026-01-04T10:00"
                     :acts [{"id" "a1" "kind" "propose" "about" "vocab"
                             "author" "operator" "port?" true}
                            ;; the reply's own act: not the turn's context
                            {"id" "r1" "kind" "delegate" "author" "kimi-2"
                             "port?" true}]
                     :pu {"pattern" "象/b" "outcome" "rejected"
                          "text" "wrong scope 🈘 象/c" "at" "2026-01-04T10:01"
                          "redirect" {"raw" "象/c" "ids" ["象/c" "象/d"]
                                      "missing" []}}})
  (add-turn-record! "turn-r2.json"
                    {:session "s1" :agent "kimi-2" :turn-id "turn-r2"
                     :at "2026-01-04T11:00"
                     :pu {"pattern" "象/e" "outcome" "rejected"
                          "text" "none fits 🈘 and/or" "at" "2026-01-04T11:01"
                          "redirect" {"raw" "and/or" "ids" []
                                      "missing" ["and/or" "a/b" "123/456"]}}})
  (add-turn-record! "turn-r3.json"
                    {:session "s2" :agent "claude-4" :turn-id "turn-r3"
                     :at "2026-01-05T09:00"
                     :choice {"choice" "none" "text" "none fit 🈘 名/f"
                              "at" "2026-01-05T09:01"
                              "candidate_ids" ["象/a" "象/b" "象/c"]
                              "redirect" {"raw" "名/f" "ids" ["名/f"]
                                          "missing" []}}})
  (add-turn-record! "turn-r4.json"
                    {:session "s2" :agent "claude-4" :turn-id "turn-r4"
                     :at "2026-01-05T10:00"
                     :choice {"choice" "none" "request" true "mark" "㊡"
                              "text" "no pattern fits; please write one"
                              "at" "2026-01-05T10:01"
                              "candidate_ids" ["象/a"]}})
  (add-turn-record! "turn-r5.json"
                    {:origin "reply" :session "s2" :agent "claude-4"
                     :turn-id "turn-r5" :at "2026-01-05T11:00"
                     :pu {"pattern" "象/a" "outcome" "rejected" "text" "x"
                          "redirect" {"raw" "象/c" "ids" ["象/c"]
                                      "missing" []}}}))

(deftest redirects-requests-red-links-mined-incrementally
  (redirect-fixture!)
  (let [dirs {:batches (str *root* "/batches") :live (str *root* "/live")
              :library (str *root* "/library") :diffs (str *root* "/diffs")
              :turns (str *root* "/turns")}
        s1 (sg/advance (sg/empty-state) dirs)
        g1 (sg/graph-value s1)]
    (testing "rejected use line yields one edge per target id, kind use"
      (is (= [{"from" "象/b" "to" "象/c" "raw" "象/c" "turn" "turn-r1"
               "session" "s1" "agent" "kimi-2" "at" "2026-01-04T10:01"
               "intents" [{"id" "a1" "kind" "propose" "about" "vocab"
                           "author" "operator" "port?" true}]
               "kind" "use"}
              {"from" "象/b" "to" "象/d" "raw" "象/c" "turn" "turn-r1"
               "session" "s1" "agent" "kimi-2" "at" "2026-01-04T10:01"
               "intents" [{"id" "a1" "kind" "propose" "about" "vocab"
                           "author" "operator" "port?" true}]
               "kind" "use"}]
             (filterv #(= "use" (get % "kind")) (get g1 "redirects")))))
    (testing "choice-none line yields one edge per offered candidate"
      (is (= [{"from" "象/a" "to" "名/f"} {"from" "象/b" "to" "名/f"}
              {"from" "象/c" "to" "名/f"}]
             (mapv #(select-keys % ["from" "to"])
                   (filter #(= "choice" (get % "kind"))
                           (get g1 "redirects"))))))
    (testing "words-only redirect makes no edge; red-link rule drops a/b
      and 123/456, keeps and/or"
      (is (= {"and/or" {"count" 1 "turns" ["turn-r2"]}}
             (get g1 "red_links"))))
    (testing "㊡ request line is a helpdesk entry, words-only 🈘 too"
      (is (= [{"turn" "turn-r2" "session" "s1" "agent" "kimi-2"
               "at" "2026-01-04T11:01" "raw" "and/or"
               "text" "none fits 🈘 and/or"
               "source" "redirect-words"}
              {"turn" "turn-r4" "session" "s2" "agent" "claude-4"
               "at" "2026-01-05T10:01" "raw" ""
               "text" "no pattern fits; please write one"
               "source" "pattern-line"}]
             (get g1 "requests"))))
    (testing "reply-origin record with 🈘 is ignored"
      (is (not-any? #(= "turn-r5" (get % "turn")) (get g1 "redirects"))))
    (testing "a second pass after one file changes replaces its facts"
      (let [f (io/file *root* "turns/turn-r1.json")]
        (add-turn-record! "turn-r1.json"
                          {:session "s1" :agent "kimi-2" :turn-id "turn-r1"
                           :at "2026-01-04T10:00"
                           :pu {"pattern" "象/b" "outcome" "rejected"
                                "text" "wrong scope 🈘 象/e"
                                "at" "2026-01-04T10:01"
                                "redirect" {"raw" "象/e" "ids" ["象/e"]
                                            "missing" []}}})
        (.setLastModified f (+ 5000 (.lastModified f)))
        (let [g2 (sg/graph-value (sg/advance s1 dirs))]
          (is (= #{"象/e"}
                 (into #{} (map #(get % "to"))
                       (filter #(= "turn-r1" (get % "turn"))
                               (get g2 "redirects"))))
              "r1's old 象/c and 象/d edges are gone")
          (is (= 4 (count (get g2 "redirects"))))
          (is (= 2 (count (get g2 "requests"))))
          (is (= {"and/or" {"count" 1 "turns" ["turn-r2"]}}
                 (get g2 "red_links"))))))))

;; ------------------------------------------------------------- O1a: standings

(defn- standings-fixture! []
  (flexiarg-tree!)
  (add-turn-record! "turn-s1.json"
                    {:session "s1" :agent "kimi-2" :turn-id "turn-s1"
                     :at "2027-01-04T10:00"
                     :acts [{"id" "a1" "kind" "propose" "about" "vocab"
                             "author" "operator" "port?" true}
                            {"id" "a2" "kind" "note" "about" "agent's act"
                             "author" "claude-4" "port?" true}]
                     :pu {"pattern" "象/a" "outcome" "applied"
                          "text" "fit" "at" "2027-01-04T10:01"}})
  (add-turn-record! "turn-s2.json"
                    {:session "s1" :agent "kimi-2" :turn-id "turn-s2"
                     :at "2027-01-04T11:00"
                     :acts [{"id" "a3" "kind" "question" "about" "q"
                             "author" "operator" "port?" true}]
                     :pu {"pattern" "象/a" "outcome" "rejected"
                          "rejection_kind" "text" "text" "wording fault"
                          "at" "2027-01-04T11:01"}})
  (add-turn-record! "turn-s3.json"
                    {:session "s2" :agent "claude-4" :turn-id "turn-s3"
                     :at "2027-01-05T09:00"
                     :acts [{"id" "a4" "kind" "propose" "about" "scope"
                             "author" "operator" "port?" true}]
                     :pu {"pattern" "象/b" "outcome" "rejected"
                          "text" "wrong scope 🈘 象/c" "at" "2027-01-05T09:01"
                          "redirect" {"raw" "象/c" "ids" ["象/c"]
                                      "missing" []}}}))

(deftest standings-learned-from-votes-and-redirects
  (standings-fixture!)
  (let [dirs {:batches (str *root* "/batches") :live (str *root* "/live")
              :library (str *root* "/library") :diffs (str *root* "/diffs")
              :turns (str *root* "/turns")}
        s1 (sg/advance (sg/empty-state) dirs)
        g1 (sg/graph-value s1)]
    (testing "standings exact; votes carry operator-authored intents"
      (is (= {"fit" 1 "reject" 0 "text_fault" 1 "redirected_from" 0
              "redirected_to" 0
              "by_context" {"propose" {"fit" 1}}}
             (get-in g1 ["standings" "象/a"])))
      (is (= {"fit" 0 "reject" 1 "text_fault" 0 "redirected_from" 1
              "redirected_to" 0
              "by_context" {"propose" {"reject" 1}}}
             (get-in g1 ["standings" "象/b"])))
      (is (= {"fit" 0 "reject" 0 "text_fault" 0 "redirected_from" 0
              "redirected_to" 1
              "by_context" {"propose" {"redirected_to" 1}}}
             (get-in g1 ["standings" "象/c"])))
      (is (= [{"id" "a1" "kind" "propose" "about" "vocab"
               "author" "operator" "port?" true}]
             (get-in g1 ["votes" "象/a" 0 "intents"]))
          "the agent-authored act is not an intent"))
    (testing "text faults stay out of reject and by_context"
      (is (= 0 (get-in g1 ["standings" "象/a" "reject"])))
      (is (not (contains? (get-in g1 ["standings" "象/a" "by_context"])
                          "question"))))
    (testing "edges_learned aggregates redirects"
      (is (= {"redirect" [["象/b" "象/c" 1]]} (get g1 "edges_learned"))))
    (testing "a replaced file moves fit->reject"
      (let [f (io/file *root* "turns/turn-s1.json")]
        (add-turn-record! "turn-s1.json"
                          {:session "s1" :agent "kimi-2" :turn-id "turn-s1"
                           :at "2027-01-04T10:00"
                           :acts [{"id" "a1" "kind" "propose" "about" "vocab"
                                   "author" "operator" "port?" true}]
                           :pu {"pattern" "象/a" "outcome" "rejected"
                                "text" "no longer" "at" "2027-01-04T10:01"}})
        (.setLastModified f (+ 5000 (.lastModified f)))
        (let [g2 (sg/graph-value (sg/advance s1 dirs))]
          (is (= {"fit" 0 "reject" 1 "text_fault" 1 "redirected_from" 0
                  "redirected_to" 0
                  "by_context" {"propose" {"reject" 1}}}
                 (get-in g2 ["standings" "象/a"])))
          (is (= #{"turn-s1"} (:last-turn-changes (sg/advance s1 dirs))))
          )))))

(deftest advance-names-the-turns-whose-facts-changed
  (standings-fixture!)
  (let [dirs {:batches (str *root* "/batches") :live (str *root* "/live")
              :library (str *root* "/library") :diffs (str *root* "/diffs")
              :turns (str *root* "/turns")}
        s1 (sg/advance (sg/empty-state) dirs)]
    (is (= #{"turn-s1" "turn-s2" "turn-s3"} (:last-turn-changes s1))
        "first pass: every fact-bearing turn is new")
    (let [s2 (sg/advance s1 dirs)]
      (is (= #{} (:last-turn-changes s2)) "a no-change pass names nothing"))
    (let [f (io/file *root* "turns/turn-s2.json")]
      (.setLastModified f (+ 5000 (.lastModified f)))
      (let [s3 (sg/advance s1 dirs)]
        (is (= #{"turn-s2"} (:last-turn-changes s3))
            "a re-read file names its turn")
        (io/delete-file (io/file *root* "turns/turn-s3.json"))
        (let [s4 (sg/advance s3 dirs)]
          (is (= #{"turn-s3"} (:last-turn-changes s4))
              "a vanished file names the turn its facts carried"))))))

(deftest helpdesk-queue-from-both-sources
  (flexiarg-tree!)
  ;; operator record: own -o- ㊡ act, and a withdraw of the agent's act
  (add-turn-record! "turn-h1.json"
                    {:session "s1" :agent "claude-1" :turn-id "turn-h1"
                     :at "2026-01-03T10:00"
                     :acts [{"id" "turn-h1-o-0" "kind" "request-help"
                             "mark" "㊡" "author" "operator"
                             "at" "2026-01-03T10:00"
                             "text" "(bug) the launcher ignores the flag"}
                            {"id" "turn-h1-f-s1-0" "kind" "propose"
                             "author" "operator" "at" "2026-01-03T10:00"}
                            {"id" "turn-h1-f-s2-0" "kind" "withdraw"
                             "author" "operator" "at" "2026-01-03T10:05"
                             "target" "turn-h2-r-0"}]})
  ;; agent record: reply paragraph ㊡ act (later withdrawn by turn-h1)
  (add-turn-record! "turn-h2.json"
                    {:origin "agent" :session "s1" :agent "claude-1"
                     :turn-id "turn-h2" :at "2026-01-03T10:01"
                     :acts [{"id" "turn-h2-r-0" "kind" "request-help"
                             "mark" "㊡" "author" "claude-1"
                             "at" "2026-01-03T10:01"
                             "text" "(missing pattern) nothing offered is about bug triage"}]})
  ;; operator record: pattern-line ㊡ request
  (add-turn-record! "turn-h3.json"
                    {:session "s2" :agent "kimi-2" :turn-id "turn-h3"
                     :at "2026-01-03T11:00"
                     :choice {"choice" "none" "request" true
                              "candidate_ids" ["象/a"]
                              "text" "no pattern fits; please write one"
                              "at" "2026-01-03T11:01"}})
  (let [dirs {:batches (str *root* "/batches") :live (str *root* "/live")
              :library (str *root* "/library") :diffs (str *root* "/diffs")
              :turns (str *root* "/turns")}
        g (sg/graph-value (sg/advance (sg/empty-state) dirs))
        helpdesk (get g "helpdesk")
        by-id (into {} (map (juxt #(get % "id") identity)
                          (get helpdesk "requests")))]
    (testing "both sources land, with asker and kind"
      (is (= {"id" "turn-h1-o-0" "kind" "unclassified" "source" "paragraph"
              "turn" "turn-h1" "session" "s1" "asker" "joe"
              "at" "2026-01-03T10:00"
              "text" "(bug) the launcher ignores the flag"
              "raw" "(bug) the launcher ignores the flag"
              "state" "open"}
             (by-id "turn-h1-o-0")))
      (is (= "claude-1" (get (by-id "turn-h2-r-0") "asker")))
      (is (= "paragraph" (get (by-id "turn-h2-r-0") "source")))
      (is (= {"kind" "pattern" "source" "pattern-line" "asker" "kimi-2"
              "state" "open"}
             (select-keys (by-id "turn-h3-pattern")
                          ["kind" "source" "asker" "state"]))))
    (testing "a withdraw act whose target is the act id closes the request"
      (is (= "withdrawn" (get (by-id "turn-h2-r-0") "state"))))
    (testing "the flat requests list is unchanged, answers map is empty"
      (is (= 1 (count (get g "requests"))))
      (is (= {} (get helpdesk "answers"))))
    (testing "an answers entry would mark a request answered"
      (is (= "answered"
             (get (first (sg/helpdesk-list
                          {"f" {:helpdesk [(dissoc (by-id "turn-h1-o-0") "state")]
                                :withdrawn [] :requests []}}
                          {"turn-h1-o-0" {"answer" "sourced"}}))
                  "state"))))))

(deftest answers-file-marks-requests-answered
  (flexiarg-tree!)
  (add-turn-record! "turn-an.json"
                    {:session "s2" :agent "kimi-2" :turn-id "turn-an"
                     :at "2027-01-05T11:00"
                     :choice {"choice" "none" "request" true
                              "candidate_ids" ["象/a"]
                              "text" "no pattern fits; please write one"
                              "at" "2027-01-05T11:01"}})
  (let [answers-file (io/file *root* "answers.jsonl")
        dirs {:batches (str *root* "/batches") :live (str *root* "/live")
              :library (str *root* "/library") :diffs (str *root* "/diffs")
              :turns (str *root* "/turns")
              :answers (.getPath answers-file)}]
    (let [g (sg/graph-value (sg/advance (sg/empty-state) dirs))]
      (is (= "open" (get (first (get-in g ["helpdesk" "requests"])) "state")))
      (is (= {} (get-in g ["helpdesk" "answers"]))))
    (spit answers-file
          (str (json/generate-string
                {"id" "turn-an-pattern" "at" "2027-01-05T12:00"
                 "answer" {"kind" "existing" "pattern" "象/b"}
                 "candidates" ["象/b"] "seat" "驴-haiku" "ms" 5})
               "\n"))
    (let [g (sg/graph-value (sg/advance (sg/empty-state) dirs))]
      (is (= "answered"
             (get (first (get-in g ["helpdesk" "requests"])) "state")))
      (is (= "existing"
             (get-in g ["helpdesk" "answers" "turn-an-pattern" "answer" "kind"])))
      (testing "last line wins"
        (spit answers-file
              (str (slurp answers-file)
                   (json/generate-string
                    {"id" "turn-an-pattern" "at" "2027-01-05T13:00"
                     "answer" {"kind" "none" "suggested" "x/y"}
                     "candidates" [] "seat" "驴-haiku" "ms" 3})
                   "\n"))
        (is (= "none"
               (get-in (sg/graph-value (sg/advance (sg/empty-state) dirs))
                       ["helpdesk" "answers" "turn-an-pattern" "answer" "kind"])))))))
