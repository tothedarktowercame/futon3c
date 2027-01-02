(ns futon3c.agency.pattern-use-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [futon3c.agency.pattern-maintenance :as maintenance]
            [futon3c.agency.pattern-use :as pattern-use]
            [futon3c.agency.prompt-line :as prompt-line]
            [futon3c.xiang.turn-store :as turn-store]))

(defn- temp-store []
  (turn-store/store
   (str (java.nio.file.Files/createTempDirectory
         "pattern-use-" (make-array java.nio.file.attribute.FileAttribute 0)))))

(defn- record
  "A settled record whose header showed PATTERN with its text, replying REPLY."
  [pattern reply]
  {:origin "operator" :agent_id "claude-17" :session_id "s" :turn_id "t"
   :created_at "2026-12-07T00:00:00Z" :source_text "operator text"
   :reply_at "2026-12-07T00:01:00Z"
   :reply_text reply
   :proposed_patterns [{:patterns [(str "~" pattern)] :job_id "j-1"
                        :shown_source "驴/previous-round"
                        :shown_text {:pattern pattern :path (str pattern ".flexiarg")
                                     :sha256 "abc"}}]})

;; Captured verbatim from turn-8XLBOZ (claude-4, 2026-12-07): the first reply
;; written to the fixed form.
(def live-line
  "Pattern devmap-coherence/ifr-f0-sati: adapted — its THEN asks that the mindful ground be \"observable rather than assumed\"; the pilot log applies that to 驴's work, though the pattern itself is about FUTON0's vitality signals.")

(def claude-67-turn-12-line
  "candidate: Pattern devmap-coherence/ifr-f0-sati: rejected — it concerns FUTON0 vitality telemetry; this turn was a permission grant for KVM access.")

(def claude-51-turn-27-line
  "candidate: Pattern self-heal/locate-the-producer-first: applied — I read the launcher to find the one `timeout` call before proposing a fix, and the fix makes the command optional instead of assuming macOS has it.")

(deftest start-live-withholds-the-text-consumer-by-default
  (let [configured (atom nil)
        adapt-calls (atom 0)]
    (with-redefs [pattern-use/start! #(reset! configured %)
                  maintenance/adapt! (fn [_ _]
                                       (swap! adapt-calls inc)
                                       {:status :applied})]
      (pattern-use/start-live!)
      (let [receipt ((:maintenance-writer @configured)
                     "/unused"
                     {:id "turn-gated"
                      :pattern_use {:source "line" :pattern "p/a"
                                    :outcome "adapted" :text "narrower case"}
                      :proposed_patterns
                      [{:shown_text {:pattern "p/a" :path "p/a.flexiarg"
                                     :sha256 "shown-sha"}}]})]
        (is (= {:status :withheld
                :reason :text-consumer-gate-off
                :pattern-id "p/a"
                :shown-sha256 "shown-sha"
                :evidence-line
                "?evidence(adaptation): turn-gated — narrower case"}
               receipt))
        (is (zero? @adapt-calls) "the canonical text writer was not invoked")))))

(deftest the-fixed-form-is-read-from-the-end-of-a-reply
  (let [use (pattern-use/use-for
             (record "devmap-coherence/ifr-f0-sati" (str "㊥ gist\n\nbody\n\n" live-line)))]
    (is (= "line" (:source use)))
    (is (= "adapted" (:outcome use)))
    (is (= "devmap-coherence/ifr-f0-sati" (:pattern use)))
    (is (re-find #"^its THEN asks" (:text use)))
    (is (= "驴/previous-round" (:pick_source use)))))

(deftest prompt-labelled-live-lines-are-fixed-form-uses
  (doseq [[pattern line outcome]
          [["devmap-coherence/ifr-f0-sati" claude-67-turn-12-line "rejected"]
           ["self-heal/locate-the-producer-first" claude-51-turn-27-line "applied"]]]
    (let [use (pattern-use/use-for (record pattern line))]
      (is (= "line" (:source use)) line)
      (is (= pattern (:pattern use)) line)
      (is (= outcome (:outcome use)) line))))

(deftest labelled-and-unlabelled-none-lines-are-the-same-choice
  (doseq [line ["Pattern choice: none — no candidate fits"
                "none: Pattern choice: none — no candidate fits"
                "`NONE:` Pattern choice: none — no candidate fits"]]
    (let [choice (pattern-use/choice-for (record "x/y" line))]
      (is (= "line" (:source choice)) line)
      (is (= "none" (:choice choice)) line))))

(deftest prompt-label-is-optional-case-insensitive-and-does-not-change-the-line-kind
  (let [use (pattern-use/use-for
             (record "x/y" "**Candidate:** Pattern x/y: adapted — narrower"))
        mismatched (pattern-use/choice-for
                    (record "x/y" "candidate: Pattern choice: none — no fit"))]
    (is (= "line" (:source use)))
    (is (= "adapted" (:outcome use)))
    (is (= "none" (:choice mismatched)))))

(deftest each-outcome-word-and-light-markup-are-accepted
  (doseq [[line outcome] [["Pattern x/y: applied — did it" "applied"]
                          ["Pattern x/y: obvious - same anyway" "obvious"]
                          ["**Pattern `x/y`: rejected** — about another thing" "rejected"]
                          ["Pattern ~x/y: adapted – with a change" "adapted"]]]
    (is (= outcome (:outcome (pattern-use/use-for (record "x/y" line)))) line)))

(deftest a-text-rejection-is-distinct-from-a-situation-misfit
  (let [use (pattern-use/use-for
             (record "x/y" "Pattern x/y: rejected (text) — THEN is stale"))]
    (is (= "line" (:source use)))
    (is (= "rejected" (:outcome use)))
    (is (= "text" (:rejection_kind use)))
    (is (= "THEN is stale" (:text use)))))

(deftest the-last-line-wins-when-a-reply-quotes-the-form-earlier
  (let [use (pattern-use/use-for
             (record "x/y" "Pattern x/y: applied — quoted example\nmore\nPattern x/y: rejected — does not fit"))]
    (is (= "rejected" (:outcome use)))
    (is (= "does not fit" (:text use)))))

(deftest absences-are-typed-not-missing
  (testing "a rejection without a reason is not a rejection (I4)"
    (let [use (pattern-use/use-for (record "x/y" "Pattern x/y: rejected —"))]
      (is (= "no-line" (:source use)))
      (is (= "rejected-without-reason" (:reason use)))
      (is (nil? (:outcome use)))))
  (testing "prose about the pattern is not a use line"
    (is (= "named" (:source (pattern-use/use-for
                             (record "x/y" "I applied the pattern x/y: it worked."))))))
  (testing "the seven free forms of 2026-12-07 are not read as outcomes"
    (doseq [line ["Pattern use: applied x/y" "Pattern (x/y): applied"
                  "Pattern x/y — applied" "Pattern x/y: not applied — no fit"
                  "Pattern x/y: partially applied"]]
      (is (nil? (:outcome (pattern-use/use-for (record "x/y" line)))) line)))
  (testing "no mention at all"
    (is (= "no-line" (:source (pattern-use/use-for (record "x/y" "done."))))))
  (testing "no reply"
    (is (= "no-reply" (:source (pattern-use/use-for (record "x/y" nil))))))
  (testing "a line about a different pattern keeps both ids"
    (let [use (pattern-use/use-for (record "x/y" "Pattern a/b: applied — used that"))]
      (is (= "line-other-pattern" (:source use)))
      (is (= "x/y" (:pattern use)))
      (is (= "a/b" (:line_pattern use)))))
  (testing "a pick whose text was not printed, and no line"
    (is (= "none-shown"
           (:source (pattern-use/use-for
                     (update-in (record "x/y" "done.") [:proposed_patterns 0]
                                dissoc :shown_text))))))
  (testing "a header with no pattern has no use"
    (is (nil? (pattern-use/use-for (assoc (record "x/y" "done.") :proposed_patterns []))))
    (is (nil? (pattern-use/use-for
               (assoc (record "x/y" "done.") :proposed_patterns [{:patterns []}]))))))

(deftest the-listener-writes-on-settled-and-not-when-off
  (let [store (temp-store)
        off (java.io.File/createTempFile "pattern-mining-off" "")]
    (.delete off)
    (turn-store/write-record-id! store "turn-a" (record "x/y" "Pattern x/y: applied — yes"))
    (binding [pattern-use/*off-switch-path* (.getPath off)]
      (pattern-use/handle-event {:store store} {:event :recorded :id "turn-a"})
      (is (nil? (:pattern_use (turn-store/read-record store "turn-a"))))
      (spit off "")
      (pattern-use/handle-event {:store store} {:event :settled :id "turn-a"})
      (is (nil? (:pattern_use (turn-store/read-record store "turn-a"))) "mode off")
      (.delete off)
      (pattern-use/handle-event {:store (fn [] store)} {:event :settled :id "turn-a"})
      (is (= "applied" (:outcome (:pattern_use (turn-store/read-record store "turn-a")))))
      (is (nil? (pattern-use/handle-event {:store store} {:event :settled :id "turn-gone"}))))))

(deftest focus-absent-feedback-is-reconciled-after-the-header-lands
  (let [store (temp-store)
        writes (atom 0)
        row (assoc (record "x/y" "Pattern x/y: adapted — narrower")
                   :pattern_use {:source "line" :pattern "x/y" :outcome "adapted"
                                 :text "narrower"}
                   :pattern_feedback {:pending :focus-header-absent})]
    (turn-store/write-record-id! store "turn-reconcile" row)
    (let [result (pattern-use/reconcile-focus-absent!
                  {:store store
                   :feedback-config {}
                   :feedback-writer (fn [_ turn]
                                      (swap! writes inc)
                                      {:written (str "feedback/" (:id turn))})
                   :maintenance-writer maintenance/consume!
                   :pattern-library "/unused"})
          saved (turn-store/read-record store "turn-reconcile")]
      (is (= {:attempted 1 :written 1 :pending 0 :reasons {}} result))
      (is (= 1 @writes))
      (is (= "feedback/turn-reconcile" (get-in saved [:pattern_feedback :written])))
      (is (= "withheld" (get-in saved [:pattern_maintenance :status]))))))

(deftest shown-text-lands-on-the-render-of-its-job
  (let [store (temp-store)]
    (turn-store/write-record-id!
     store "turn-b" (assoc (record "x/y" nil)
                           :proposed_patterns [{:patterns ["~x/y"] :job_id "j-1"}
                                               {:patterns ["~x/y"] :job_id "j-2"}]))
    (binding [prompt-line/*turn-record-store* store]
      (prompt-line/note-shown-text! "turn-b" "j-1" {:pattern "x/y" :path "x/y.flexiarg" :sha256 "s1"})
      (prompt-line/note-shown-text! "turn-gone" "j-1" {:pattern "x/y" :sha256 "s1"})
      (let [[a b] (:proposed_patterns (turn-store/read-record store "turn-b"))]
        (is (= "s1" (get-in a [:shown_text :sha256])))
        (is (nil? (:shown_text b)))))))

(deftest verdict-identifies-the-choice-without-a-duplicate-line
  (let [base (assoc-in (record "x/one" nil) [:proposed_patterns 0 :shown_candidates]
                       [{:pattern "x/one" :sha256 "one"}
                        {:pattern "x/two" :sha256 "two"}])]
    (testing "an alternate candidate verdict is also its choice"
      (let [r (assoc base :reply_text
                     "Pattern x/two: adapted — used with a narrower scope")]
        (is (= "x/two" (:pattern (pattern-use/choice-for r))))
        (is (= "2026-12-07T00:01:00Z" (:at (pattern-use/choice-for r))))
        (is (= "verdict" (:source (pattern-use/choice-for r))))
        (is (= "x/two" (:pattern (pattern-use/use-for r))))
        (is (= "adapted" (:outcome (pattern-use/use-for r))))))
    (testing "none records preference without manufacturing a use verdict"
      (let [r (assoc base :reply_text "Pattern choice: none — all three are off topic")]
        (is (= "none" (:choice (pattern-use/choice-for r))))
        (is (nil? (pattern-use/use-for r)))))
    (testing "an id outside the cards is a typed invalid choice"
      (let [r (assoc base :reply_text "Pattern x/other: applied — tempting but unoffered")]
        (is (= "not-candidate" (:source (pattern-use/choice-for r))))))))

(deftest legacy-two-line-positive-choice-remains-readable
  (let [r (assoc-in (record "x/one"
                            (str "Pattern choice: x/two — title fits\n"
                                 "Pattern x/two: applied — used it"))
                    [:proposed_patterns 0 :shown_candidates]
                    [{:pattern "x/one"} {:pattern "x/two"}])]
    (is (= "line" (:source (pattern-use/choice-for r))))
    (is (= "x/two" (:pattern (pattern-use/use-for r))))))

(defn- temp-library []
  (let [dir (str (java.nio.file.Files/createTempDirectory
                  "pattern-library-" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (io/make-parents (io/file dir "process-coherence/status-refresh-before-work.flexiarg"))
    (spit (io/file dir "process-coherence/status-refresh-before-work.flexiarg")
          "@arg status-refresh-before-work\n")
    (io/file dir)))

(deftest the-redirect-mark-splits-off-the-line-text
  (let [library (temp-library)]
    (binding [pattern-use/*pattern-library* (.getPath library)]
      (testing "Joe's five examples"
        (is (= {:pattern "apparatus/fix-order-with-behaviour-spec"
                :outcome "rejected"
                :text "the turn asks where the mission stands"
                :redirect {:raw "process-coherence/status-refresh-before-work"
                           :ids ["process-coherence/status-refresh-before-work"]
                           :missing []}}
               (pattern-use/parse-line
                "Pattern apparatus/fix-order-with-behaviour-spec: rejected — the turn asks where the mission stands 🈘 process-coherence/status-refresh-before-work")))
        (is (= {:pattern "apparatus/fix-order-with-behaviour-spec"
                :outcome "rejected"
                :text "turn asks for status"
                :redirect {:raw "a status-update pattern, like a morning brief"
                           :ids [] :missing []}}
               (pattern-use/parse-line
                "Pattern apparatus/fix-order-with-behaviour-spec: rejected — turn asks for status 🈘 a status-update pattern, like a morning brief")))
        (is (= {:choice "none" :pattern nil
                :text "no candidate is about status"
                :redirect {:raw "process-coherence/status-refresh-before-work"
                           :ids ["process-coherence/status-refresh-before-work"]
                           :missing []}}
               (pattern-use/parse-choice-line
                "Pattern choice: none — no candidate is about status 🈘 process-coherence/status-refresh-before-work")))
        (is (= {:choice "none" :pattern nil
                :text "nothing fits"
                :redirect {:raw "none" :ids [] :missing [] :none true}}
               (pattern-use/parse-choice-line
                "Pattern choice: none — nothing fits 🈘 none")))
        (is (= {:pattern "foo/bar" :outcome "applied" :text "did it"}
               (pattern-use/parse-line "Pattern foo/bar: applied — did it"))
            "no mark: the record is unchanged"))
      (testing "the mark is parsed the same way on an applied line"
        (is (= {:pattern "foo/bar" :outcome "applied" :text "did it"
                :redirect {:raw "process-coherence/status-refresh-before-work"
                           :ids ["process-coherence/status-refresh-before-work"]
                           :missing []}}
               (pattern-use/parse-line
                "Pattern foo/bar: applied — did it 🈘 process-coherence/status-refresh-before-work"))))
      (testing "an id-shaped target whose file is missing is a red link"
        (is (= {:raw "library-coherence/no-such-pattern"
                :ids [] :missing ["library-coherence/no-such-pattern"]}
               (:redirect (pattern-use/parse-line
                           "Pattern foo/bar: rejected — off 🈘 library-coherence/no-such-pattern")))))
      (testing "ids and red links may mix with plain words"
        (is (= {:raw "something like process-coherence/status-refresh-before-work or library-coherence/no-such-pattern"
                :ids ["process-coherence/status-refresh-before-work"]
                :missing ["library-coherence/no-such-pattern"]}
               (:redirect (pattern-use/parse-line
                           "Pattern foo/bar: rejected — off 🈘 something like process-coherence/status-refresh-before-work or library-coherence/no-such-pattern"))))))))

(deftest the-redirect-rides-onto-the-stored-record
  (let [store (temp-store)
        library (temp-library)
        reply (str "Pattern apparatus/fix-order-with-behaviour-spec: rejected — "
                   "the turn asks where the mission stands 🈘 "
                   "process-coherence/status-refresh-before-work")]
    (turn-store/write-record-id!
     store "turn-redirect"
     (assoc-in (record "apparatus/fix-order-with-behaviour-spec" reply)
               [:proposed_patterns 0 :shown_candidates]
               [{:pattern "apparatus/fix-order-with-behaviour-spec" :sha256 "a"}]))
    (binding [pattern-use/*pattern-library* (.getPath library)]
      (pattern-use/settle! store "turn-redirect"))
    (let [saved (turn-store/read-record store "turn-redirect")]
      (is (= {:raw "process-coherence/status-refresh-before-work"
              :ids ["process-coherence/status-refresh-before-work"]
              :missing []}
             (get-in saved [:pattern_use :redirect])))
      (is (= "the turn asks where the mission stands"
             (get-in saved [:pattern_use :text])))
      (is (= (get-in saved [:pattern_use :redirect])
             (get-in saved [:pattern_choice :redirect]))
          "the choice observation carries the same redirect"))))

(deftest the-prompt-block-mentions-the-mark-once
  (let [block (try (require 'futon3c.transport.http)
                   (let [f @(ns-resolve 'futon3c.transport.http
                                        'pattern-choice-block)]
                     (f [{:pattern "x/y" :title "t" :conclusion "c"}]))
                   (catch Throwable t
                     (throw (ex-info "http block unavailable"
                                     {:cause (.getMessage t)}))))]
    (is (= 1 (count (re-seq #"🈘" (str block)))))))

(deftest xiang-marks-are-outcome-synonyms
  (testing "each mark gives the canonical word plus :mark"
    (is (= {:pattern "a/b" :outcome "rejected" :mark "🈚"
            :text "turn asks for status"
            :redirect {:raw "process-coherence/status-refresh-before-work"
                       :ids [] :missing ["process-coherence/status-refresh-before-work"]}}
           (binding [pattern-use/*pattern-library* "/nonexistent-library"]
             (pattern-use/parse-line
              "Pattern a/b: 🈚 — turn asks for status 🈘 process-coherence/status-refresh-before-work"))))
    (is (= {:pattern "a/b" :outcome "applied" :mark "㊣" :text "followed its THEN"}
           (pattern-use/parse-line "Pattern a/b: ㊣ — followed its THEN")))
    (is (= {:pattern "a/b" :outcome "adapted" :adapt_kind "extend" :mark "🈕"
            :text "used it on a case it does not name"}
           (pattern-use/parse-line "Pattern a/b: 🈕 — used it on a case it does not name")))
    (is (= {:pattern "a/b" :outcome "adapted" :adapt_kind "qualify" :mark "㊟"
            :text "used it with a limit"}
           (pattern-use/parse-line "Pattern a/b: ㊟ — used it with a limit")))
    (is (= {:pattern "a/b" :outcome "rejected" :rejection_kind "text" :mark "㊩"
            :text "its THEN names a file that no longer exists"}
           (pattern-use/parse-line "Pattern a/b: ㊩ — its THEN names a file that no longer exists")))
    (is (= {:pattern "a/b" :outcome "obvious" :mark "🈰" :text "would have done it anyway"}
           (pattern-use/parse-line "Pattern a/b: 🈰 — would have done it anyway"))))
  (testing "a mark line yields the same downstream values as its word line"
    (is (= (dissoc (pattern-use/parse-line "Pattern a/b: ㊣ — followed its THEN") :mark)
           (pattern-use/parse-line "Pattern a/b: applied — followed its THEN")))
    (is (= (dissoc (pattern-use/parse-line "Pattern a/b: ㊩ — wording") :mark)
           (pattern-use/parse-line "Pattern a/b: rejected (text) — wording")))
    (is (= (dissoc (pattern-use/parse-line "Pattern a/b: 🈰 — anyway") :mark)
           (pattern-use/parse-line "Pattern a/b: obvious — anyway"))))
  (testing "word lines get no :mark key"
    (is (not (contains? (pattern-use/parse-line "Pattern a/b: applied — words still work")
                        :mark)))))

(deftest the-choice-line-marks-none-and-request
  (is (= {:choice "none" :pattern nil :request true :mark "㊡"
          :text "nothing offered is about bug triage"
          :redirect {:raw "a bug-triage pattern" :ids [] :missing []}}
         (pattern-use/parse-choice-line
          "Pattern choice: ㊡ — nothing offered is about bug triage 🈘 a bug-triage pattern")))
  (is (= {:choice "none" :pattern nil :mark "🈚"
          :text "mechanical turn, no pattern needed"}
         (pattern-use/parse-choice-line
          "Pattern choice: 🈚 — mechanical turn, no pattern needed")))
  (is (= {:choice "none" :pattern nil :text "all three are off topic"}
         (pattern-use/parse-choice-line
          "Pattern choice: none — all three are off topic"))
      "word none: no :mark, no :request"))

(deftest marks-land-on-the-stored-record
  (let [store (temp-store)]
    (turn-store/write-record-id!
     store "turn-mark-extend"
     (assoc-in (record "x/y" "Pattern x/y: 🈕 — used it on a case it does not name")
               [:proposed_patterns 0 :shown_candidates]
               [{:pattern "x/y" :sha256 "a"}]))
    (turn-store/write-record-id!
     store "turn-mark-request"
     (assoc-in (record "x/y" "Pattern choice: ㊡ — nothing offered is about bug triage")
               [:proposed_patterns 0 :shown_candidates]
               [{:pattern "x/y" :sha256 "a"}]))
    (pattern-use/settle! store "turn-mark-extend")
    (pattern-use/settle! store "turn-mark-request")
    (let [extended (:pattern_use (turn-store/read-record store "turn-mark-extend"))
          choice (:pattern_choice (turn-store/read-record store "turn-mark-extend"))
          request (:pattern_choice (turn-store/read-record store "turn-mark-request"))]
      (is (= "adapted" (:outcome extended)))
      (is (= "extend" (:adapt_kind extended)))
      (is (= "🈕" (:mark extended)))
      (is (= "🈕" (:mark choice)) "the choice observation carries the mark too")
      (is (= {:choice "none" :request true :mark "㊡"}
             (select-keys request [:choice :request :mark]))))))

(deftest the-prompt-block-lists-the-marks
  (require 'futon3c.transport.http)
  (let [f @(ns-resolve 'futon3c.transport.http 'pattern-choice-block)
        block (f [{:pattern "x/y" :title "t" :conclusion "c"}])]
    (doseq [m ["㊣" "🈕" "㊟" "🈚" "㊩" "🈰" "㊡"]]
      (is (str/includes? block m) (str "missing " m)))))

(deftest trailing-request-mark-is-a-request-not-a-redirect
  (testing "🈘 takes an id; words for a wanted pattern go after ㊡ (Joe, 2027-01-02)"
    (is (= {:pattern "a/b" :outcome "rejected" :mark "🈚"
            :text "the turn provisions a sub-agent"
            :redirect {:raw "a pattern for a provisioned sub-agent"
                       :ids [] :missing [] :request true}}
           (pattern-use/parse-line "Pattern a/b: 🈚 — the turn provisions a sub-agent ㊡ a pattern for a provisioned sub-agent")))
    (is (= "x" (:text (pattern-use/parse-line "Pattern a/b: rejected — x"))))
    (is (nil? (:redirect (pattern-use/parse-line "Pattern a/b: rejected — x"))))))
