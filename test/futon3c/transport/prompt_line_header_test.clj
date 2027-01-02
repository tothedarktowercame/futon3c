(ns futon3c.transport.prompt-line-header-test
  (:require [cheshire.core]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [futon3c.agency.prompt-line :as prompt-line]
            [futon3c.agency.registry]
            [futon3c.agency.turn-notice :as turn-notice]
            [futon3c.circus.librarian]
            [futon3c.transport.http :as http]
            [futon3c.xiang.turn-store :as turn-store]))

(def observed-at "2026-09-27T23:40:51Z")

(defn- segment [extra]
  (merge {:segment/id :pattern
          :segment/provider "test/pattern"
          :segment/observed-at observed-at
          :segment/basis {:evidence-ref "e-pattern" :scope {}}}
         extra))

(use-fixtures :each (fn [f]
                      (prompt-line/reset-registry!)
                      (turn-notice/reset-state!)
                      (f)))

(deftest current-turn-header-renders-pattern-fact-before-reply-contract
  (prompt-line/register-provider!
   {:segment/id :pattern :provider "test/pattern" :budget-ms 100
    :fn (fn [_]
          (segment {:segment/value "~peripherals/hot-reload-as-default-fix-path"
                    :segment/header
                    "retrieved peripherals/hot-reload-as-default-fix-path 0.4426; also a, b"}))})
  (let [header (with-redefs-fn
                 {#'futon3c.transport.http/reply-auto-routes? (constantly true)}
                 #(#'http/wrap-surface-header
                   "body" "emacs-repl" "joe" "codex-5"
                   {:bell-id "job-1"} "session-1"))
        prompt-line-text
        "Prompt: pattern ~peripherals/hot-reload-as-default-fix-path (retrieved, score 0.4426; also a, b)\n"]
    (is (str/includes? header prompt-line-text))
    (is (< (.indexOf header prompt-line-text)
           (.indexOf header "Reply delivery:")))))

(deftest no-segments-preserves-header-byte-for-byte
  (let [before (#'http/wrap-surface-header
                "body" "emacs-repl" "joe" "codex-5" nil)
        after (#'http/wrap-surface-header
               "body" "emacs-repl" "joe" "codex-5" nil "session-1")]
    (is (= before after))))

(deftest failed-providers-never-fail-or-annotate-the-turn
  (doseq [[provider f budget]
          [["test/throw" (fn [_] (throw (ex-info "boom" {}))) 100]
           ["test/slow" (fn [_] (Thread/sleep 2000)) 20]]]
    (prompt-line/reset-registry!)
    (prompt-line/register-provider!
     {:segment/id :pattern :provider provider :budget-ms budget :fn f})
    (let [started (System/nanoTime)
          header (#'http/wrap-surface-header
                  "body" "emacs-repl" "joe" "codex-5" nil "session-1")
          elapsed-ms (/ (- (System/nanoTime) started) 1000000.0)]
      (is (not (str/includes? header "Prompt:")))
      (is (str/ends-with? header "---\n\nbody"))
      (is (< elapsed-ms 250.0)))))

(deftest analysis-seats-get-no-prompt-line
  (prompt-line/register-provider!
   {:segment/id :pattern :provider "test/pattern" :budget-ms 100
    :fn (fn [_] (segment {:segment/value "~x/y"
                          :segment/header "retrieved x/y 0.5"}))})
  (doseq [seat ["象" "象-sonnet" "象-kimi"]]
    (is (not (str/includes? (#'http/wrap-surface-header
                             "body" "bell" "turn-capture" seat nil "s1")
                            "Prompt:"))
        seat))
  (is (str/includes? (#'http/wrap-surface-header
                      "body" "emacs-repl" "joe" "claude-17" nil "s1")
                     "Prompt: pattern ~x/y"))
  (is (not (prompt-line/analysis-seat? "claude-象"))))

(deftest exact-seat-notice-appears-in-one-header-only
  (turn-notice/publish! {:agent "codex-5" :session "s1" :notice-id "n1"
                         :kind "unresolved"})
  (let [first-header (#'http/wrap-surface-header
                      "body" "bell" "joe" "codex-5" nil "s1")
        second-header (#'http/wrap-surface-header
                       "body" "bell" "joe" "codex-5" nil "s1")]
    (is (str/includes? first-header "withdraw inferred: unresolved (no target)\n"))
    (is (not (str/includes? second-header "withdraw inferred:"))))
  (is (nil? (turn-notice/take! "codex-5" "other"))))

(deftest prompt-render-does-not-consume-a-turn-notice
  (turn-notice/publish! {:agent "codex-5" :session "s1" :notice-id "n1"
                         :kind "no-grant"})
  (prompt-line/render! {:agent-id "codex-5" :session-id "s1" :surface :http})
  (is (= "withdraw inferred: off (no grant)"
         (:notice/text (turn-notice/take! "codex-5" "s1")))))

;; --- The retrieved pattern's text rides under the Prompt: line (2026-12-07) ----

(defn- temp-library
  "A library dir holding FILES, a map of relative path -> content."
  [files]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "prompt-line-lib" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (doseq [[path content] files]
      (let [f (java.io.File. dir path)]
        (.mkdirs (.getParentFile f))
        (spit f content)))
    dir))

(def seats-flexiarg
  (str "@flexiarg task-selection/spend-what-the-seats-have\n"
       "@title Spend What The Seats Have\n"
       "! conclusion: What can be selected depends on which agents have usage now.\n"
       "\n"
       "  + context: Work is carried out by agent seats.\n"
       "\n"
       "  + IF:\n"
       "    A candidate's natural author has no usage,\n"
       "    or a seat is contended.\n"
       "\n"
       "  + HOWEVER:\n"
       "    The plan names an author.\n"
       "\n"
       "  + THEN:\n"
       "    Read current usage before selecting.\n"
       "\n"
       "  + BECAUSE:\n"
       "    A task selected for a seat that cannot run it is queued to fail.\n"))

(defn- header-for [library pattern-id]
  (prompt-line/register-provider!
   {:segment/id :pattern :provider "test/pattern" :budget-ms 100
    :fn (fn [_] (segment {:segment/value (str "~" pattern-id)
                          :segment/header (str "retrieved " pattern-id " 0.3451; also a, b")}))})
  (binding [http/*pattern-library-dir* library]
    (with-redefs-fn
      {#'futon3c.transport.http/reply-auto-routes? (constantly true)}
      #(#'http/wrap-surface-header "body" "emacs-repl" "joe" "codex-5"
                                   {:bell-id "job-1"} "session-1"))))

(deftest retrieved-pattern-text-follows-the-prompt-line
  (let [library (temp-library {"task-selection/spend-what-the-seats-have.flexiarg"
                               seats-flexiarg})
        header (header-for library "task-selection/spend-what-the-seats-have")
        prompt "Prompt: pattern ~task-selection/spend-what-the-seats-have (retrieved, score 0.3451; also a, b)\n"
        block (str "Pattern ~task-selection/spend-what-the-seats-have"
                   " (futon3/library/task-selection/spend-what-the-seats-have.flexiarg):\n"
                   "  conclusion: What can be selected depends on which agents have usage now.\n"
                   "  IF: A candidate's natural author has no usage, or a seat is contended.\n"
                   "  THEN: Read current usage before selecting.\n"
                   "Pattern use: read the primary pattern above before acting;")]
    ;; the Prompt: line is byte-identical, so its existing readers still match
    (is (str/includes? header prompt))
    (is (str/includes? header (str prompt block)))
    ;; parts not asked for stay out, and a part stops at the next label
    (is (not (str/includes? header "The plan names an author")))
    (is (not (str/includes? header "queued to fail")))
    (is (str/includes? header "wrong or stale, write rejected (text)"))
    (is (< (.indexOf header "Pattern use:") (.indexOf header "Reply delivery:")))))

(deftest no-pattern-text-means-no-instruction-to-read-it
  ;; The bad cases: an id with no file, a file with neither conclusion nor THEN,
  ;; and an id that would leave the library. Each must leave the header exactly
  ;; as it was before the block existed -- never "read the pattern above" with
  ;; nothing above.
  (let [library (temp-library {"x/empty.flexiarg" "@flexiarg x/empty\n  + IF:\n    only an if.\n"
                               "x/real.flexiarg" seats-flexiarg})
        outside (java.io.File. (.getParentFile library) "outside.flexiarg")]
    (spit outside seats-flexiarg)
    (doseq [id ["x/missing" "x/empty" "x/../../outside" "../outside"]]
      (let [header (header-for library id)]
        (is (str/includes? header (str "Prompt: pattern ~" id " (retrieved")) id)
        (is (not (str/includes? header "Pattern use:")) id)
        (is (not (str/includes? header "conclusion:")) id)))
    ;; control: the same library does produce the block for a real id
    (is (str/includes? (header-for library "x/real") "Pattern use:"))))

(deftest long-pattern-part-is-cut-and-says-so
  (let [long-then (str/join " " (repeat 300 "word"))
        library (temp-library {"x/long.flexiarg"
                               (str "! conclusion: short.\n  + THEN:\n    " long-then "\n")})
        header (header-for library "x/long")]
    (is (str/includes? header "  conclusion: short.\n"))
    (is (str/includes? header " [cut; read the file]\n"))
    (is (< (count header) 2500))))

(deftest pattern-in-a-multiarg-file-with-lowercase-labels-is-found
  ;; The live miss of 2026-12-07: fulab/pattern-propose was retrieved, has no
  ;; .flexiarg of its own, and writes its labels in lower case.
  (let [library (temp-library
                 {"fulab/fulab-patterns.multiarg"
                  (str "@multiarg fulab\n\n"
                       "@arg fulab/clock-in\n"
                       "! conclusion: Clock in first.\n"
                       "  + then: Start the clock.\n\n"
                       "@arg fulab/pattern-propose\n"
                       "@title Agent Pattern Proposal\n"
                       "! conclusion: Expand the pattern library based on implementation evidence.\n"
                       "  + if: You want the library to evolve from practice.\n"
                       "  + however: Agents cannot add patterns unilaterally.\n"
                       "  + then: The agent records a pattern-proposal draft.\n"
                       "  + because: This closes the loop.\n\n"
                       "@arg fulab/after\n"
                       "! conclusion: Something else.\n")})
        header (header-for library "fulab/pattern-propose")]
    (is (str/includes?
         header
         (str "Pattern ~fulab/pattern-propose"
              " (futon3/library/fulab/fulab-patterns.multiarg, @arg fulab/pattern-propose):\n"
              "  conclusion: Expand the pattern library based on implementation evidence.\n"
              "  IF: You want the library to evolve from practice.\n"
              "  THEN: The agent records a pattern-proposal draft.\n"
              "Pattern use:")))
    ;; neighbours in the same file stay out
    (is (not (str/includes? header "Clock in first")))
    (is (not (str/includes? header "Something else")))
    ;; an id the multiarg does not hold still yields nothing
    (is (not (str/includes? (header-for library "fulab/absent") "Pattern use:")))))

(deftest pattern-id-in-chinese-is-found
  ;; 象/言即行 and 32 others were refused by an ASCII-only id check (2026-12-07).
  (let [library (temp-library {"象/言即行.flexiarg"
                               "! conclusion: 言即行。\n  + THEN:\n    Record the act.\n"})]
    (is (str/includes? (header-for library "象/言即行")
                       "  conclusion: 言即行。\n  THEN: Record the act.\nPattern use:"))))

(deftest lu-quote-is-shown-with-the-pattern-text
  (let [library (temp-library {"x/real.flexiarg" seats-flexiarg})]
    (prompt-line/register-provider!
     {:segment/id :pattern :provider "test/pattern" :budget-ms 100
      :fn (fn [_] (segment {:segment/value "~x/real"
                            :segment/quote "working in the\n  background when I type"
                            :segment/header "驴 on the previous round: x/real; also a"}))})
    (let [header (binding [http/*pattern-library-dir* library]
                   (#'http/wrap-surface-header "body" "emacs-repl" "joe" "codex-5" nil "s1"))]
      (is (str/includes?
           header
           (str "Prompt: pattern ~x/real (驴 on the previous round: x/real; also a)\n"
                "Pattern ~x/real (futon3/library/x/real.flexiarg):\n"
                "  picked for the operator's words: \"working in the background when I type\"\n"
                "  conclusion: "))))))

(deftest then-with-sub-sections-lists-them-and-stops-at-the-next-part
  ;; futon-theory/symbolic-individuation, 2026-12-07: the THEN sentence pointed
  ;; to "substructure below" and the header showed nothing of it.
  (let [library (temp-library
                 {"x/sub.flexiarg"
                  (str "! conclusion: Decompose along the structure already there.\n"
                       "  + IF:\n    Complexity exceeds holding capacity.\n"
                       "  + THEN: Operate an explicit move (see substructure below).\n"
                       "    + HOLDING-CAPACITY:\n      A hundred lines of body.\n"
                       "    + THE-FUTONIC-VIEW:\n      More body.\n"
                       "    + EVIDENCE:\n      - a file\n"
                       "  + BECAUSE:\n    Not shown.\n")})
        header (header-for library "x/sub")]
    (is (str/includes?
         header
         (str "  THEN: Operate an explicit move (see substructure below)."
              " [sub-sections, read the file: HOLDING-CAPACITY, THE-FUTONIC-VIEW]\n"
              "Pattern use:")))
    (is (not (str/includes? header "A hundred lines of body")))
    (is (not (str/includes? header "Not shown")))))

(deftest conclusion-equal-to-then-is-printed-once-in-the-full-pattern
  (let [same "verify that vitality signals flow into telemetry"
        library (temp-library
                 {"x/same.flexiarg"
                  (str "! conclusion: \n  " same "\n\n"
                       "  + IF:\n    FUTON0 claims dependable indicators\n"
                       "  + THEN:\n    " same "\n")
                  "x/differ.flexiarg"
                  "! conclusion: one thing\n  + THEN:\n    another thing\n"})
        header (header-for library "x/same")]
    ;; It also occurs once in the compact candidate card.
    (is (= 2 (count (re-seq (re-pattern same) header))))
    (is (str/includes? header (str "  IF: FUTON0 claims dependable indicators\n  THEN: " same "\n")))
    (is (not (str/includes? header "conclusion:")))
    ;; control: different sentences are both printed
    (is (str/includes? (header-for library "x/differ")
                       "  conclusion: one thing\n  THEN: another thing\n"))))

(deftest the-use-line-is-asked-for-in-one-fixed-form
  (let [library (temp-library {"x/real.flexiarg" seats-flexiarg})
        header (header-for library "x/real")]
    (is (str/includes?
         header
         (str "End your reply with exactly one fixed-form line.\n"
              "If you chose a candidate, the line is:\n"
              "  Pattern <chosen-id>: <outcome> — <what it changed, or why you rejected it>,"
              " where <outcome> is ㊣ applied, 🈕 adapted (extended), ㊟ adapted (qualified),"
              " 🈚 rejected, ㊩ rejected (text), or 🈰 obvious (the words also parse)\n"
              "If no candidate fits, the line is:\n"
              "  Pattern choice: <㊡ none fits, please source one | 🈚 none fits, none"
              " needed> — <why no candidate fits>\n")))
    (is (not (str/includes? header "Pattern choice: <candidate-id>")))))

(deftest three-ranked-cards-and-none-are-presented
  (let [library (temp-library
                 {"x/one.flexiarg" "@title First\n! conclusion: First conclusion.\n  + THEN: One.\n"
                  "x/two.flexiarg" "@title Second\n! conclusion: Second conclusion.\n  + THEN: Two.\n"
                  "x/three.flexiarg" "@title Third\n! conclusion: Third conclusion.\n  + THEN: Three.\n"})]
    (prompt-line/register-provider!
     {:segment/id :pattern :provider "test/pattern" :budget-ms 100
      :fn (fn [_] (segment {:segment/value "~x/one"
                            :segment/ranked [{:id "x/one" :rank 1}
                                             {:id "x/two" :rank 2}
                                             {:id "x/three" :rank 3}]
                            :segment/header "retrieved x/one"}))})
    (let [header (binding [http/*pattern-library-dir* library]
                   (#'http/wrap-surface-header
                    "body" "emacs-repl" "joe" "codex-5" nil "session-1"))]
      (is (str/includes? header "1. x/one — First — First conclusion."))
      (is (str/includes? header "2. x/two — Second — Second conclusion."))
      (is (str/includes? header "3. x/three — Third — Third conclusion."))
      (is (str/includes? header "none — no candidate fits this turn")))))

;; --- I5: the pick records which text was printed (2026-12-07) -------------------

(deftest the-shown-text-sha-is-recorded-on-the-pick-and-follows-the-file
  (let [library (temp-library {"x/real.flexiarg" seats-flexiarg})
        store (turn-store/store
               (str (java.nio.file.Files/createTempDirectory
                     "shown-text-" (make-array java.nio.file.attribute.FileAttribute 0))))
        render (fn [id]
                 (turn-store/write-record-id!
                  store id {:origin "operator" :agent_id "claude-17" :session_id "session-1"
                            :turn_id id :created_at "2026-12-07T00:00:00Z" :source_text "t"})
                 (prompt-line/register-provider!
                  {:segment/id :pattern :provider "test/pattern" :budget-ms 100
                   :fn (fn [_] (segment {:segment/value "~x/real"
                                         :segment/header "retrieved x/real 0.3451"}))})
                 (binding [http/*pattern-library-dir* library
                           prompt-line/*turn-record-store* store]
                   (#'http/prompt-facts-line "claude-17" "session-1" "emacs-repl"
                                             {:turn-record-id id :job-id "j-1"}))
                 (:shown_text (peek (:proposed_patterns (turn-store/read-record store id)))))
        first-shown (render "turn-sha-1")]
    (is (= "x/real" (:pattern first-shown)))
    (is (= "x/real.flexiarg" (:path first-shown)))
    (is (re-matches #"[0-9a-f]{64}" (:sha256 first-shown)))
    (spit (java.io.File. library "x/real.flexiarg")
          (str/replace seats-flexiarg "Read current usage" "Read usage"))
    (is (not= (:sha256 first-shown) (:sha256 (render "turn-sha-2")))
        "an edited pattern file gives a different sha")))

;; --- E1: no pattern in the header of a turn without an operator side --------
;; (M-pattern-donkey, I8; Joe 2026-12-08: a turn without an operator side
;; "shouldn't have a pattern retrieved to model it".)

(defn- memory-segment []
  {:segment/id :memory
   :segment/provider "test/memory"
   :segment/observed-at observed-at
   :segment/basis {:evidence-ref "e-memory" :scope {}}
   :segment/header "~proj/some-memory (why it matters)"})

(defn- register-pattern-and-memory! []
  (prompt-line/register-provider!
   {:segment/id :pattern :provider "test/pattern" :budget-ms 100
    :fn (fn [_] (segment {:segment/value "~x/real"
                          :segment/header "retrieved x/real 0.3451"}))})
  (prompt-line/register-provider!
   {:segment/id :memory :provider "test/memory" :budget-ms 100
    :fn (fn [_] (memory-segment))}))

(deftest non-operator-turns-carry-no-pattern-fact-or-block
  (let [library (temp-library {"x/real.flexiarg" seats-flexiarg})]
    (register-pattern-and-memory!)
    (binding [http/*pattern-library-dir* library]
      (doseq [[label surface caller]
              [["bell from a registered agent" "bell" "claude-17"]
               ["park-resume turn" "emacs-repl" "parked-resume"]
               ["work-order nudge" "emacs-repl" "work-orders"]]]
        (let [header (with-redefs-fn
                       {#'futon3c.agency.registry/get-agent
                        (fn [id] (when (= "claude-17" id) {:agent/id "claude-17"}))}
                       #(#'http/wrap-surface-header
                         "body" surface caller "codex-5" nil "session-1"))]
          (is (not (str/includes? header "pattern ~x/real")) label)
          (is (not (str/includes? header "Pattern ~")) label)
          (is (not (str/includes? header "Pattern use:")) label)
          ;; other segments are unaffected
          (is (str/includes? header "memory ~proj/some-memory (why it matters)")
              label))))))

(deftest operator-turn-still-carries-the-pattern-fact-and-block
  (let [library (temp-library {"x/real.flexiarg" seats-flexiarg})]
    (register-pattern-and-memory!)
    (binding [http/*pattern-library-dir* library]
      (let [header (#'http/wrap-surface-header
                    "body" "emacs-repl" "joe" "codex-5" nil "session-1")]
        (is (str/includes? header
                           "Prompt: pattern ~x/real (retrieved, score 0.3451)"))
        (is (str/includes? header "Pattern ~x/real"))
        (is (str/includes? header "Pattern use:"))
        (is (str/includes? header "memory ~proj/some-memory (why it matters)"))))))

(deftest operator-origin-is-byte-identical-to-the-pre-e1-call
  ;; Direct callers of prompt-facts-line that pass no :origin keep today's
  ;; behaviour; an explicit "operator" origin must not change a byte.
  (let [library (temp-library {"x/real.flexiarg" seats-flexiarg})]
    (register-pattern-and-memory!)
    (binding [http/*pattern-library-dir* library]
      (is (= (#'http/prompt-facts-line "codex-5" "session-1" "emacs-repl" nil)
             (#'http/prompt-facts-line "codex-5" "session-1" "emacs-repl"
                                       {:origin "operator"}))))))

;; --- R4b-3b: the asker sees the librarian's answer once ----------------------

(deftest librarian-answer-appears-once-in-the-askers-header
  (prompt-line/register-provider!
   {:segment/id :pattern :provider "test/pattern" :budget-ms 100
    :fn (fn [_] (segment {:segment/value "~x/one"
                          :segment/header "retrieved x/one"}))})
  (let [dir (java.nio.file.Files/createTempDirectory
             "librarian-shown" (make-array java.nio.file.attribute.FileAttribute 0))
        answers (str (.resolve dir "answers.jsonl"))
        shown (str (.resolve dir "answers-shown.jsonl"))]
    (spit answers
          (str (cheshire.core/generate-string
                {"id" "claude-17-turn-3-pattern" "asker" "claude-17"
                 "at" "2027-01-02T18:00"
                 "answer" {"kind" "none"
                          "suggested" "delegation/allowance-bounded-sub-agent"}})
               "\n"))
    (binding [futon3c.circus.librarian/answers-path answers
              futon3c.circus.librarian/answers-shown-path shown]
      (let [render (fn [turn-id]
                     (#'http/prompt-facts-and-answers "claude-17" "session-1"
                                                      "emacs-repl"
                                               {:turn-record-id turn-id}))]
        (testing "the first header carries the answer, after the pattern block"
          (let [h (render "turn-hdr-1")]
            (is (str/includes? h "㊡ answered (蜴, request claude-17-turn-3-pattern): no pattern exists; suggested name delegation/allowance-bounded-sub-agent (a red link)"))))
        (testing "the next header does not"
          (is (not (str/includes? (render "turn-hdr-2") "㊡ answered")))))
      (testing "another agent's header never shows it"
        (is (not (str/includes?
                  (#'http/prompt-facts-and-answers "codex-5" "session-1" "emacs-repl"
                                            {:turn-record-id "turn-hdr-4"})
                  "㊡ answered")))))))

(deftest no-unseen-answers-leaves-the-header-byte-identical
  (prompt-line/register-provider!
   {:segment/id :pattern :provider "test/pattern" :budget-ms 100
    :fn (fn [_] (segment {:segment/value "~x/one"
                          :segment/header "retrieved x/one"}))})
  (let [dir (java.nio.file.Files/createTempDirectory
             "librarian-none" (make-array java.nio.file.attribute.FileAttribute 0))
        missing (str (.resolve dir "no-answers.jsonl"))
        missing-shown (str (.resolve dir "no-shown.jsonl"))]
    (is (= (binding [futon3c.circus.librarian/answers-path missing
                     futon3c.circus.librarian/answers-shown-path missing-shown]
             (#'http/prompt-facts-and-answers "claude-17" "session-1" "emacs-repl"
                                       {:turn-record-id "turn-n1"}))
           (#'http/prompt-facts-and-answers "claude-17" "session-1" "emacs-repl"
                                     {:turn-record-id "turn-n2"}))
        "missing answer files: same bytes as the unwired call")))

(deftest librarian-answer-shows-on-a-bell-turn-with-no-other-facts
  ;; Live 2027-01-02: claude-67's next turn was a bell (origin agent), whose
  ;; only segment (:pattern) is removed, so prompt-facts-line returned nil and
  ;; the answer never showed. The answer must ride any turn of the asker.
  (prompt-line/register-provider!
   {:segment/id :pattern :provider "test/pattern" :budget-ms 100
    :fn (fn [_] (segment {:segment/value "~x/one"
                          :segment/header "retrieved x/one"}))})
  (let [dir (java.nio.file.Files/createTempDirectory
             "librarian-bell" (make-array java.nio.file.attribute.FileAttribute 0))
        answers (str (.resolve dir "answers.jsonl"))
        shown (str (.resolve dir "answers-shown.jsonl"))]
    (spit answers
          (str (cheshire.core/generate-string
                {"id" "claude-17-turn-9-pattern" "asker" "claude-17"
                 "at" "2027-01-02T18:00"
                 "answer" {"kind" "existing" "pattern" "x/one"}})
               "\n"))
    (binding [futon3c.circus.librarian/answers-path answers
              futon3c.circus.librarian/answers-shown-path shown]
      (is (nil? (#'http/prompt-facts-line "claude-17" "session-1" "bell"
                                          {:turn-record-id "turn-b1" :origin "agent"}))
          "precondition: a bell turn has no facts line")
      (is (= "㊡ answered (蜴, request claude-17-turn-9-pattern): x/one fits\n"
             (#'http/prompt-facts-and-answers "claude-17" "session-1" "bell"
                                              {:turn-record-id "turn-b1" :origin "agent"})))
      (is (nil? (#'http/prompt-facts-and-answers "claude-17" "session-1" "bell"
                                                 {:turn-record-id "turn-b2" :origin "agent"}))
          "shown once"))))

