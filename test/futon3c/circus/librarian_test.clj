(ns futon3c.circus.librarian-test
  "蜴 as reference librarian (R4b-3): open ㊡ pattern requests get one
  recorded answer; refusals and never-reask invariants."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [futon3c.circus.activity :as activity]
            [futon3c.circus.librarian :as librarian])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:dynamic *root* nil)

(defn- tmp-dir []
  (str (Files/createTempDirectory "librarian-test" (make-array FileAttribute 0))))

(defn- delete-recursive! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-recursive! c)))
  (io/delete-file f true))

(defn fixture [f]
  (activity/reset-activity!)
  (let [d (tmp-dir)]
    (binding [*root* d]
      (try (f)
           (finally (delete-recursive! (io/file d)))))))

(use-fixtures :each fixture)

;; ------------------------------------------------------------- fixtures

(defn- write-pattern! [id conclusion]
  (let [f (io/file *root* (str "library/" id ".flexiarg"))]
    (.mkdirs (.getParentFile f))
    (spit f (str "@flexiarg " id "\n@title " id " title\n\n! conclusion: "
                 conclusion "\n"))))

(defn- request
  [id words]
  {"id" id "kind" "pattern" "source" "pattern-line" "state" "open"
   "turn" (str id "-turn") "session" "s1" "asker" "claude-67"
   "at" "2027-01-02T18:00:00Z" "text" words "raw" words})

(defn- graph-with [requests]
  {"helpdesk" {"requests" (vec requests) "answers" {}}})

(defn- opts [ask answers-file]
  {:ask ask
   :search (fn [_text _n] ["p/two-speed" "p/allowance"])
   :library (str *root* "/library")
   :answers-path answers-file})

;; ------------------------------------------------------------- tests

(deftest matching-request-gets-an-existing-answer
  (write-pattern! "p/two-speed" "narrow cheaply by family first")
  (write-pattern! "p/allowance" "provision a unit with an allowance")
  (let [answers-file (str *root* "/answers.jsonl")
        seen (atom nil)
        ask (fn [{:keys [prompt seat]}]
              (reset! seen {:prompt prompt :seat seat})
              {:result (json/generate-string {"answer" "p/two-speed"})
               :seat "驴-haiku"})
        entry (librarian/answer-request
               (request "turn-1-pattern" "two-speed retrieval by family")
               (opts ask answers-file))]
    (is (= "existing" (get-in entry ["answer" "kind"])))
    (is (= "p/two-speed" (get-in entry ["answer" "pattern"])))
    (is (= ["p/two-speed" "p/allowance"] (get entry "candidates")))
    (is (= "驴-haiku" (get entry "seat")))
    (is (= "turn-1-pattern" (get entry "id")))
    (testing "the seat saw the words and both conclusions"
      (is (str/includes? (:prompt @seen) "two-speed retrieval by family"))
      (is (str/includes? (:prompt @seen) "narrow cheaply by family first"))
      (is (str/includes? (:prompt @seen) "provision a unit with an allowance")))
    (testing "asked on the librarian seat"
      (is (= "驴-haiku" (:seat @seen))))))

(deftest unmatched-request-gets-none-and-a-suggestion
  (write-pattern! "p/two-speed" "narrow cheaply by family first")
  (write-pattern! "p/allowance" "provision a unit with an allowance")
  (let [ask (fn [_] {:result (json/generate-string
                              {"answer" "none"
                               "suggested" "retrieval/family-first-narrowing"})
                     :seat "驴-haiku"})
        entry (librarian/answer-request
               (request "turn-2-pattern" "some words")
               (opts ask (str *root* "/answers.jsonl")))]
    (is (= {"kind" "none" "suggested" "retrieval/family-first-narrowing"}
           (get entry "answer")))))

(deftest an-unshown-id-is-refused-not-recorded
  (write-pattern! "p/two-speed" "narrow cheaply by family first")
  (write-pattern! "p/allowance" "provision a unit with an allowance")
  (let [answers-file (str *root* "/answers.jsonl")
        ask (fn [_] {:result (json/generate-string {"answer" "p/hallucinated"})
                     :seat "驴-haiku"})
        g (graph-with [(request "turn-3-pattern" "some words")])
        res (librarian/answer-open-requests! g (opts ask answers-file))]
    (is (= {:asked 1 :answered 0} res))
    (is (not (.exists (io/file answers-file)))
        "a refusal writes no answer line")
    (is (= :failed
           (get-in (activity/snapshot) [:librarian :last-outcome :status]))
        "the refusal is recorded as a :librarian failure")))

(deftest an-answered-request-is-never-reasked
  (write-pattern! "p/two-speed" "narrow cheaply by family first")
  (write-pattern! "p/allowance" "provision a unit with an allowance")
  (let [answers-file (str *root* "/answers.jsonl")
        calls (atom 0)
        ask (fn [_] (swap! calls inc)
              {:result (json/generate-string {"answer" "p/two-speed"})
               :seat "驴-haiku"})
        g (graph-with [(request "turn-4-pattern" "some words")])]
    (is (= {:asked 1 :answered 1}
           (librarian/answer-open-requests! g (opts ask answers-file))))
    (is (= 1 @calls))
    (let [lines (slurp answers-file)]
      (is (= 1 (count (str/split-lines lines)))))
    (testing "the second pass asks nothing and writes nothing"
      (is (nil? (librarian/answer-open-requests! g (opts ask answers-file))))
      (is (= 1 @calls))
      (is (= 1 (count (str/split-lines (slurp answers-file))))))))

(deftest bug-kind-requests-never-reach-the-seat
  (let [calls (atom 0)
        ask (fn [_] (swap! calls inc) {:result "{}" :seat "驴-haiku"})
        g (graph-with [(assoc (request "turn-5-bug" "the launcher ignores the flag")
                              "kind" "bug")
                       (request "turn-5-pattern" "some words")])]
    (write-pattern! "p/two-speed" "narrow cheaply by family first")
    (write-pattern! "p/allowance" "provision a unit with an allowance")
    (librarian/answer-open-requests!
     g (assoc (opts ask (str *root* "/answers.jsonl"))
              :ask (fn [_] (swap! calls inc)
                     {:result (json/generate-string {"answer" "p/two-speed"})
                      :seat "驴-haiku"})))
    (is (= 1 @calls) "only the pattern-kind request was asked")))

(deftest withdrawn-and-answered-states-are-skipped
  (let [calls (atom 0)
        g (graph-with [(assoc (request "turn-6-pattern" "w") "state" "withdrawn")])]
    (is (nil? (librarian/answer-open-requests!
               g (opts (fn [_] (swap! calls inc) nil)
                       (str *root* "/answers.jsonl")))))
    (is (= 0 @calls))))

;; ------------------------------------------------------------- R4b-3b: shown once

(deftest answer-request-records-asker-session-turn
  (write-pattern! "p/two-speed" "narrow cheaply by family first")
  (write-pattern! "p/allowance" "provision a unit with an allowance")
  (let [ask (fn [_] {:result (json/generate-string {"answer" "p/two-speed"})
                     :seat "驴-haiku"})
        entry (librarian/answer-request
               (request "turn-9-pattern" "some words")
               (opts ask (str *root* "/answers.jsonl")))]
    (is (= "claude-67" (get entry "asker")))
    (is (= "s1" (get entry "session")))
    (is (= "turn-9-pattern-turn" (get entry "turn")))))

(defn- write-lines! [path lines]
  (spit (io/file path) (str (str/join "\n" lines) "\n"))
  path)

(deftest unseen-answers-shown-once-and-only-to-the-asker
  (let [answers-file (str *root* "/answers.jsonl")
        shown-file (str *root* "/answers-shown.jsonl")]
    (write-lines!
     answers-file
     [;; new-format: asker on the line
      (json/generate-string {"id" "x-1" "asker" "claude-67" "at" "2027-01-02T18:00"
                             "answer" {"kind" "existing" "pattern" "p/two-speed"}})
      ;; old-format: asker derived from the id prefix
      (json/generate-string {"id" "claude-67-turn-174-pattern" "at" "2027-01-02T18:01"
                             "answer" {"kind" "none" "suggested" "delegation/allowance-bounded-sub-agent"}})
      ;; another agent's answer
      (json/generate-string {"id" "y-1" "asker" "kimi-2" "at" "2027-01-02T18:02"
                             "answer" {"kind" "existing" "pattern" "p/allowance"}})
      ;; a malformed line is skipped
      "{not json"])
    (binding [librarian/answers-path answers-file
              librarian/answers-shown-path shown-file]
      (testing "old-format line matched through the request id prefix"
        (is (= ["x-1" "claude-67-turn-174-pattern"]
               (mapv #(get % "id") (librarian/unseen-answers-for "claude-67")))))
      (testing "both wordings"
        (let [block (librarian/unseen-answers-block "claude-67" "turn-hdr-1")]
          (is (str/includes? block "㊡ answered (蜴, request x-1): p/two-speed fits"))
          (is (str/includes? block "㊡ answered (蜴, request claude-67-turn-174-pattern): no pattern exists; suggested name delegation/allowance-bounded-sub-agent (a red link)"))))
      (testing "shown once: the next header carries nothing"
        (is (nil? (librarian/unseen-answers-block "claude-67" "turn-hdr-2")))
        (is (= 2 (count (str/split-lines (slurp shown-file)))))
        (is (= "claude-67"
               (get (json/parse-string
                     (first (str/split-lines (slurp shown-file))) false)
                    "agent")))
        (is (= "turn-hdr-1"
               (get (json/parse-string
                     (first (str/split-lines (slurp shown-file))) false)
                    "turn"))))
      (testing "agent B never sees A's answer"
        (is (nil? (librarian/unseen-answers-block "codex-9" "turn-hdr-3"))))
      (testing "the other agent's own answer is still unseen"
        (is (= ["y-1"] (mapv #(get % "id")
                             (librarian/unseen-answers-for "kimi-2"))))))))

(deftest an-id-without-an-asker-prefix-is-skipped
  (let [answers-file (str *root* "/answers.jsonl")]
    (write-lines! answers-file
                  [(json/generate-string {"id" "turn-P7ffAA-pattern" "at" "t"
                                          "answer" {"kind" "none" "suggested" "x/y"}})])
    (binding [librarian/answers-path answers-file
              librarian/answers-shown-path (str *root* "/shown.jsonl")]
      (is (= [] (librarian/unseen-answers-for "claude-67"))))))
