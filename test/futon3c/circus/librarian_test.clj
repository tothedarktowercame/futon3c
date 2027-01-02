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
