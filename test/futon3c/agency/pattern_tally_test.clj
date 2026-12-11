(ns futon3c.agency.pattern-tally-test
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [futon3c.agency.pattern-tally :as tally]))

(defn- mk-use
  [pattern outcome at]
  {:pattern pattern :source "line" :outcome outcome :text "why" :at at})

(defn- record-with
  [pattern_use]
  (if pattern_use {:pattern_use pattern_use} {}))

(deftest mixed-outcomes-give-the-four-counts-per-pattern
  (let [t (tally/tally
           [(record-with (mk-use "a/x" "applied" "2026-12-01T00:00:00Z"))
            (record-with (mk-use "a/x" "adapted" "2026-12-02T00:00:00Z"))
            (record-with (mk-use "a/x" "rejected" "2026-12-03T00:00:00Z"))
            (record-with (mk-use "a/x" "obvious" "2026-12-04T00:00:00Z"))
            (record-with (mk-use "b/y" "applied" "2026-12-05T00:00:00Z"))
            (record-with (mk-use "b/y" "rejected" "2026-12-06T00:00:00Z"))])]
    (is (= {:used 2 :misfit 1 :text-fault 0 :obvious 1 :shown 4
            :last-at "2026-12-04T00:00:00Z"}
           (get t "a/x")))
    (is (= {:used 1 :misfit 1 :text-fault 0 :obvious 0 :shown 2
            :last-at "2026-12-06T00:00:00Z"}
           (get t "b/y")))))

(deftest text-rejections-do-not-count-as-pick-misfits
  (let [use (assoc (mk-use "a/x" "rejected" "2026-12-07T00:00:00Z")
                   :rejection_kind "text")]
    (is (= {:used 0 :misfit 0 :text-fault 1 :obvious 0 :shown 1
            :last-at "2026-12-07T00:00:00Z"}
           (get (tally/tally [(record-with use)]) "a/x")))))

(deftest non-line-sources-and-missing-use-add-nothing
  (let [t (tally/tally
           [(record-with (assoc (mk-use "a/x" "applied" "2026-12-01T00:00:00Z")
                                :source "named"))
            (record-with {:pattern "a/x" :source "no-line" :at "2026-12-02T00:00:00Z"})
            (record-with nil)
            (record-with {:pattern "a/x" :source "line-other-pattern"
                          :line_pattern "other/z" :outcome "applied"
                          :at "2026-12-03T00:00:00Z"})
            (record-with (mk-use "a/x" "applied" "2026-12-04T00:00:00Z"))])]
    (testing "only the one \"line\" record counts"
      (is (= {:used 1 :misfit 0 :text-fault 0 :obvious 0 :shown 1
              :last-at "2026-12-04T00:00:00Z"}
             (get t "a/x"))))
    (testing "a line about another pattern does not credit that pattern"
      (is (not (contains? t "other/z"))))))

(deftest last-at-is-the-latest-of-the-counted-not-the-ignored
  (let [t (tally/tally
           [(record-with (mk-use "a/x" "applied" "2026-12-01T00:00:00Z"))
            (record-with {:pattern "a/x" :source "named" :at "2026-12-09T00:00:00Z"})])]
    (is (= "2026-12-01T00:00:00Z" (get-in t ["a/x" :last-at])))))

(deftest a-pattern-never-counted-is-absent-not-zero
  (is (= {} (tally/tally [(record-with nil)
                          (record-with {:pattern "a/x" :source "no-line"})]))))

(deftest tally-dir-skips-analysis-files-and-bad-json
  (let [dir (java.nio.file.Files/createTempDirectory
             "pattern-tally-" (make-array java.nio.file.attribute.FileAttribute 0))
        path (fn [name] (str (.toFile dir) "/" name))]
    (spit (path "turn-aa.json")
          (json/generate-string (record-with (mk-use "a/x" "applied" "2026-12-01T00:00:00Z"))))
    (spit (path "turn-aa.json.analysis.json")
          (json/generate-string (record-with (mk-use "fake/p" "obvious" "2026-12-02T00:00:00Z"))))
    (spit (path "turn-bb.json") "{not json")
    (let [t (tally/tally-dir (str (.toFile dir)) 7)]
      (is (= {"a/x" {:used 1 :misfit 0 :text-fault 0 :obvious 0 :shown 1
                      :last-at "2026-12-01T00:00:00Z"}} t)
          "the analysis file and the invalid file are ignored"))
    (doseq [f (.listFiles (io/file (str (.toFile dir))))] (.delete ^java.io.File f))
    (.delete (.toFile dir))))
