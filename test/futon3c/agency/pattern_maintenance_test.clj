(ns futon3c.agency.pattern-maintenance-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [futon3c.agency.pattern-maintenance :as sut]
            [futon3c.arxana.digest :as digest]))

(defn- sha [lines]
  (digest/sha256-hex (.getBytes (str/join "\n" lines) "UTF-8")))

(defn- turn [path digest]
  {:id "turn-adapt" :pattern_use {:source "line" :pattern "p/a" :outcome "adapted"
                                   :text "used the rule for a narrower case"}
   :proposed_patterns [{:shown_text {:pattern "p/a" :path path :sha256 digest}}]})

(deftest adapted-use-edits-only-the-target-pattern-after-cas-and-validation
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "pattern-maintenance-" (make-array java.nio.file.attribute.FileAttribute 0)))
        dir (io/file root "p") file (io/file dir "patterns.multiarg")
        section ["@title A" "! conclusion: A" "  + IF: situation" "  + THEN: act" ""]
        body (str "@multiarg p/catalog\n\n@arg p/a\n" (str/join "\n" section)
                  "\n\n@arg p/b\n! conclusion: B\n  + THEN: leave me alone\n")]
    (.mkdirs dir)
    (spit file body)
    (let [shown-lines (->> (str/split-lines (slurp file))
                           (drop-while #(not= "@arg p/a" (str/trim %))) rest
                           (take-while #(not (str/starts-with? (str/triml %) "@arg "))))
          result (binding [sut/*text-consumer-enabled?* true]
                   (sut/consume! (.getPath root)
                                 (turn "p/patterns.multiarg, @arg p/a" (sha shown-lines))))
          after (slurp file)]
      (is (= :applied (:status result)))
      (is (str/includes? after "?evidence(adaptation): turn-adapt — used the rule for a narrower case"))
      (is (= 1 (count (re-seq #"leave me alone" after)))))
    (let [before (slurp file)
          result (binding [sut/*text-consumer-enabled?* true]
                   (sut/consume! (.getPath root)
                                 (turn "p/patterns.multiarg, @arg p/a" "stale")))]
      (is (= :refused-stale (:status result)))
      (is (= before (slurp file)) "a stale adaptation cannot change the library"))))

(deftest text-consumer-is-off-by-default-and-retains-the-proposed-change
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "pattern-maintenance-gated-"
                       (make-array java.nio.file.attribute.FileAttribute 0)))
        dir (io/file root "p") file (io/file dir "a.flexiarg")
        lines ["@arg p/a" "! conclusion: A" "  + IF: situation" "  + THEN: act"]
        body (str (str/join "\n" lines) "\n")]
    (.mkdirs dir)
    (spit file body)
    (let [receipt (sut/consume! (.getPath root) (turn "p/a.flexiarg" (sha lines)))]
      (is (= {:status :withheld
              :reason :text-consumer-gate-off
              :pattern-id "p/a"
              :shown-sha256 (sha lines)
              :evidence-line
              "?evidence(adaptation): turn-adapt — used the rule for a narrower case"}
             receipt))
      (is (= body (slurp file)) "the off gate leaves canonical pattern text byte-identical"))))
