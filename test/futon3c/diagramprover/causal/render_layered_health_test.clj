(ns futon3c.diagramprover.causal.render-layered-health-test
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(load-file "scripts/render_layered_health.clj")

(def renderer (the-ns 'scripts.render-layered-health))
(def render! (ns-resolve renderer 'render!))
(def render-main (ns-resolve renderer '-main))
(def golden-unit "/home/joe/storage/c72/dps6/run-512e33df-unit.edn")

(defn temp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory
            "layered-render" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn delete-tree [file]
  (when (.isDirectory file) (doseq [child (.listFiles file)] (delete-tree child)))
  (io/delete-file file true))

(deftest golden-unit-renders-level-counts-and-reasons
  (let [dir (temp-dir)]
    (try
      (render! (.getPath dir) [golden-unit])
      (let [md (slurp (io/file dir "report.md"))
            json-line (slurp (io/file dir "report.jsonl"))
            row (json/parse-string json-line true)
            reasons (->> (:levels row) vals (mapcat #(keys (:not-retained-variables %))) vec)
            source-unit (edn/read-string (slurp golden-unit))
            source-cells (conj (vals (:values source-unit)) (:adoption-profile source-unit))
            unit-reasons (set (map (comp name :reason)
                                   (filter #(= :not-retained (:status %)) source-cells)))]
        (is (str/includes? md "| A4 | reported | 8 | 3 | 5 | 0 |"))
        (is (str/includes? md "| A5 | reported | 24 | 0 | 24 | 0 |"))
        (is (str/includes? md "NOT evidence for any variable"))
        (testing "md summarises frontiers; every path stays in the jsonl (claude-72 review)"
          (is (str/includes? md "### Earliest frontiers"))
          (is (str/includes? md "| `a4-source-in-publication` | A4 |"))
          (is (not (str/includes? md "#### Paths")) "773 paths are not listed in md")
          (is (< (count (str/split-lines md)) 200))
          (is (= 773 (count (mapcat :paths (:explanations row))))))
        (is (= 63 (count reasons)))
        (is (every? #(str/includes? json-line %) unit-reasons)))
      (finally (delete-tree dir)))))

(defn bypassed-unit [model]
  {:id "generic-only"
   :record {:path "constructed" :sha256 "fixture"}
   :adoption-profile {:status :known :value {:levels [:A0]}}
   :values
   (into {}
         (for [{:keys [id level]} (:variables model) :when (not= id "run-adoption-profile")]
           [id (if (= level "A0")
                 {:status :not-retained :reason :constructed-missing}
                 {:status :not-used-by-this-run})]))
   :unmapped-retained {}})

(deftest bypassed-level-is-visible-and-excluded-from-required
  (let [dir (temp-dir)
        unit-file (io/file dir "unit.edn")
        model (json/parse-string
               (slurp "holes/excursions/causal/aligned/wm-layered-v1.json") true)]
    (try
      (spit unit-file (pr-str (bypassed-unit model)))
      (render! (.getPath dir) [(.getPath unit-file)])
      (let [md (slurp (io/file dir "report.md"))
            row (json/parse-string (slurp (io/file dir "report.jsonl")) true)]
        (is (= "bypassed" (get-in row [:levels :A2 :state])))
        (is (= 0 (get-in row [:levels :A2 :required])))
        (is (= 4 (get-in row [:levels :A2 :not-used])))
        (is (str/includes? md "| A2 | bypassed | 0 | 0 | 0 | 4 |")))
      (finally (delete-tree dir)))))

(deftest no-unit-arguments-is-refused
  (testing "render function"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"at least one materialised unit file is required"
                          (render! "/tmp/not-written" []))))
  (testing "command line"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"usage: render_layered_health"
                          (render-main "/tmp/not-written")))))
