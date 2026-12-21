(ns scripts.check-wm-causal-deprecation
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(def marker
  "DEPRECATED 2026-12-21: reference reader for pre-layered War Machine records. It does not implement adoption A0–A5, lifecycle action semantics, or aligned verdict provenance. Do not extend it or treat its health states as evidence about the new machine. Nothing here is deleted.")

(def futon3c-root "/home/joe/code/futon3c")
(def futon2-root "/home/joe/code/futon2")
(def storage-root "/home/joe/storage/c67")

(def commented-files
  [(str futon3c-root "/scripts/causal_health.clj")
   (str futon3c-root "/scripts/wm_chart.clj")
   (str futon3c-root "/src/futon3c/diagramprover/causal/wm_chart.clj")
   (str futon2-root "/holes/excursions/causal/arrow-locators.edn")
   (str futon2-root "/holes/excursions/causal/wm-click-locators.edn")
   (str futon2-root "/holes/excursions/causal/wm-click-v0.5-locators.edn")
   (str futon2-root "/holes/excursions/causal/check.clj")
   (str storage-root "/wm-causal/arrow-locators.edn")
   (str storage-root "/wm-causal/wm-click-locators.edn")
   (str storage-root "/wm-causal/wm-click-v0.5-locators.edn")
   (str storage-root "/wm-causal/check.clj")])

(def sibling-groups
  [{:marker (str futon2-root "/holes/excursions/causal/DEPRECATED.md")
    :directory (str futon2-root "/holes/excursions/causal")
    :patterns [#"wm-click-v0.*\.json" #"arrow-by-run\.tsv"]}
   {:marker (str storage-root "/wm-causal/DEPRECATED.md")
    :directory (str storage-root "/wm-causal")
    :patterns [#"wm-click-v0.*\.json" #"arrow-by-run\.tsv"]}
   {:marker (str storage-root "/health/DEPRECATED.md")
    :directory (str storage-root "/health")
    :patterns [#"wm-.*"]}])

(def circus-files
  [(str futon3c-root "/holes/excursions/causal/circus-pattern-loop-v0.json")
   (str futon3c-root "/holes/excursions/causal/circus-pattern-loop-v0.locators.edn")])

(def artefact-name-pattern
  #"wm-click-v0|arrow-by-run|wm-click-locators|arrow-locators")

(def reader-scan-roots
  [(str futon2-root "/src") (str futon2-root "/scripts") (str futon2-root "/test")
   (str futon3c-root "/src") (str futon3c-root "/scripts") (str futon3c-root "/test")
   (str futon3c-root "/emacs")])

(def known-readers
  "Code that names a deprecated artefact by path today (inventory 2026-12-21).
  A new file here is a new reader of the pre-layered model: refuse it."
  #{(str futon3c-root "/scripts/causal_health.clj")
    (str futon3c-root "/scripts/check_wm_causal_deprecation.clj")
    (str futon3c-root "/test/futon3c/diagramprover/causal/check_wm_causal_deprecation_test.clj")})

(defn code-file? [file]
  (and (.isFile file) (re-find #"\.(clj|cljc|cljs|bb|el|py|sh)$" (.getName file))))

(defn new-readers [roots known]
  (vec (for [root roots
             :let [dir (io/file root)]
             :when (.isDirectory dir)
             file (file-seq dir)
             :when (code-file? file)
             :let [path (.getCanonicalPath file)]
             :when (and (not (contains? known path))
                        (re-find artefact-name-pattern (slurp file)))]
         path)))

(defn fail! [message data]
  (throw (ex-info message data)))

(defn require-marker! [path]
  (let [file (io/file path)]
    (when-not (.isFile file)
      (fail! "deprecated artefact is absent" {:path path}))
    (when-not (str/includes? (slurp file) marker)
      (fail! "deprecated artefact lacks marker" {:path path})))
  path)

(defn matching-files [{:keys [directory patterns]}]
  (let [files (or (seq (.listFiles (io/file directory))) [])]
    (vec (for [file files
               :when (some #(re-matches % (.getName file)) patterns)]
           (.getCanonicalPath file)))))

(defn audit! []
  (doseq [path commented-files] (require-marker! path))
  (when-let [readers (seq (new-readers reader-scan-roots known-readers))]
    (fail! "new reader of a deprecated artefact" {:paths (vec readers)}))
  (doseq [{:keys [marker] :as group} sibling-groups
          :let [artifacts (matching-files group)]]
    (when-not (seq artifacts)
      (fail! "deprecated sibling group has no artefacts" (select-keys group [:directory :patterns])))
    (require-marker! marker))
  (doseq [path circus-files]
    (when-not (.isFile (io/file path))
      (fail! "circus artefact is absent" {:path path}))
    (when (str/includes? (slurp path) marker)
      (fail! "circus artefact was deprecated" {:path path})))
  (let [circus-outputs (filter #(str/starts-with? (.getName %) "circus-")
                               (or (seq (.listFiles (io/file storage-root "health"))) []))]
    (doseq [file circus-outputs]
      (when (str/includes? (slurp file) marker)
        (fail! "circus output was deprecated" {:path (.getCanonicalPath file)}))))
  {:commented (count commented-files)
   :sibling-artefacts (reduce + (map #(count (matching-files %)) sibling-groups))
   :circus-protected (+ (count circus-files)
                        (count (filter #(str/starts-with? (.getName %) "circus-")
                                       (or (seq (.listFiles (io/file storage-root "health"))) []))))})

(defn -main [& _]
  (prn (audit!)))

(when (= *file* (System/getProperty "babashka.file"))
  (-main))
