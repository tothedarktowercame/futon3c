(ns futon3c.agency.pattern-maintenance
  "Content-addressed, structurally validated adaptation notes for patterns."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [futon.flexiarg.projection :as projection]
            [futon3c.arxana.digest :as digest])
  (:import [java.nio.file Files StandardCopyOption]))

(def ^:private write-lock (Object.))

(def ^:dynamic *text-consumer-enabled?*
  "Off until the typed/withheld inference result and diagnosis replay required
   by E-pattern-monkey exist. Tests and an explicit live activation may bind or
   alter this var; merely publishing feedback never enables canonical edits."
  false)

(defn text-consumer-enabled? [] (true? *text-consumer-enabled?*))

(defn- evidence-line [turn]
  (str "?evidence(adaptation): " (:id turn) " — "
       (str/replace (str (get-in turn [:pattern_use :text])) #"\s+" " ")))

(defn withheld-receipt
  "Describe the canonical text change that the disabled consumer withheld."
  [turn]
  (let [use (:pattern_use turn)
        pattern (:pattern use)
        render (last (filter #(= pattern (get-in % [:shown_text :pattern]))
                             (:proposed_patterns turn)))]
    (if-not (and (= "line" (:source use)) (= "adapted" (:outcome use)))
      {:status :not-applicable}
      {:status :withheld
       :reason :text-consumer-gate-off
       :pattern-id pattern
       :shown-sha256 (get-in render [:shown_text :sha256])
       :evidence-line (evidence-line turn)})))

(defn- sha [lines]
  (digest/sha256-hex (.getBytes (str/join "\n" lines) "UTF-8")))

(defn- locator [library {:keys [path pattern]}]
  (let [[rel arg] (str/split (str path) #", @arg " 2)
        root (.getCanonicalFile (io/file library))
        file (.getCanonicalFile (io/file root rel))]
    (when-not (str/starts-with? (.getPath file) (str (.getPath root) java.io.File/separator))
      (throw (ex-info "pattern path escapes library" {:reason :path-escape :path path})))
    {:file file :arg (or arg pattern)}))

(defn- section-range [lines arg multiarg?]
  (if-not multiarg?
    [0 (count lines)]
    (let [start (first (keep-indexed #(when (= (str "@arg " arg) (str/trim %2)) %1) lines))
          end (when start
                (or (first (keep-indexed #(when (and (> %1 start)
                                                      (str/starts-with? (str/triml %2) "@arg ")) %1)
                                         lines))
                    (count lines)))]
      (when start [(inc start) end]))))

(defn- add-adaptation [lines turn-id text]
  (let [then (first (keep-indexed #(when (re-find #"(?i)^\s*[!+]\s+then:\s*" %2) %1) lines))]
    (when then
      (let [indent (count (re-find #"^\s*" (nth lines then)))
            end (or (first (keep-indexed
                            #(when (and (> %1 then)
                                        (re-find #"^\s*[!+]\s+[^:]+:" %2)
                                        (<= (count (re-find #"^\s*" %2)) indent)) %1)
                            lines))
                    (count lines))
            note (str (apply str (repeat (+ indent 2) " "))
                      "?evidence(adaptation): " turn-id " — "
                      (str/replace (str text) #"\s+" " "))]
        (vec (concat (subvec lines 0 end) [note] (subvec lines end)))))))

(defn- valid-file? [file text library pattern]
  (let [packets (mapv #(projection/parse-block file % {:futon3-root (.getParentFile (io/file library))})
                      (projection/split-arg-blocks text))]
    (and (every? #(= :ok (:pattern/status %)) packets)
         (some #(= pattern (:pattern/id %)) packets))))

(defn adapt!
  "For an `adapted` fixed-form use, add its explanation to the shown pattern's
   THEN text. Compare-and-swap is against the exact section shown to the agent."
  [library turn]
  (let [use (:pattern_use turn)]
    (if-not (and (= "line" (:source use)) (= "adapted" (:outcome use)))
      {:status :not-applicable}
      (let [pattern (:pattern use)
            render (last (filter #(= pattern (get-in % [:shown_text :pattern]))
                                 (:proposed_patterns turn)))
            shown (assoc (:shown_text render) :pattern pattern)
            {:keys [file arg]} (locator library shown)]
        (locking write-lock
          (cond
            (not (.isFile file)) {:status :refused :reason :file-missing}
            :else
            (let [lines (vec (str/split-lines (slurp file :encoding "UTF-8")))
                  range (section-range lines arg (str/includes? (str (:path shown)) ", @arg "))]
              (cond
                (nil? range) {:status :refused :reason :section-missing}
                (not= (:sha256 shown) (sha (subvec lines (first range) (second range))))
                {:status :refused-stale :reason :shown-revision-changed}
                :else
                (let [section (subvec lines (first range) (second range))
                      revised (add-adaptation section (:id turn) (:text use))]
                  (if-not revised
                    {:status :refused :reason :then-missing}
                    (let [all (vec (concat (subvec lines 0 (first range)) revised
                                           (subvec lines (second range))))
                          body (str (str/join "\n" all) "\n")]
                      (if-not (valid-file? file body library pattern)
                        {:status :refused-invalid :reason :canonical-projection-failed}
                        (let [tmp (Files/createTempFile (.toPath (.getParentFile file)) ".pattern-adapt-" ".tmp"
                                                        (make-array java.nio.file.attribute.FileAttribute 0))]
                          (try
                            (Files/writeString tmp body (make-array java.nio.file.OpenOption 0))
                            (Files/move tmp (.toPath file)
                                        (into-array StandardCopyOption
                                                    [StandardCopyOption/ATOMIC_MOVE
                                                     StandardCopyOption/REPLACE_EXISTING]))
                            {:status :applied :path (.getPath file)
                             :old-sha256 (:sha256 shown)
                             :new-sha256 (sha (if (str/includes? (str (:path shown)) ", @arg ")
                                               revised all))}
                            (finally (Files/deleteIfExists tmp))))))))))))))))

(defn consume!
  "Apply one text adaptation only when its independent consumer gate is on.
   The off path is still a durable, inspectable decision for the turn record."
  [library turn]
  (if (text-consumer-enabled?)
    (adapt! library turn)
    (withheld-receipt turn)))
