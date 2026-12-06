(ns futon3c.arxana.codedocs-demo
  "Private pinned code↔docs stack for the terminal Emacs client."
  (:require [clojure.edn :as edn]
            [futon3c.arxana.codedocs :as codedocs]
            [futon3c.arxana.codedocs-relocation :as relocation]
            [futon3c.arxana.digest :as digest]
            [futon3c.arxana.formal-f1-demo :as base]
            [futon3c.arxana.correspond :as corr]
            [futon3c.arxana.service :as service])
  (:import [java.lang ProcessHandle]
           [java.nio.charset StandardCharsets]))

(def default-port 7199)
(def fixture-path "test/resources/arxana/codedocs/fixture.edn")
(def roots {:futon2 "/home/joe/code/futon2" :futon4 "/home/joe/code/futon4"
            :mathlib4 "/home/joe/code/mathlib4"})

(defn- git-text [repo sha path]
  (let [p (.start (ProcessBuilder. (into-array String ["git" "-C" repo "show" (str sha ":" path)])))
        bytes (.readAllBytes (.getInputStream p))]
    (when-not (zero? (.waitFor p)) (throw (ex-info "git show failed" {:repo repo :sha sha :path path})))
    (String. bytes StandardCharsets/UTF_8)))

(defn- lean-files [fixture]
  (if-let [files (get-in fixture [:lean :files])]
    files
    [{:file (get-in fixture [:lean :file])
      :sha256 (get-in fixture [:lean :sha256])}]))

(defn- check-content [check evidence]
  {:lean-declaration (:lean-declaration check)
   :clojure-var (:clojure-var check)
   ;; Agreement is computed here from the two values; the saved file's own
   ;; :agree? and :all-agree? flags are not trusted.
   :rows (mapv (fn [{:keys [a b lean-novelty-eq clojure]}]
                 {:a (pr-str a) :b (pr-str b)
                  :lean-value (pr-str lean-novelty-eq)
                  :clojure-value (pr-str clojure)
                  :agree? (= lean-novelty-eq clojure)})
               (:rows evidence))
   :refusals (mapv (fn [{:keys [counts clojure]}]
                     {:inputs (pr-str counts) :clojure-result (pr-str clojure)})
                   (:refusals evidence))
   :result (if (and (seq (:rows evidence))
                    (every? #(= (:lean-novelty-eq %) (:clojure %)) (:rows evidence)))
             :agree :differ)
   :recompute-command (:recompute-command check)
   :evidence-file-sha256 (get-in check [:evidence :sha256])
   :futon2-commit (:futon2-commit check)
   :script-sha256 (:script-sha256 check)})

(defn attach-vector-checks!
  "Attach saved checks to citation correspondences, or return typed findings.
  Evidence bytes are never evaluated until their declared SHA-256 matches."
  [cfg fixture citations]
  (mapv
   (fn [check]
     (let [path (get-in check [:evidence :path])
           expected (get-in check [:evidence :sha256])
           bytes (when (.exists (java.io.File. path))
                   (java.nio.file.Files/readAllBytes (.toPath (java.io.File. path))))
           found (when bytes (digest/sha256-hex bytes))
           citation (first (filter #(and (= (:lean-declaration check) (:fqn %))
                                         (= (:clojure-var check) (:symbol %)))
                                   citations))]
       (cond
         (nil? bytes)
         {:status :refused :reason :evidence-file-missing :path path}

         (not= expected found)
         {:status :refused :reason :evidence-sha256-mismatch
          :path path :expected expected :found found}

         (nil? citation)
         {:status :unattached :reason :citation-correspondence-missing
          :lean-declaration (:lean-declaration check) :clojure-var (:clojure-var check)}

         :else
         (let [evidence (edn/read-string (String. bytes StandardCharsets/UTF_8))
               result (codedocs/append-alignment-vector-check!
                       cfg (:correspondence citation) (check-content check evidence)
                       [(get-in citation [:lean-scope :asserted-content :artifact/revision-id])
                        (get-in citation [:code-scope :asserted-content :artifact/revision-id])])]
           (merge {:lean-declaration (:fqn citation) :clojure-var (:symbol citation)}
                  result)))))
   (:checks fixture)))

(defn prepare!
  ([h] (prepare! h fixture-path))
  ([h selected-fixture]
  (let [cfg (:cfg h) repo (corr/in-memory-repository)
        f (edn/read-string (slurp selected-fixture))
        old-sha (get-in f [:historical :repo/sha]) new-sha (get-in f [:current :repo/sha])
        code (into {} (for [[path symbols] (:symbols f)
                            :let [plan {:artifact-id (str "codedocs:futon2/" path) :symbols symbols
                                        :historical {:sha old-sha :text (git-text (:futon2 roots) old-sha path)}
                                        :current {:sha new-sha :text (git-text (:futon2 roots) new-sha path)}}]]
                        [path (codedocs/ingest-file! cfg repo plan)]))
        current-by-path (into {} (map (fn [[p vs]] [p (:scopes (second vs))]) code))
        current-by-symbol (into {} (for [[_ scopes] current-by-path [s x] scopes] [s (:scope x)]))
        doc-sha (get-in f [:docbook :repo/sha])
        docs (vec (for [[path _] (get-in f [:docbook :files])
                        :let [text (git-text (:futon4 roots) doc-sha path)
                              source (second (re-find #"(?m)^:SOURCE_PATH:\s*(.*?)\s*$" text))]]
                    (codedocs/ingest-doc! cfg {:artifact-id (str "codedocs:futon4/" path)
                                               :sha doc-sha :text text
                                               :symbols (get-in f [:symbols source])})))
        _ (codedocs/link-code-docs! cfg current-by-path docs)
        lean-sha (get-in f [:lean :repo/sha])
        lean-results (mapv
                      (fn [{:keys [file]}]
                        (codedocs/ingest-lean!
                         cfg {:artifact-id (str "codedocs:mathlib4/" file)
                              :sha lean-sha :text (git-text (:mathlib4 roots) lean-sha file)
                              :symbols (set (keys current-by-symbol))
                              :code-scopes current-by-symbol}))
                      (lean-files f))
        check-results (attach-vector-checks! cfg f (mapcat :citations lean-results))]
    (doseq [[_ versions] code
            :let [old (first versions) cur (second versions)
                  source (get-in (service/dispatch cfg {:protocol/version "arxana.v1" :message/id (str "demo:get:" (:revision-id old))
                                                        :operation :revision/get :principal/id "codedocs/demo"
                                                        :body {:artifact/revision-id (:revision-id old)}})
                                 [:ok :revision/text])]
            [_ old-info] (:scopes old)]
      (relocation/append-one!
       cfg (relocation/relocate-one (:artifact-provider cfg) source (:revision-id old)
                                    (:revision-id cur) (get-in old-info [:scope :id])
                                    (:codepoint-range old-info))))
    {:files (into (sorted-map)
                  (for [[path versions] code]
                    [path {:historical/revision-id (:revision-id (first versions))
                           :current/revision-id (:revision-id (second versions))}]))
     :checkout/path (:futon2 roots)
     :fixture/path selected-fixture
     :checks check-results})))

(defn start!
  ([port] (start! port fixture-path))
  ([port selected-fixture]
  (let [h (base/start! port)]
    (try (assoc h :codedocs/prepared (prepare! h selected-fixture))
         (catch Throwable t (base/stop! h) (throw t))))))
(def stop! base/stop!)

(defn -main [& [port-str ready-path selected-fixture]]
  (let [port (Long/parseLong (or port-str (str default-port)))
        h (start! port (or selected-fixture fixture-path))
        stopped? (atom false) stop #(when (compare-and-set! stopped? false true) (stop! h))
        ready (merge {:status :ready :pid (.pid (ProcessHandle/current)) :port port}
                     (:codedocs/prepared h))]
    (.addShutdownHook (Runtime/getRuntime) (Thread. stop "codedocs-demo-shutdown"))
    (when ready-path (spit ready-path (pr-str ready)))
    (println (pr-str ready)) (flush) @(promise)))
