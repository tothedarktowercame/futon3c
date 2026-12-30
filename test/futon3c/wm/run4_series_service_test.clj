(ns futon3c.wm.run4-series-service-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [futon3c.wm.run4-series-service]))

(def ^:private retired-ns (str "futon2.aif." "full-loop-runner"))
(def ^:private retired-names #{"run-opportunity!" "run-opportunity-core!"})

(defn- retired-references [source]
  ;; Scan text, including quoted symbols and generated code, without loading
  ;; any namespace. The runtime entry has the same local name.
  (let [aliases (for [[_ alias] (re-seq
                                 #"futon2\.aif\.full-loop-runner\s+:as\s+([^\s\]]+)"
                                 source)]
                  alias)
        forbidden (set (for [prefix (conj aliases retired-ns)
                             name retired-names]
                         (str prefix "/" name)))
        tokens (re-seq #"[\w.!+?*/-]+" source)]
    (concat (filter forbidden tokens)
            (for [[_ names all] (re-seq
                             #"futon2\.aif\.full-loop-runner\s+(?::as\s+[^\s\]]+\s+)?:refer\s+(?:\[([^\]]*)\]|(:all))"
                             source)
                  name (if all retired-names (re-seq #"[\w!-]+" names))
                  :when (retired-names name)]
              name)
            (for [[_ name] (re-seq
                            #"(?:ns-resolve|find-var)\s+'?futon2\.aif\.full-loop-runner\s+'?([\w!-]+)"
                            source)
                  :when (retired-names name)]
              name))))

(deftest no-retired-runner-entry-in-code
  (let [files (for [root ["src" "dev" "test"]
                    file (file-seq (io/file root))
                    :when (and (.isFile file)
                               (re-find #"\.(clj|cljc|cljs|bb)$" (.getName file)))]
                file)
        hits (for [file files
                   reference (retired-references (slurp file))]
               [(.getPath file) reference])]
    (is (every? #(.isDirectory (io/file %)) ["src" "dev" "test"]))
    (is (empty? hits) (pr-str hits))))

(deftest runner-check-distinguishes-aliases-and-the-runtime-port
  (let [entry (str retired-ns "/run-opportunity!")]
    (is (seq (retired-references (str "(resolve '" entry ")"))))
    (is (seq (retired-references (str "[ " retired-ns " :as r] #'r/run-opportunity-core!"))))
    (is (seq (retired-references (str "[" retired-ns " :as r :refer [run-opportunity!]]"))))
    (is (empty? (retired-references "futon2.aif.full-loop-runtime/run-opportunity!")))))

(deftest series-inspection-has-no-resolution-writer
  ;; Include private vars. Any new service helper must be reviewed for writes.
  (is (= '#{allowed-request-keys refuse! relative-ref? directory? exact-file
            serving-config! source-reader inspect-started!}
         (set (keys (ns-interns 'futon3c.wm.run4-series-service))))))
