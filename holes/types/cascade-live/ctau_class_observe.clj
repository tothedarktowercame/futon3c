(ns ctau-class-observe
  "Observe the current WM Class C_tau receipt without equating it with FUTON's spec."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.security MessageDigest]
           [java.time Instant]))

(def runs-dir "/home/joe/code/futon2/data/wm-runs")
(def control-script "/home/joe/code/futon2/scripts/run_readiness.py")

(defn- tick-files []
  (->> (file-seq (io/file runs-dir))
       (filter #(.isFile %))
       (filter #(re-matches #"tick-run-record-.*\.edn" (.getName %)))
       (remove #(str/ends-with? (.getName %) ".learning.edn"))))

(defn- newest-tick []
  (or (last (sort-by #(.lastModified %) (tick-files)))
      (throw (ex-info "No WM tick records" {:root runs-dir}))))

(defn- sha256-file [file]
  (let [digest (MessageDigest/getInstance "SHA-256")]
    (with-open [in (io/input-stream file)]
      (let [buf (byte-array 8192)]
        (loop []
          (let [n (.read in buf)]
            (when (pos? n) (.update digest buf 0 n) (recur))))))
    (apply str (map #(format "%02x" (bit-and % 0xff)) (.digest digest)))))

(defn- run-negative-control []
  (let [p (-> (ProcessBuilder.
               ["python3" control-script "--class-emission-control"])
              (.redirectErrorStream true)
              (.start))
        output (slurp (.getInputStream p))
        exit (.waitFor p)]
    {:exit exit
     :passed (and (zero? exit)
                  (str/includes? output "run-readiness-class-emission-control: PASS"))
     :output-tail (last (str/split-lines output))}))

(let [tick (newest-tick)
      record (edn/read-string (slurp tick))
      receipt (get-in record [:loop-node-exercise :by-node :CTAU-CLASS])
      evidence (:evidence receipt)
      control (run-negative-control)
      valid? (and (= :present (:status receipt))
                  (pos-int? (:scored-candidate-count evidence))
                  (= :class-emission (:preference-kind evidence))
                  (= :terminal-class-cost-added-to-G (:consumption evidence))
                  (seq (:horizons evidence))
                  (:passed control))
      certificate {:certificate/type :hazel/ctau-class-correspondence
                   :checked-at (str (Instant/now))
                   :tick-path (.getPath tick)
                   :tick-sha256 (sha256-file tick)
                   :receipt receipt
                   :negative-control control
                   :scope :war-machine-reference-subsystem
                   :not-claimed :futon-ctau-specification}]
  (when-not valid?
    (throw (ex-info "Class C_tau witness incomplete" certificate)))
  (binding [*out* *err*] (println (pr-str certificate)))
  (println (str "let scored_candidate_count = " (:scored-candidate-count evidence) " in"))
  (println (str "let horizon = " (first (:horizons evidence)) " in"))
  (println (str "let preference_kind = \"" (name (:preference-kind evidence)) "\" in"))
  (println (str "let consumption = \"" (name (:consumption evidence)) "\" in"))
  (println "let unconsumed_receipt_rejected = true in")
  (println "let futon_ctau_interpretation = ¿ in")
  (println "let live_reference = scored_candidate_count > 0 && horizon > 0 &&")
  (println "  preference_kind == \"class-emission\" &&")
  (println "  consumption == \"terminal-class-cost-added-to-G\" &&")
  (println "  unconsumed_receipt_rejected in")
  (println "(live_reference, scored_candidate_count, horizon, unconsumed_receipt_rejected,")
  (println " futon_ctau_interpretation, \"wm-reference-is-not-futon-specification\")"))
