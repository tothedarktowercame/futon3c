(ns futon3c.logic.cascade-live-admission-surface
  "Read-only correspondence adapter from the published Cascade Live authority
  to the verified admission trace model. Missing ports are typed findings,
  never an empty conforming trace."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [futon3c.logic.cascade-live-admission-invariants :as invariants])
  (:import [java.security MessageDigest]))

(def required-ports [:admission_evidence :checkout_observations])

(defn- sha256-bytes [bytes]
  (let [digest (.digest (doto (MessageDigest/getInstance "SHA-256")
                          (.update bytes)))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) digest))))

(defn read-snapshot
  "Read and pin one published authority snapshot."
  [path]
  (let [bytes (java.nio.file.Files/readAllBytes (.toPath (io/file path)))]
    {:path (str path)
     :sha256 (sha256-bytes bytes)
     :snapshot (json/read-str (String. bytes "UTF-8") :key-fn keyword)}))

(defn- evidence->trace
  [{:keys [admission mission author hole benefit source_pins_valid
           review admitted_step surface_step]}]
  (cond-> [{:kind :request :admission admission :mission mission :author author}
           {:kind :hole-witness :admission admission :hole hole}
           {:kind :benefit-witness :admission admission :benefit benefit}
           {:kind :source-pins :admission admission
            :source-pins-valid? (true? source_pins_valid)}]
    review (conj {:kind :review :admission admission
                  :reviewer (:reviewer review) :step (:step review)})
    admitted_step (conj {:kind :admit :admission admission
                         :mission mission :step admitted_step})
    surface_step (conj {:kind :surface :admission admission
                        :mission mission :step surface_step})))

(defn- checkout->trace [{:keys [admission mission step mode]}]
  {:kind :checkout :admission admission :mission mission :step step
   :mode (keyword mode)})

(defn validate-snapshot
  "Validate declared admission ports and, when present, run the logic model."
  [{:keys [path sha256 snapshot]}]
  (let [missing (vec (remove #(contains? snapshot %) required-ports))
        findings (mapv (fn [port] {:finding :surface-port-absent :port port}) missing)
        trace (when (empty? missing)
                (vec (concat (mapcat evidence->trace (:admission_evidence snapshot))
                             (map checkout->trace (:checkout_observations snapshot)))))
        violations (when trace
                     (invariants/query-violations (invariants/build-db trace)))]
    {:schema "cascade-live/admission-surface-validation-v1"
     :source {:path path :sha256 sha256 :schema (:schema snapshot)}
     :status (cond
               (seq missing) :not-projecting-admission-semantics
               (invariants/violations? violations) :nonconformant
               :else :conformant)
     :findings findings
     :violations violations
     :counts {:admissions (when-not (seq missing) (count (:admission_evidence snapshot)))
              :checkouts (when-not (seq missing) (count (:checkout_observations snapshot)))}}))

(defn -main [& [path]]
  (when-not path
    (throw (ex-info "authority snapshot path required" {})))
  (println (json/write-str (validate-snapshot (read-snapshot path))))
  (shutdown-agents))
