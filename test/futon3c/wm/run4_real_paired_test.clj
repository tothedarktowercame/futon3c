(ns futon3c.wm.run4-real-paired-test
  "Read the relocated historical evidence independently of the successor launch."
  (:require [clojure.test :refer [deftest is]]
            [clojure.edn :as edn]
            [clojure.java.io :as io] [clojure.string :as str]
            [cheshire.core :as json]
            [futon2.aif.c-fold-config :as digest]
            [futon2.aif.full-loop-cohort :as cohort]
            [futon3c.wm.run4-historical-projection :as historical]))

(def base "holes/labs/wm-contract/runs/RUN4-U88-production-successor-2026-09-11-v2/")
(defn- tmp [] (.toFile (java.nio.file.Files/createTempDirectory "paired-history-" (make-array java.nio.file.attribute.FileAttribute 0))))
(defn- delete! [root] (doseq [f (reverse (file-seq root))] (io/delete-file f true)))
(defn- copy-history! [root]
  (let [receipt (json/parse-string
                 (slurp "holes/labs/wm-contract/runs/RUN4-repair057-admission-2026-09-11/LIVE-HISTORICAL-READBACK.json") true)
        link-text (slurp (str base "historical-successor-link.edn"))
        link (edn/read-string link-text)
        source "/home/joe/code/futon3c/holes/labs/wm-contract/runs/RUN4-U88-successor-deployment-2026-09-11/repair-057-revalidation-20260911-v1.verification.edn"
        copy "/home/joe/code/futon2/data/wm-repair-obligations/verification-evidence/repair-057-revalidation-20260911-v1.edn"
        prereg (get-in link [:verification-cohort :preregistration])
        files (distinct (concat (map :path (:sources receipt)) [source copy prereg
            "/home/joe/code/futon2/data/wm-repair-obligations/findings/repair-attempt-057-untyped-failure.edn"
            (str (get-in link [:historical-evidence :roots :admission]) "/"
                 (get-in link [:historical-evidence :admission-request :attempt-id]) "/reservation.edn")
            (str (get-in link [:historical-evidence :roots :admission]) "/"
                 (get-in link [:historical-evidence :admission-request :attempt-id]) "/click-result.edn")]))
        relocate #(str/replace % "/home/joe/" (str (.getPath root) "/"))
        original (into {} (map (fn [p] [p (slurp p)]) files))]
    (doseq [{:keys [path sha256]} (:sources receipt)]
      (is (= sha256 (digest/sha256 (get original path)))))
    ;; Rebase path-bearing evidence, then propagate dependency digests to fixed point.
    ;; These are explicitly transformed test copies, never production receipts.
    (loop [texts (into {} (map (fn [[p text]] [p (pr-str (edn/read-string (relocate text)))]) original))
           hashes (into {} (map (fn [[p text]]
                                 [p (digest/sha256
                                     (if (= :wm/run4-historical-admission-projection-v1
                                            (:schema (edn/read-string text)))
                                       (pr-str (edn/read-string text)) text))]) original))
           link-text (relocate link-text) n 0]
      (assert (< n 20) "digest graph must converge")
      (let [next-hashes (into {} (map (fn [[p text]] [p (digest/sha256 text)]) texts))
            replacements (for [[p hash] hashes :when (not= hash (next-hashes p))]
                           [hash (next-hashes p)])
            replace-hashes (fn [text] (reduce (fn [s [a b]] (str/replace s a b)) text replacements))]
        (if (empty? replacements)
          (do (doseq [[p text] texts] (io/make-parents (relocate p)) (spit (relocate p) text))
              (edn/read-string link-text))
          (recur (into {} (map (fn [[p text]] [p (pr-str (edn/read-string (replace-hashes text)))]) texts))
                 next-hashes (replace-hashes link-text) (inc n)))))))

(deftest ^:slow historical-evidence-retains-qualified-cohort
  (let [root (tmp)]
    (try
      (let [link (copy-history! root)
            hist (:historical-evidence link)
            bundle (historical/read-bundle! (:roots hist) (:admission-request hist) (:started hist))]
        (is (= :awaiting-validation (get-in bundle [:classification :repair-status])))
        (let [qualified
              (cohort/closed-execution-qualified
               {:preregistration (get-in hist [:roots :cohort-preregistration])
                :data-root (get-in hist [:roots :cohort-data-root])
                :cohort-id (get-in bundle [:projection :cohort :cohort-id])
                :sha256 (get-in bundle [:projection :cohort :sha256])}
               (get-in bundle [:projection :runner-attempt/id]))]
          (is (= {:kind :pre-enriched-fold
                  :source-revision "72d9beba7252ae362635d77fd81d213e6e22378d"
                  :boundary "9dd4fd8dc1f20a842b65b975762df60f4296e83d"}
                 (:recorded-contract qualified)))
          (is (= {:absent :recorded-before-fold-contract}
                 (:fold-output qualified)))))
      (finally (delete! root)))))
