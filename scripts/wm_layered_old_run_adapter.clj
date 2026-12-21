(ns scripts.wm-layered-old-run-adapter
  "Read-only adapter from a pinned pre-layered WM record to aligned cells."
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]))

(def model-path "holes/excursions/causal/aligned/wm-layered-v1.json")
(def absent (Object.))

(defn fail! [message data]
  (throw (ex-info message data)))

(defn sha256 [file]
  (let [digest (java.security.MessageDigest/getInstance "SHA-256")]
    (with-open [in (io/input-stream file)]
      (let [buffer (byte-array 65536)]
        (loop []
          (let [n (.read in buffer)]
            (when (pos? n)
              (.update digest buffer 0 n)
              (recur))))))
    (format "%064x" (java.math.BigInteger. 1 (.digest digest)))))

(defn read-record [path expected-sha]
  (let [actual (sha256 path)]
    (when-not (= expected-sha actual)
      (fail! "run record sha256 does not match"
             {:path path :expected expected-sha :actual actual}))
    (edn/read-string {:default (fn [tag value] (tagged-literal tag value))}
                     (slurp path))))

(defn at [record path]
  (get-in record path absent))

(defn known [value paths rule]
  {:status :known
   :value value
   :evidence {:record-paths paths :rule rule}})

(defn not-retained [reason]
  {:status :not-retained :reason reason})

(defn publication-cell [record]
  (let [run-id (at record [:outer/selection :giraffe/run-id])
        manifest (at record [:outer/selection :giraffe/manifest-sha256])]
    (if-not (and (string? run-id) (string? manifest))
      (not-retained :old-publication-identity-incomplete)
      (known {:giraffe-run-id run-id :manifest-sha256 manifest}
             [[:outer/selection :giraffe/run-id]
              [:outer/selection :giraffe/manifest-sha256]]
             :old-record-names-pinned-giraffe-publication))))

(defn selected-source-cell [record]
  (let [source (at record [:outer/selection :selected-source])]
    (if (and (map? source) (string? (:path source)) (string? (:sha256 source)))
      (known source [[:outer/selection :selected-source]]
             :old-record-retains-selected-source-pin)
      (not-retained :selected-live-source-pin-absent))))

(defn live-hash-cell [record]
  (let [hash (at record [:outer/selection :selected-source :sha256])]
    (if (string? hash)
      (known hash [[:outer/selection :selected-source :sha256]]
             :selected-source-pin-retains-content-hash)
      (not-retained :selected-live-content-hash-absent))))

(def old-a0-quantities
  #{"a0-model-a" "a0-belief-before" "a0-belief-after" "a0-risk"
    "a0-ambiguity" "a0-novelty" "a0-expected-free-energy"
    "a0-policy-precision" "a0-action-marginal" "a0-action-selected"
    "a0-learning-counts-before" "a0-learning-counts-after"})

(defn missing-reason [{:keys [id level]}]
  (cond
    (= id "run-adoption-profile") :adoption-profile-absent
    (old-a0-quantities id) :old-three-layer-no-generic-a0-mapping
    (= level "A0") :generic-a0-trial-record-absent
    (= level "A1") :nesting-record-absent
    (= level "A2") :aligned-construction-record-absent
    (= level "A3") :aligned-three-layer-join-verdict-absent
    (= id "a4-source-in-publication") :old-publication-form-no-live-field-verdict
    (contains? #{"a4-reading-authority" "a4-reading-receipt"} id)
    :mission-reading-not-retained
    (contains? #{"a4-reading-fresh" "a4-q2"} id) :aligned-reading-verdict-absent
    (= id "a5-reading-pinned") :mission-reading-not-retained
    (contains? #{"a5-state-before" "a5-residuals-before" "a5-beliefs-before"
                 "a5-fuel-before" "a5-state-after" "a5-beliefs-after"} id)
    :lifecycle-state-not-retained
    (contains? #{"a5-fuel-allowance" "a5-threshold"} id)
    :lifecycle-parameter-authority-not-retained
    (= id "a5-g-per-action") :lifecycle-action-scores-not-retained
    (contains? #{"a5-action-selected" "a5-outcome"} id)
    :old-constructor-no-lifecycle-mapping
    (contains? #{"a5-reliability-source" "a5-instrument-run"
                 "a5-instrument-reliability"} id)
    :lifecycle-instrument-not-retained
    (contains? #{"a5-observation-value" "a5-observation-cost"} id)
    :lifecycle-observation-not-retained
    (= id "a5-token-metering") :lifecycle-token-metering-incomplete
    (= id "a5-independent-judgment") :independence-provenance-absent
    (= id "a5-fuel-spent") :lifecycle-step-cost-not-retained
    (contains? #{"a5-outcome-valid" "a5-click-conforms" "a5-run-terminal"} id)
    :aligned-lifecycle-verdict-absent
    (= id "a5-breadcrumb") :lifecycle-breadcrumb-not-retained
    :else (fail! (str "no old-record disposition for aligned variable " id)
                 {:variable id :level level})))

(defn role-token-summary [record]
  (let [jobs (at record [:registered-run/model-usage :jobs])]
    (when (sequential? jobs)
      (->> jobs
           (group-by #(get-in % [:role :agent]))
           (into (sorted-map)
                 (map (fn [[role role-jobs]]
                        (let [counts (map :total-tokens role-jobs)]
                          [role (if (every? number? counts)
                                  {:jobs (mapv :job-id role-jobs)
                                   :tokens (reduce + counts)}
                                  ;; A job without a token count is not zero
                                  ;; tokens; the role's total is unknown.
                                  {:jobs (mapv :job-id role-jobs)
                                   :tokens-status :not-retained
                                   :jobs-without-tokens
                                   (mapv :job-id (remove (comp number? :total-tokens)
                                                         role-jobs))})]))))))))

(defn retained-observation [record path]
  (let [value (at record path)]
    (if (identical? absent value)
      {:record-path path :status :not-retained}
      {:record-path path :status :retained :value value})))

(defn presence-observation [record path]
  (if (identical? absent (at record path))
    {:record-path path :status :not-retained}
    {:record-path path :status :retained}))

(defn counted-observation [path value]
  (if (sequential? value)
    {:record-path path :status :retained :count (count value)}
    {:record-path path :status :not-retained}))

(defn unmapped-retained [record]
  (let [admitted (at record [:outer/selection :outer-field/admitted])
        excluded (at record [:outer/selection :outer-field/excluded])]
    {:old-field-partition
     {:admitted (counted-observation [:outer/selection :outer-field/admitted] admitted)
      :excluded (counted-observation [:outer/selection :outer-field/excluded] excluded)
      :disposition :copied-and-counted-not-retyped}
     :selected-target (retained-observation record [:selection-event :target])
     :grounded-commit (retained-observation record [:grounded-commit :sha])
     :participant-identities
     {:author (retained-observation record [:participants :roles :author :identity])
      :judge (retained-observation record
                                  [:participants :roles :reviewer-of-record :identity])
      :disposition :identities-do-not-prove-independent-judgment-without-provenance}
     :old-action (assoc (retained-observation record [:terminal-receipt :action-kind])
                        :disposition :no-lifecycle-constructor-mapping)
     :old-outcome (assoc (retained-observation record [:terminal-receipt :outcome])
                         :disposition :no-lifecycle-constructor-mapping)
     :outer-selection-quantities
     {:observations [(presence-observation record [:outer/selection :policy-posterior])
                     (presence-observation record [:outer/selection :likelihood-a-counts])]
      :disposition :old-three-layer-no-generic-a0-mapping}
     :role-token-usage
     {:record-path [:registered-run/model-usage :jobs]
      :status (if (sequential? (at record [:registered-run/model-usage :jobs]))
                :retained :not-retained)
      :roles (role-token-summary record)
      :disposition :derivable-per-role-but-not-four-lifecycle-costs}}))

(defn cell-for [record variable]
  (case (:id variable)
    "run-adoption-profile" (not-retained :adoption-profile-absent)
    "a4-publication-named" (publication-cell record)
    "a4-selected-source" (selected-source-cell record)
    "a4-live-content-hash" (live-hash-cell record)
    (not-retained (missing-reason variable))))

(defn materialize [model record record-path record-sha]
  (let [variables (:variables model)
        profile-variable (first (filter #(= "run-adoption-profile" (:id %)) variables))
        profile (cell-for record profile-variable)
        run-id (:run/id record)]
    (when-not run-id
      (fail! "run record has no :run/id" {:path record-path}))
    {:id run-id
     :record {:path record-path :sha256 record-sha}
     :adoption-profile profile
     :values (into {}
                   (for [variable variables :when (not= "run-adoption-profile" (:id variable))]
                     [(:id variable) (cell-for record variable)]))
     :unmapped-retained (unmapped-retained record)}))

(defn load-model []
  (json/parse-string (slurp model-path) true))

(defn -main [& [record-path expected-sha]]
  (when-not (and record-path expected-sha)
    (fail! "usage: wm_layered_old_run_adapter.clj RECORD EXPECTED_SHA256"
           {:arguments [record-path expected-sha]}))
  (prn (materialize (load-model) (read-record record-path expected-sha)
                    record-path expected-sha)))

(when (= *file* (System/getProperty "babashka.file"))
  (apply -main *command-line-args*))
