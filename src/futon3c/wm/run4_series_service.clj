(ns futon3c.wm.run4-series-service
  "Read one exact existing RUN4 click from frozen series evidence."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [futon2.aif.c-fold-config :as digest]
            [futon3c.wm.run4-series-controller :as controller]
            [futon3c.wm.run4-historical-successor :as historical-successor]
            [futon3c.wm.run4-trusted-entry :as trusted]))

(def allowed-request-keys #{:run4-series-ref})

(defn- refuse! [reason & [data]]
  (throw (ex-info "RUN4 series serving refused"
                  (merge {:error :run4-series-serving-refused
                          :reason reason :status 403}
                         data))))

(defn- relative-ref? [x]
  (and (string? x) (not (str/blank? x)) (not (.isAbsolute (io/file x)))))

(defn- directory? [x]
  (and (string? x) (not (str/blank? x)) (.isDirectory (io/file x))))

(defn- exact-file [root allowlist ref kind]
  (when-not (and (directory? root) (set? allowlist) (contains? allowlist ref)
                 (relative-ref? ref))
    (refuse! :run4-series-file-refused {:kind kind}))
  (let [base (.getCanonicalFile (io/file root))
        file (.getCanonicalFile (io/file base ref))]
    (when-not (and (.startsWith (.toPath file) (.toPath base)) (.isFile file))
      (refuse! :run4-series-file-refused {:kind kind}))
    file))

(defn- serving-config! [config payload]
  (let [run4 (:run4 config)
        series (:series run4)]
    (when-not (and (map? run4) (map? series) (true? (:enabled? series)))
      (refuse! :run4-series-disabled))
    (when-not (and (map? payload)
                   (= allowed-request-keys (set (keys payload)))
                   (= (:manifest-ref series) (:run4-series-ref payload)))
      (refuse! :run4-series-request-invalid))
    (doseq [[kind root] [[:controller (:controller-root series)]
                         [:admission (:admission-root run4)]
                         [:bindings (:binding-root series)]
                         [:projections (:projection-root series)]
                         [:run-records (:run-record-root series)]]]
      (when-not (directory? root)
        (refuse! :run4-series-root-invalid {:kind kind})))
    ;; The accepted controller stores admission and series events beneath its
    ;; single durable root.  Refuse a split configuration rather than letting
    ;; the terminal reader consult a different admission store.
    (when-not (= (.getCanonicalPath (io/file (:controller-root series)))
                 (.getCanonicalPath (io/file (:admission-root run4))))
      (refuse! :run4-series-admission-root-mismatch))
    (when-not (and (set? (:manifest-allowlist series))
                   (set? (:pin-allowlist run4))
                   (set? (:source-allowlist run4)))
      (refuse! :run4-series-authority-invalid))
    {:run4 run4 :series series}))

(defn- source-reader [{:keys [run4]}]
  (fn [ref]
    (cond
      (contains? (:pin-allowlist run4) ref)
      (slurp (exact-file (:pin-root run4) (:pin-allowlist run4) ref :pin))

      (contains? (:source-allowlist run4) ref)
      (slurp (exact-file (:source-root run4) (:source-allowlist run4) ref :source))

      :else (refuse! :run4-series-source-refused {:ref ref}))))

(defn- execution-identity? [x]
  (and (map? x) (= #{:kind :id} (set (keys x)))
       (= :runner-execution (:kind x))
       (string? (:id x)) (not (str/blank? (:id x)))))

(defn- reconcile-linked-row!
  [run4 prepared evidence-roots trial prepared-trial started terminal]
  (when-let [link (:historical-successor run4)]
    (let [successor (:successor link)
          identity (get-in prepared-trial [:admission-request :identity])
          attempt-id (get-in prepared-trial [:admission-request :attempt-id])]
      (when (= (:trial-id successor) (:trial-id trial))
        (when-not (and terminal started
                       (= (:series-id successor) (:series-id identity))
                       (= (:trial-id successor) (:trial-id identity))
                       (= (:attempt-id successor) attempt-id)
                       (= prepared-trial (get prepared (:ordinal trial))))
          (refuse! :historical-successor-link-mismatch))
        (historical-successor/resolve-from-durable!
         {:repair-root (get-in link [:historical-evidence :roots :repair-root])
          :evidence-roots evidence-roots
          :admission-request (:admission-request prepared-trial)
          :started started
          :repair-id (:repair-id link)
          :verification-id (:verification-id link)
          :verification-attempt (:verification-attempt link)
          :verification-cohort (:verification-cohort link)
          :historical-evidence (:historical-evidence link)
          :successor-cohort (:execution-cohort run4)})))))

;; Preserve explicit reconciliation for the open historical obligation.
(defn- linked-successor! [run4 series manifest-text prepared evidence-roots]
  (when-let [link (:historical-successor run4)]
    (let [successor (:successor link)]
      (when-not (and (= #{:repair-id :verification-id :verification-attempt
                          :verification-cohort :historical-evidence :successor}
                         (set (keys link)))
                     (every? #(and (string? %) (not (str/blank? %)))
                             ((juxt :repair-id :verification-id) link))
                     (execution-identity? (:verification-attempt link))
                     (map? (:verification-cohort link))
                     (map? (:historical-evidence link))
                     (= #{:series-id :trial-id :attempt-id} (set (keys successor)))
                     (every? #(or (and (string? %) (not (str/blank? %)))
                                  (keyword? %))
                             (vals successor)))
        (refuse! :historical-successor-link-invalid))
      (when (.isFile (io/file (:controller-root series) "series.edn"))
        (let [lifecycle (controller/read-lifecycle!
                         (:controller-root series) manifest-text prepared)
              row (some #(when (= (:trial-id successor)
                                  (get-in % [:trial :trial-id])) %)
                        (:trials lifecycle))]
          (when (and row (:terminal row))
            (reconcile-linked-row! run4 prepared evidence-roots
                                   (assoc (:trial row) :ordinal (:ordinal row))
                                   (get prepared (:ordinal row))
                                   (:started row) (:terminal row))))))))

(defn inspect-started!
  "Authenticate and inspect a persisted click without advancing the series."
  [config headers payload click-id]
  (when-not (and (string? click-id) (not (str/blank? click-id)))
    (refuse! :invalid-existing-click-id))
  (let [{:keys [series run4] :as cfg} (serving-config! config payload)
        auth (trusted/authenticate config headers)]
    (when-not (:ok auth)
      (refuse! (:error auth)))
    (let [manifest-text (slurp (exact-file (:manifest-root series)
                                           (:manifest-allowlist series)
                                           (:manifest-ref series) :manifest))
          root (:controller-root series)]
      (when-not (= (:manifest-sha256 series) (digest/sha256 manifest-text))
        (refuse! :run4-series-manifest-drift))
      (let [ordinal (controller/started-ordinal-for-click! root manifest-text click-id)
            manifest (controller/read-manifest! manifest-text (source-reader cfg))
            _ (when-not (= (:casting manifest) (:casting run4))
                (refuse! :run4-casting-mismatch))
            by-ordinal
            (into {}
                  (for [trial (:trials manifest)
                        :let [ref (get-in trial [:packet :path])]]
                    (do
                      (when-not (and (contains? (:pin-allowlist run4) ref)
                                     (= (:pin-sha256 trial) (get-in trial [:packet :sha256])))
                        (refuse! :run4-series-trial-refused {:ordinal (:ordinal trial)}))
                      [(:ordinal trial)
                     {:admission-request
                      {:attempt-id (:attempt-id trial)
                       :identity {:series-id (:series-id manifest)
                                  :trial-id (:trial-id trial)
                                  :pin-sha256 (:pin-sha256 trial)
                                  :casting (:casting manifest)}}}])))
            lifecycle (controller/read-lifecycle! root manifest-text by-ordinal)
            row (nth (:trials lifecycle) (dec ordinal))
            started (:started row)
            terminal (:terminal row)]
        (when-not (= click-id (:click-id started))
          (refuse! :existing-start-disappeared-or-changed))
        (if terminal
          {:run4/series true :status :trial-terminal :ordinal ordinal
           :task-result (:task-result terminal)}
          {:run4/series true :status :awaiting-terminal-evidence
           :ordinal ordinal :click-id click-id})))))
