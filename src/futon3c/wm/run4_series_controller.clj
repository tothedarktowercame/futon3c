(ns futon3c.wm.run4-series-controller
  "Validate a frozen RUN4 manifest and read its durable lifecycle."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon2.aif.c-fold-config :as digest]
            [futon3c.wm.run4-attempt-admission :as admission]))

(def task-results #{:succeeded :failed :blocked})
(def stop-rule :attempt-each-once-even-after-fail-or-block)

(defn- refuse! [reason & [data]]
  (throw (ex-info "RUN4 series refused"
                  (merge {:error :run4-series-refused :reason reason} data))))

(defn- parse-one [text]
  (when-not (string? text) (refuse! :invalid-manifest-text))
  (try
    (with-open [reader (java.io.PushbackReader. (java.io.StringReader. text))]
      (let [value (edn/read {:eof ::empty} reader)]
        (when (= ::empty value) (refuse! :empty-manifest))
        (when-not (= ::end (edn/read {:eof ::end} reader))
          (refuse! :trailing-manifest-form))
        value))
    (catch clojure.lang.ExceptionInfo e (throw e))
    (catch Throwable _ (refuse! :invalid-manifest-edn))))

(defn- id? [value]
  (or (and (keyword? value) (not (str/blank? (name value))))
      (and (string? value) (boolean (re-matches #"[A-Za-z0-9][A-Za-z0-9._:-]*" value)))))

(defn- sha? [value]
  (and (string? value) (boolean (re-matches #"[0-9a-f]{64}" value))))

(defn- casting? [value]
  (and (map? value)
       (every? #(and (string? %) (not (str/blank? %)))
               ((juxt :author :reviewer :repair-reviewer) value))
       (not= (:author value) (:reviewer value))))

(defn- verify-pin! [read-text {:keys [path sha256]}]
  (when-not (and (string? path) (not (str/blank? path)) (sha? sha256))
    (refuse! :invalid-source-pin))
  (let [text (try (read-text path) (catch Throwable _ (refuse! :unreadable-source {:path path})))]
    (when-not (= sha256 (digest/sha256 text))
      (refuse! :source-drift {:path path}))))

(defn read-manifest!
  "Verify the frozen manifest and its source and packet digests."
  [manifest-text read-text]
  (let [manifest (parse-one manifest-text)
        trials (:trials manifest)
        ordinals (mapv :ordinal trials)]
    (when (= :wm/run4-series-preparation-v1 (:schema manifest))
      (refuse! :production-manifest-preparation-only))
    (when-not (= :wm/run4-series-pin-v1 (:schema manifest))
      (refuse! :unknown-series-schema))
    (when-not (and (id? (:series-id manifest)) (= :frozen (:status manifest))
                   (= :ordinal (:order manifest)) (= stop-rule (:stop-rule manifest))
                   (casting? (:casting manifest)) (vector? trials) (seq trials)
                   (= ordinals (vec (range 1 (inc (count trials))))))
      (refuse! :invalid-series-shape))
    (when-not (= (count trials) (count (distinct (map :trial-id trials))))
      (refuse! :duplicate-trial-id))
    (when-not (and (vector? (:source-pins manifest)) (seq (:source-pins manifest)))
      (refuse! :invalid-source-pins))
    (doseq [source (:source-pins manifest)] (verify-pin! read-text source))
    (doseq [{:keys [trial-id attempt-id pin-sha256 packet] :as trial} trials]
      (when-not (and (id? trial-id) (id? attempt-id) (sha? pin-sha256)
                     (map? packet))
        (refuse! :invalid-trial-shape {:ordinal (:ordinal trial)}))
      (verify-pin! read-text packet))
    manifest))

(defn preflight
  "Validate the complete frozen manifest and every prepared trial before use."
  [manifest-text {:keys [read-text prepare-trial]}]
  (when-not (and (fn? read-text) (fn? prepare-trial))
    (refuse! :missing-preflight-port))
  (let [manifest (read-manifest! manifest-text read-text)
        prepared
        (mapv
         (fn [{:keys [trial-id attempt-id pin-sha256] :as trial}]
           (let [value (prepare-trial trial)
                 identity (get-in value [:admission-request :identity])]
             (when-not (and (:ok value)
                              (= attempt-id (get-in value [:admission-request :attempt-id]))
                              (= {:series-id (:series-id manifest) :trial-id trial-id
                                  :pin-sha256 pin-sha256 :casting (:casting manifest)}
                                 identity))
                 (refuse! :prepared-trial-identity-mismatch
                          {:ordinal (:ordinal trial)}))
             value))
         (:trials manifest))]
    {:manifest manifest :manifest-sha256 (digest/sha256 manifest-text)
     :prepared prepared}))


(defn- event-file [root ordinal phase]
  (io/file root (format "%03d-%s.edn" ordinal (name phase))))

(defn- read-event [file expected-schema]
  (when (.exists file)
    (let [path (.getAbsolutePath file)
          value (try (parse-one (slurp file))
                     (catch Throwable _
                       (refuse! :corrupt-series-event {:path path})))]
      (when-not (and (map? value) (= expected-schema (:schema value)))
        (refuse! :corrupt-series-event {:path path}))
      value)))

(defn- instant? [value]
  (and (string? value)
       (try (java.time.Instant/parse value) true (catch Throwable _ false))))

(defn- started-event? [event manifest-sha256 manifest trial]
  (and (= #{:schema :series-id :manifest-sha256 :ordinal :trial-id :attempt-id
            :pin-sha256 :click-id :started-at :admission-state}
          (set (keys event)))
       (= :wm/run4-series-started-v1 (:schema event))
       (= (:series-id manifest) (:series-id event))
       (= manifest-sha256 (:manifest-sha256 event))
       (= (:pin-sha256 trial) (:pin-sha256 event))
       (string? (:click-id event)) (not (str/blank? (:click-id event)))
       (instant? (:started-at event))
       (= :click-recorded (:admission-state event))))

(defn- terminal-event? [event manifest-sha256 manifest trial]
  (and (= :wm/run4-series-terminal-v1 (:schema event))
       (= (:series-id manifest) (:series-id event))
       (= manifest-sha256 (:manifest-sha256 event))
       (= (:pin-sha256 trial) (:pin-sha256 event))
       (contains? #{:safe :unsafe} (:infrastructure event))
       (if (= :not-attempted (:task-result event))
         (and (= #{:schema :series-id :manifest-sha256 :ordinal :trial-id
                   :attempt-id :pin-sha256 :task-result :infrastructure :reason}
                 (set (keys event)))
              (= :unsafe (:infrastructure event))
              (contains? #{:busy-admission-rejected :prior-infrastructure-stop}
                         (:reason event)))
         (and (= #{:schema :series-id :manifest-sha256 :ordinal :trial-id
                   :attempt-id :pin-sha256 :task-result :infrastructure :evidence-id}
                 (set (keys event)))
              (contains? task-results (:task-result event))
              (string? (:evidence-id event))
              (not (str/blank? (:evidence-id event)))))))

(defn- existing-admission! [root prepared-trial ordinal]
  (let [attempt-id (get-in prepared-trial [:admission-request :attempt-id])]
    (when-not (.isDirectory (io/file root attempt-id))
      (refuse! :missing-persisted-admission {:ordinal ordinal}))
    (let [reservation (admission/read-existing! root (:admission-request prepared-trial))]
      (when-not (:ok reservation)
        (refuse! :persisted-admission-identity-mismatch {:ordinal ordinal}))
      (:admission reservation))))

(defn- started-admission! [root prepared-trial started ordinal]
  (let [status (existing-admission! root prepared-trial ordinal)
        click (get-in status [:result :click])]
    (when-not (and (= :click-recorded (:state status))
                   (= (select-keys started [:click-id :started-at]) click))
      (refuse! :started-admission-mismatch {:ordinal ordinal}))
    status))

(defn- terminal-lifecycle! [root prepared-trial started terminal ordinal]
  (if (= :not-attempted (:task-result terminal))
    (case (:reason terminal)
      :busy-admission-rejected
      (let [status (existing-admission! root prepared-trial ordinal)]
        (when-not (and (nil? started) (= :busy-rejected (:state status))
                       (= :already-running (get-in status [:result :click :rejected])))
          (refuse! :terminal-admission-mismatch {:ordinal ordinal})))
      :prior-infrastructure-stop
      ;; A legitimate predecessor stop is encountered and returned before this
      ;; marker is ever considered as the current trial.
      (refuse! :orphan-prior-stop-marker {:ordinal ordinal}))
    (when-not started
      (refuse! :terminal-without-start {:ordinal ordinal}))))

(defn- event-identity! [event trial]
  (when-not (= (select-keys trial [:ordinal :trial-id :attempt-id])
               (select-keys event [:ordinal :trial-id :attempt-id]))
    (refuse! :persisted-event-identity-mismatch {:ordinal (:ordinal trial)}))
  event)

(defn started-ordinal-for-click!
  "Resolve one exact persisted started event without advancing the controller.
  The lifecycle reader also checks the event against its admission."
  [root manifest-text click-id]
  (when-not (and (string? root) (id? click-id))
    (refuse! :invalid-existing-click-id))
  (let [root-file (.getCanonicalFile (io/file root))
        manifest (parse-one manifest-text)
        manifest-sha256 (digest/sha256 manifest-text)
        matches
        (keep (fn [trial]
                (when-let [started (some-> (read-event
                                            (event-file root-file (:ordinal trial) :started)
                                            :wm/run4-series-started-v1)
                                           (event-identity! trial))]
                  (when-not (started-event? started manifest-sha256 manifest trial)
                    (refuse! :invalid-persisted-started {:ordinal (:ordinal trial)}))
                  (when (= click-id (:click-id started)) (:ordinal trial))))
              (:trials manifest))]
    (when-not (= 1 (count matches))
      (refuse! :existing-start-required))
    (first matches)))

(defn read-lifecycle!
  "Read and validate the controller's durable lifecycle without advancing it.
  PREPARED-BY-ORDINAL contains the already trusted/preflighted trial values.
  Busy and predecessor-stop markers require their durable admission joins."
  [root manifest-text prepared-by-ordinal]
  (when-not (and (string? root) (map? prepared-by-ordinal))
    (refuse! :invalid-lifecycle-input))
  (let [root-file (.getCanonicalFile (io/file root))
        key (.getPath root-file)
        manifest (parse-one manifest-text)
        manifest-sha256 (digest/sha256 manifest-text)
        open (read-event (io/file root-file "series.edn") :wm/run4-series-open-v1)]
    (when-not (and open
                   (= {:schema :wm/run4-series-open-v1
                       :series-id (:series-id manifest)
                       :manifest-sha256 manifest-sha256
                       :trial-count (count (:trials manifest))}
                      open))
      (refuse! :series-open-conflict))
    {:schema :wm/run4-series-lifecycle-view-v1
     :series-id (:series-id manifest)
     :manifest-sha256 manifest-sha256
     :trials
     (loop [remaining (:trials manifest) unsafe-predecessor? false rows []]
       (if-let [trial (first remaining)]
         (let [ordinal (:ordinal trial)
               prepared-trial (get prepared-by-ordinal ordinal)
               started (some-> (read-event (event-file root-file ordinal :started)
                                           :wm/run4-series-started-v1)
                               (event-identity! trial))
               terminal (some-> (read-event (event-file root-file ordinal :terminal)
                                            :wm/run4-series-terminal-v1)
                                (event-identity! trial))]
           (when-not prepared-trial
             (refuse! :missing-prepared-lifecycle-trial {:ordinal ordinal}))
           (when (and started
                      (not (started-event? started manifest-sha256 manifest trial)))
             (refuse! :invalid-persisted-started {:ordinal ordinal}))
           (when (and terminal
                      (not (terminal-event? terminal manifest-sha256 manifest trial)))
             (refuse! :invalid-persisted-terminal {:ordinal ordinal}))
           (when started (started-admission! key prepared-trial started ordinal))
           (when terminal
             (if (= :prior-infrastructure-stop (:reason terminal))
               (when-not (and unsafe-predecessor? (nil? started))
                 (refuse! :orphan-prior-stop-marker {:ordinal ordinal}))
               (terminal-lifecycle! key prepared-trial started terminal ordinal)))
           (recur (next remaining)
                  (or unsafe-predecessor?
                      (and terminal (= :unsafe (:infrastructure terminal))
                           (not= :prior-infrastructure-stop (:reason terminal))))
                  (conj rows {:ordinal ordinal :trial trial
                              :started started :terminal terminal})))
         rows))}))
