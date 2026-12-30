(ns futon3c.wm.run4-attempt-admission
  "Read immutable RUN4 reservations and click results."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon2.aif.c-fold-config :as digest]))

(defn- safe-id? [value]
  (and (string? value)
       (boolean (re-matches #"[A-Za-z0-9][A-Za-z0-9._-]{0,127}" value))))

(defn- valid-casting? [casting]
  (and (map? casting)
       (every? #(and (string? %) (not (str/blank? %)))
               ((juxt :author :reviewer :repair-reviewer) casting))
       (not= (:author casting) (:reviewer casting))))

(defn- valid-identity? [identity]
  (and (map? identity)
       (or (string? (:series-id identity)) (keyword? (:series-id identity)))
       (or (string? (:trial-id identity)) (keyword? (:trial-id identity)))
       (string? (:pin-sha256 identity))
       (boolean (re-matches #"[0-9a-f]{64}" (:pin-sha256 identity)))
       (valid-casting? (:casting identity))))

(defn- content-digest [identity]
  (digest/sha256 (pr-str [(:series-id identity) (:trial-id identity)
                          (:pin-sha256 identity) (:casting identity)])))

(defn- parse-one [file]
  (try
    (with-open [reader (java.io.PushbackReader. (io/reader file))]
      (let [value (edn/read {:eof ::empty} reader)]
        (when (= ::empty value)
          (throw (ex-info "empty artifact" {})))
        (when-not (= ::end (edn/read {:eof ::end} reader))
          (throw (ex-info "trailing artifact form" {})))
        value))
    (catch Throwable cause
      (throw (ex-info "RUN4 admission artifact corrupt"
                      {:error :run4-attempt-state-corrupt :status 409
                       :path (.getAbsolutePath file)} cause)))))

(defn- reservation-valid? [value]
  (and (map? value)
       (= :wm/run4-attempt-reservation-v1 (:schema value))
       (safe-id? (:attempt-id value))
       (valid-identity? (:identity value))
       (= (content-digest (:identity value)) (:content-sha256 value))))

(defn- click-shape? [click]
  (and (map? click)
       (or (and (string? (:click-id click))
                (not (str/blank? (:click-id click)))
                (string? (:started-at click))
                (try (java.time.Instant/parse (:started-at click)) true
                     (catch Throwable _ false))
                (not (contains? click :rejected)))
           (and (= :already-running (:rejected click))
                (string? (:click-id click))
                (not (str/blank? (:click-id click)))
                (not (contains? click :started-at))))))

(defn- result-valid? [value attempt-id]
  (and (map? value)
       (= :wm/run4-attempt-click-result-v1 (:schema value))
       (= attempt-id (:attempt-id value))
       (click-shape? (:click value))))

(defn- read-artifact [file valid?]
  (cond
    (not (.exists file)) nil
    (not (.isFile file))
    (throw (ex-info "RUN4 admission artifact is not a file"
                    {:error :run4-attempt-state-corrupt :status 409
                     :path (.getAbsolutePath file)}))
    :else
    (let [value (parse-one file)]
      (when-not (valid? value)
        (throw (ex-info "RUN4 admission artifact schema invalid"
                        {:error :run4-attempt-state-corrupt :status 409
                         :path (.getAbsolutePath file)})))
      value)))

(defn- canonical-root [root]
  (when-not (and (string? root) (not (str/blank? root)))
    (throw (ex-info "RUN4 admission root invalid"
                    {:error :run4-admission-root-invalid :status 500})))
  (let [file (.getCanonicalFile (io/file root))]
    (when-not (.isDirectory file)
      (throw (ex-info "RUN4 admission root unavailable"
                      {:error :run4-admission-root-invalid :status 500})))
    file))

(defn- projection [reservation result duplicate?]
  (cond-> {:schema :wm/run4-attempt-admission-status-v1
           :attempt-id (:attempt-id reservation)
           :identity (:identity reservation)
           :content-sha256 (:content-sha256 reservation)
           :duplicate? duplicate?}
    result (assoc :state (if (= :already-running (get-in result [:click :rejected]))
                           :busy-rejected
                           :click-recorded)
                  :result result)
    (nil? result) (assoc :state :reconciliation-required
                         :reason :reservation-exists-without-durable-click-result)))

(defn- reservation-for [{:keys [attempt-id identity]}]
  (when-not (and (safe-id? attempt-id) (valid-identity? identity))
    (throw (ex-info "RUN4 attempt admission refused"
                    {:error :run4-attempt-identity-invalid :status 403})))
  {:schema :wm/run4-attempt-reservation-v1
   :attempt-id attempt-id :identity identity
   :content-sha256 (content-digest identity)})

(defn- existing-result [dir {:keys [attempt-id] :as reservation}]
  (let [existing (read-artifact (io/file dir "reservation.edn") reservation-valid?)
        result (when existing
                 (read-artifact (io/file dir "click-result.edn")
                                #(result-valid? % attempt-id)))]
    (when-not existing
      (throw (ex-info "RUN4 orphan attempt directory"
                      {:error :run4-attempt-state-corrupt :status 409
                       :path (.getAbsolutePath dir)})))
    (if (= reservation existing)
      {:ok true :new? false :admission (projection existing result true)}
      {:ok false :status 409 :error :run4-attempt-content-conflict
       :attempt-id attempt-id})))

(defn read-existing!
  "Read immutable admission artifacts without taking a write lock or reserving."
  [root request]
  (let [reservation (reservation-for request)]
    (existing-result (io/file (canonical-root root) (:attempt-id reservation))
                     reservation)))
