(ns futon3c.wm.run4-trusted-entry
  "Server-owned authentication for RUN4 history readers."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.wm.run4-historical-action :as historical-action])
  (:import [java.security MessageDigest]))

(def casting-keys [:author :reviewer :repair-reviewer])

(defn- refuse [code & [data]]
  (merge {:ok false :status 403 :error code} data))

(defn- secure= [a b]
  (and (string? a) (string? b)
       (MessageDigest/isEqual (.getBytes a "UTF-8") (.getBytes b "UTF-8"))))

(defn- credential? [value]
  (and (string? value) (boolean (re-matches #"[0-9a-f]{64}" value))))

(defn- casting? [value]
  (and (map? value)
       (every? #(and (string? %) (not (str/blank? %)))
               (map value casting-keys))
       (not= (:author value) (:reviewer value))))

(defn- relative-ref? [value]
  (and (string? value) (not (str/blank? value))
       (not (.isAbsolute (io/file value)))))

(defn- file-authority? [root allowlist]
  (and (string? root) (not (str/blank? root))
       (.isDirectory (io/file root))
       (set? allowlist) (seq allowlist) (every? relative-ref? allowlist)))

(defn- config-error [cfg]
  (cond
    (not (true? (:enabled? cfg))) :run4-credential-configuration-invalid
    (not= "Joe" (:operator cfg)) :run4-credential-configuration-invalid
    (not (credential? (:bearer-token cfg))) :run4-credential-configuration-invalid
    (not (casting? (:casting cfg))) :run4-casting-configuration-invalid
    (not (and (fn? (:resolve-mission cfg))
              (fn? (:action-admissible? cfg)))) :run4-port-configuration-invalid
    (not= (contains? cfg :execution-cohort)
          (contains? cfg :cohort-preflight!)) :run4-execution-cohort-invalid
    (not (and (file-authority? (:pin-root cfg) (:pin-allowlist cfg))
              (file-authority? (:source-root cfg) (:source-allowlist cfg))))
    :run4-file-authority-invalid
    (not (and (string? (:admission-root cfg))
              (.isDirectory (io/file (:admission-root cfg)))))
    :run4-admission-configuration-invalid
    (and (contains? cfg :historical-action)
         (try (historical-action/runner-ports (:historical-action cfg)) false
              (catch Throwable _ true)))
    :run4-historical-action-configuration-invalid
    :else nil))

(defn- bearer-token [headers]
  (let [header (get headers "authorization")]
    (when (string? header)
      (second (re-matches #"Bearer ([0-9a-f]{64})" header)))))

(defn authenticate
  "Authenticate a server-configured RUN4 principal without reading task or
  evidence files. Intended for read-only historical report endpoints."
  [server-config headers]
  (let [cfg (:run4 server-config)]
    (cond
      (not (map? cfg)) (refuse :run4-disabled)
      (config-error cfg) (refuse (config-error cfg))
      (not (secure= (:bearer-token cfg) (bearer-token headers)))
      (refuse :run4-authentication-failed)
      :else {:ok true :principal "Joe" :boundary :trusted-serving-context})))
