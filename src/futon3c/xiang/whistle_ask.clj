(ns futon3c.xiang.whistle-ask
  "One typed, bounded HTTP boundary for animal model whistles."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.agents.zai-api :as zai])
  (:import [java.net SocketTimeoutException]))

(def failure-kinds
  #{"model/quota" "model/timeout" "model/http" "model/parse"
    "model/budget" "model/empty-response" "model/truncated-reply"
    "model/error" "model/no-reader" "model/unparsed-reply"})

(def ^:dynamic *whistle-url* "http://127.0.0.1:7070/api/alpha/whistle")
(def ^:dynamic *whistle-read-slack-ms* 15000)

(defn model-failure
  ([kind]
   {:failure_kind (if (contains? failure-kinds kind) kind "model/error")})
  ([kind http-status error]
   {:failure_kind (if (contains? failure-kinds kind) kind "model/error")
    :http_status http-status :error error})
  ([kind http-status error details]
   (merge (model-failure kind http-status error) details)))

(defn- post! [{:keys [seat prompt timeout-ms caller]}]
  (let [conn (doto ^java.net.HttpURLConnection
                (.openConnection (java.net.URL. *whistle-url*))
                 (.setRequestMethod "POST")
                 (.setDoOutput true)
                 (.setConnectTimeout 5000)
                 (.setReadTimeout (int (+ (or timeout-ms 60000) *whistle-read-slack-ms*)))
                 (.setRequestProperty "Content-Type" "application/json"))]
    (with-open [w (io/writer (.getOutputStream conn))]
      (.write w (json/generate-string {:agent-id seat :prompt prompt
                                       :timeout-ms (or timeout-ms 60000)
                                       :caller caller})))
    (let [status (.getResponseCode conn)
          stream (if (<= 200 status 299) (.getInputStream conn) (.getErrorStream conn))
          raw (if stream (slurp stream) "")
          body (try (json/parse-string raw true) (catch Throwable _ ::invalid-json))]
      {:status status :body body})))

(defn- ask-one
  [request]
  (try
    (let [{:keys [status body]} (post! request)]
      (cond
        (= status 429)
        (model-failure "model/quota" status
                       (when-not (= ::invalid-json body)
                         (some-> (or (:error body) (:message body)) str)))

        (and (= ::invalid-json body) (not (<= 200 status 299)))
        (model-failure "model/http" status "non-JSON HTTP failure")

        (= ::invalid-json body)
        (model-failure "model/parse" status "invalid JSON response")

        (and (<= 200 status 299) (:ok body) (some? (:response body)))
        (str (:response body))

        :else
        (let [typed (some-> (or (:failure-kind body) (:failure_kind body)) str
                            (str/replace-first #"^:" ""))
              error (some-> (or (:error body) (:message body)) str)
              error-data (or (:error-data body) (:error_data body))
              code (some-> (or (:error/code error-data) (:code error-data)) str
                           (str/replace-first #"^:" ""))
              kind (cond
                     (or (= code "provider/quota")
                         (re-find #"(?i)Claude Platform monthly budget exhausted" (or error "")))
                     "model/quota"
                     (contains? #{"model/budget" "model/empty-response"} typed) typed
                     (= typed "provider/quota") "model/quota"
                     (contains? #{"timeout" "provider/timeout"} typed) "model/timeout"
                     (= "timeout" error) "model/timeout"
                     (re-find #"(?i)quota|rate[ ._-]?limit|HTTP 429" (or error "")) "model/quota"
                     :else "model/http")]
          (model-failure kind status error
                         (when (map? error-data)
                           {:diagnostics (select-keys error-data
                                                      [:http_status :stop_reason :content_block_types
                                                       :usage :bound-usd :max-usd])})))))
    (catch SocketTimeoutException e
      (model-failure "model/timeout" nil (.getMessage e)))
    (catch Throwable e
      (model-failure "model/error" nil (.getMessage e)))))

(def ^:dynamic *fallbacks* {"驴-haiku" ["驴-1"] "馬-sonnet" ["馬-1"]})
(def ^:dynamic *now-ms* #(System/currentTimeMillis))
(defonce ^:dynamic *benches* (atom {}))

(defn- bench-ms []
  (let [minutes (some-> (or (System/getProperty "FUTON3C_CIRCUS_BENCH_MINUTES")
                            (System/getenv "FUTON3C_CIRCUS_BENCH_MINUTES"))
                        parse-long)]
    (* 60000 (if (and minutes (not (neg? minutes))) minutes 60))))

(defn- bench! [caller seat fallback]
  (let [until (+ (*now-ms*) (bench-ms))]
    (swap! *benches* assoc seat until)
    (println "[circus] bench" "caller" caller "seat" seat "fallback" fallback "until-ms" until)))

(defn- fallback-prompt [prompt caller seat primary]
  (if (zai/parse-requisition prompt)
    prompt
    (str "Requisition: M-pattern-donkey — " caller " on fallback seat " seat
         " (primary " primary " benched)\n" prompt)))

(defn ask-served
  "Return the reply or typed failure with the seat actually tried. A routed
   call tries each available seat once, moving on only after provider quota.
   :fallbacks may override the route map or supply an ordered list for this
   call. If no seat is tried, :seat is nil."
  [{:keys [seat prompt caller fallbacks] :as request}]
  (let [routes (or fallbacks *fallbacks*)
        alternates (if (map? routes) (get routes seat) routes)]
    (if-not (seq alternates)
      {:result (ask-one request) :seat seat :failover? false}
      (loop [candidates (distinct (cons seat alternates))
             last-attempt nil]
        (if-let [chosen (first candidates)]
          (let [remaining (next candidates)]
            (if (< (*now-ms*) (get @*benches* chosen 0))
              (recur remaining last-attempt)
              (let [fallback? (not= seat chosen)
                    request* (if fallback?
                               (assoc request :seat chosen
                                      :prompt (fallback-prompt prompt caller chosen seat))
                               request)
                    _ (when fallback?
                        (println "[circus] failover" "caller" caller "seat" seat "fallback" chosen))
                    result (ask-one request*)
                    served {:result result :seat chosen :failover? fallback?}]
                (if (= "model/quota" (:failure_kind result))
                  (do (bench! caller chosen (first remaining))
                      (recur remaining served))
                  served))))
          (or last-attempt
              {:result (model-failure "model/quota" nil "All routed seats are benched")
               :seat nil :failover? false}))))))

(defn ask
  "Return only the response string or typed failure map."
  [request]
  (:result (ask-served request)))

(defn call-reader
  "Keep injected readers that return bare text or failures compatible with
   production readers that also report the serving seat."
  [reader request]
  (let [reply (reader request)]
    (if (and (map? reply) (contains? reply :result))
      reply
      {:result reply :seat (:seat request)})))
