(ns futon3c.xiang.whistle-ask
  "One typed, bounded HTTP boundary for animal model whistles."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.agents.claude-platform :as platform]
            [futon3c.agents.zai-api :as zai])
  (:import [java.net ConnectException NoRouteToHostException SocketTimeoutException UnknownHostException]))

(def failure-kinds
  #{"model/quota" "model/auth" "model/unreachable" "model/agent-not-found"
    "model/timeout" "model/http" "model/parse"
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
        (= status 401)
        (model-failure "model/auth" status (:message (platform/provider-refusal status nil)))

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
              error (some-> (or (:error body) (:err body) (:message body)) str)
              error-data (or (:error-data body) (:error_data body))
              code (some-> (or (:error/code error-data) (:code error-data)) str
                           (str/replace-first #"^:" ""))
              refusal (platform/provider-refusal
                       (or (:status error-data) (when (= status 403) status))
                       error)
              kind (cond
                     (contains? #{"model/budget" "model/empty-response" "model/parse"} typed) typed
                     (and (= status 404)
                          (re-find #"(?i)agent-not-found|Agent not registered" (or error "")))
                     "model/agent-not-found"
                     (or (= code "provider/auth") (= typed "provider/auth")
                         (= :provider/auth (:error/code refusal))) "model/auth"
                     (or (= code "provider/unreachable") (= typed "provider/unreachable")
                         (= :provider/unreachable (:error/code refusal))) "model/unreachable"
                     (or (= code "provider/quota")
                         (re-find #"(?i)Claude Platform monthly budget exhausted" (or error "")))
                     "model/quota"
                     (contains? #{"model/auth" "model/unreachable"} typed) typed
                     (= typed "provider/quota") "model/quota"
                     (contains? #{"timeout" "provider/timeout"} typed) "model/timeout"
                     (= "timeout" error) "model/timeout"
                     (re-find #"(?i)quota|rate[ ._-]?limit|HTTP 429" (or error "")) "model/quota"
                     :else "model/http")]
          (model-failure kind status (if (contains? #{"model/auth" "model/unreachable"} kind)
                                       (or (:message refusal) error)
                                       error)
                         (when (map? error-data)
                           {:diagnostics (select-keys error-data
                                                      [:http_status :stop_reason :content_block_types
                                                       :usage :bound-usd :max-usd])})))))
    (catch SocketTimeoutException e
      (model-failure "model/timeout" nil (.getMessage e)))
    (catch java.io.IOException e
      (if (or (instance? ConnectException e) (instance? NoRouteToHostException e)
              (instance? UnknownHostException e))
        (model-failure "model/unreachable" nil "Whistle endpoint unreachable")
        (model-failure "model/error" nil (.getMessage e))))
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

(defn- active-bench [benches seat now]
  ;; A running JVM may still hold the previous expiry-only entries.
  (let [entry (get benches seat)
        until (if (number? entry) entry (:until-ms entry))]
    (when (and until (< now until)) entry)))

(defn- bench! [caller seat fallback result]
  (let [now (*now-ms*)
        until (+ now (bench-ms))
        [old _] (swap-vals! *benches*
                            #(if (active-bench % seat now) %
                               (assoc % seat {:until-ms until :failure result})))]
    (when-not (active-bench old seat now)
      (println "[circus] bench" "caller" caller "seat" seat "fallback" fallback
               "until-ms" until (:failure_kind result)
               (str/replace (str (:error result)) #"[\r\n]+" " ")))))

(defn- fallback-prompt [prompt caller seat primary]
  (if (zai/parse-requisition prompt)
    prompt
    (str "Requisition: M-pattern-donkey — " caller " on fallback seat " seat
         " (primary " primary " benched)\n" prompt)))

(defn ask-served
  "Return the reply or typed failure with the seat actually tried. A routed
   call tries each available seat once, moving on after a provider refusal,
   an unreachable provider or a missing seat.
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
            (if (active-bench @*benches* chosen (*now-ms*))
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
                (case (:failure_kind result)
                  ("model/quota" "model/auth" "model/unreachable")
                  (do (bench! caller chosen (first remaining) result)
                      (recur remaining served))
                  "model/agent-not-found"
                  (do (println "[circus] skip unregistered seat" chosen)
                      (recur remaining served))
                  served))))
          (or last-attempt
              {:result (or (some #(when-let [failure (:failure (get @*benches* %))]
                                   (when-not (= "model/quota" (:failure_kind failure)) failure))
                                 (cons seat alternates))
                           (model-failure "model/quota" nil "All routed seats are benched"))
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
