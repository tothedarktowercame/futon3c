(ns futon3c.agents.claude-platform
  "Stateless Claude Platform invoke functions for bounded Agency readers.

   This is deliberately not a Claude Code compatibility layer.  馬 and 驴
   receive one prompt and return one text result; no conversation is carried
   between calls.  Every successful charge is appended to a JSONL ledger."
  (:require [cheshire.core :as json]
            [futon3c.util.http-client :as http-client]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.net URI]
           [java.net.http HttpRequest HttpRequest$BodyPublishers
            HttpResponse$BodyHandlers]
           [java.nio.file Files LinkOption Paths]
           [java.nio.file.attribute PosixFilePermission]
           [java.time Instant]
           [java.util UUID]))

(def default-url "https://api.anthropic.com/v1/messages")
(def default-key-file "~/.joe-claude-api-key")
(def default-ledger "~/.local/state/futon3c/claude-platform.jsonl")

(def prices
  {"claude-haiku-5-5" {:input 0.10 :output 0.50}
   "claude-sonnet-5-5" {:input 2.00 :output 10.00}})

(def reader-profiles
  ;; 馬's occurrence reader returns strict JSON. With Sonnet 5.5's default
  ;; adaptive thinking, thinking took 700-1,520 of its 2,048 output tokens
  ;; (ledger, 2026-11-18), so replies were cut off or had no text block.
  ;; {:type "between_tools"} is Sonnet 5.5's thinking-off setting
  ;; ({:type "disabled"} is a 400); probe: end_turn, 0 thinking tokens,
  ;; complete array.
;; 2026-11-18 03:19: with thinking off, 8 of 79 馬 batch replies still
  ;; hit 2,048 output tokens (three patterns x two windows x four parts with
  ;; quotes; median 836) and were cut off. 4,096 holds them; the per-call
  ;; preflight bound (UTF-8 bytes + max output) rises to fit, actual worst
  ;; case ~7k in + 4k out = $0.054.
  {"馬-sonnet" {:model "claude-sonnet-5-5" :max-tokens 4096 :max-usd 0.12
               :thinking {:type "between_tools"}}
   "驴-haiku" {:model "claude-haiku-5-5" :max-tokens 4096 :max-usd 0.02}})

(defn- expand-home [path]
  (str/replace-first (str path) #"^~" (System/getProperty "user.home")))

(defn read-api-key
  "Read a nonempty API key, refusing a group/world-accessible POSIX file."
  [path]
  (let [p (Paths/get (expand-home path) (make-array String 0))
        perms (try (Files/getPosixFilePermissions p (make-array LinkOption 0))
                   (catch UnsupportedOperationException _ nil))
        unsafe #{PosixFilePermission/GROUP_READ PosixFilePermission/GROUP_WRITE
                 PosixFilePermission/GROUP_EXECUTE PosixFilePermission/OTHERS_READ
                 PosixFilePermission/OTHERS_WRITE PosixFilePermission/OTHERS_EXECUTE}]
    (when (and perms (some #(contains? unsafe %) perms))
      (throw (ex-info "Claude Platform key file is group/world accessible"
                      {:path (str p)})))
    (let [key (str/trim (slurp (str p)))]
      (when (str/blank? key)
        (throw (ex-info "Claude Platform key file is empty" {:path (str p)})))
      key)))

(defn usage-cost
  [model usage]
  (let [{:keys [input output]} (or (get prices model)
                                   (throw (ex-info "No Claude Platform price table"
                                                   {:model model})))]
    (/ (+ (* (long (or (:input_tokens usage) 0)) input)
          (* (long (or (:output_tokens usage) 0)) output))
       1000000.0)))

(defn conservative-cost
  "UTF-8 bytes upper-bound input tokens; MAX-TOKENS bounds output tokens."
  [model prompt max-tokens]
  (let [{:keys [input output]} (or (get prices model)
                                   (throw (ex-info "No Claude Platform price table"
                                                   {:model model})))]
    (/ (+ (* (alength (.getBytes (str prompt) "UTF-8")) input)
          (* max-tokens output))
       1000000.0)))

(defn provider-refusal
  "Classify a provider response, including status embedded in a CLI error.
   Never forward the provider's raw credential diagnostic."
  [status message]
  (let [message (str message)
        status (or (when (integer? status) status)
                   (when (string? status) (parse-long status))
                   (some-> (re-find #"(?i)(?:HTTP|API Error:|status(?: code)?[:=]?)\s*(\d{3})\b"
                                    message)
                           second parse-long))
        invalid-key? (re-find #"(?i)(?:invalid|expired|revoked|incorrect|missing) (?:x-)?api[-_ ]key|(?:x-)?api[-_ ]key (?:is )?(?:invalid|expired|revoked|incorrect|missing)"
                              message)]
    (cond
      (or (= 401 status) (and (= 403 status)
                              (or invalid-key? (re-find #"(?i)\binvalid key\b" message)))
          (and (nil? status) invalid-key?))
      {:error/code :provider/auth :status status
       :message (str "Claude Platform refused the API key"
                     (when status (str " (HTTP " status ")")))}

      (or (contains? #{500 502 503 504 529} status)
          (and (nil? status)
               (re-find #"(?i)unable to connect to (?:the )?API|ECONNREFUSED|ENOTFOUND|EHOSTUNREACH|ENETUNREACH"
                        message)))
      {:error/code :provider/unreachable :status status
       :message (str "Claude Platform unavailable"
                     (when status (str " (HTTP " status ")")))})))

(defn cli-failure
  "Decode a failed stateless Claude CLI invocation. Its result event is on
   stdout, even when stderr is empty."
  [exit stderr event]
  (let [message (or (when (and (:is_error event) (string? (:result event)))
                      (not-empty (:result event)))
                    (when (sequential? (:errors event)) (first (:errors event)))
                    (get-in event [:error :message])
                    (when (string? (:error event)) (:error event))
                    (not-empty (str/trim (str stderr))))
        status (or (:api_error_status event) (:status_code event) (:status event)
                   (get-in event [:error :status]))
        refusal (provider-refusal status message)]
    (if refusal
      {:error (:message refusal) :error-data (dissoc refusal :message)}
      {:error (or message (str "Claude Platform CLI exited with status " exit))})))

(defn call!
  [{:keys [api-key model prompt max-tokens url thinking]
    :or {url default-url}}]
  (let [body (json/generate-string
              (cond-> {:model model :max_tokens max-tokens
                       :messages [{:role "user" :content (str prompt)}]}
                thinking (assoc :thinking thinking)))
        req (-> (HttpRequest/newBuilder (URI/create url))
                (.header "content-type" "application/json")
                (.header "x-api-key" api-key)
                (.header "anthropic-version" "2023-06-01")
                (.POST (HttpRequest$BodyPublishers/ofString body))
                (.build))
        response (try
                   (.send (http-client/shared) req (HttpResponse$BodyHandlers/ofString))
                   (catch java.io.IOException e
                     (throw (ex-info "Claude Platform unavailable"
                                     {:error/code :provider/unreachable} e))))
        status (.statusCode response)
        parsed (if (<= 200 status 299)
                 (json/parse-string (.body response) true)
                 (try (json/parse-string (.body response) true)
                      (catch com.fasterxml.jackson.core.JsonProcessingException _ nil)))]
    (when-not (<= 200 status 299)
      ;; A rate limit or an exhausted credit balance is the provider's quota:
      ;; type it so whistle callers fail over (E-usage-hacking-handoffs,
      ;; 2026-12-30: 539 馬 readings were lost as untyped "request failed").
      (let [message (str (get-in parsed [:error :message]))
            refusal (provider-refusal status message)
            quota? (or (= 429 status)
                       (= "rate_limit_error" (get-in parsed [:error :type]))
                       (re-find #"(?i)credit balance|billing|spend limit" message))]
        (if refusal
          (throw (ex-info (:message refusal) (dissoc refusal :message)))
          (throw (ex-info (str "Claude Platform request failed (HTTP " status
                               (when-not (str/blank? message) (str ": " message)) ")")
                          (cond-> {:status status :body parsed}
                            quota? (assoc :error/code :provider/quota)))))))
    {:text (->> (:content parsed)
                (filter #(= "text" (:type %)))
                (map :text)
                (apply str))
     :stop-reason (:stop_reason parsed)
     :content-block-types (mapv :type (:content parsed))
     :http-status (.statusCode response)
     :usage (:usage parsed)
     :model (:model parsed)
     :request-id (some-> response .headers (.firstValue "request-id") (.orElse nil))}))

(defn record-receipt! [path receipt]
  (let [f (io/file (expand-home path))]
    (.mkdirs (.getParentFile f))
    (locking record-receipt!
      (spit f (str (json/generate-string receipt) "\n") :append true))))

(defn- current-month [] (subs (str (Instant/now)) 0 7))

(defn ledger-month-cost
  "Sum valid receipts in PATH for the current UTC month."
  [path]
  (let [f (io/file (expand-home path))
        month (current-month)]
    (if-not (.isFile f)
      0.0
      (with-open [reader (io/reader f)]
        (reduce (fn [total line]
                  (try
                    (let [row (json/parse-string line true)]
                      (if (str/starts-with? (str (:at row)) month)
                        (+ total (double (or (:cost-usd row) 0.0)))
                        total))
                    (catch Throwable _ total)))
                0.0 (line-seq reader))))))

(defn make-invoke-fn
  "Create a stateless Agency invoke function.

   `max-usd` is a hard per-call preflight bound. `call-fn` is injectable so
   the exact overspend and malformed-response cases can be tested without a
   network stub."
  [{:keys [agent-id model key-file ledger max-tokens max-usd monthly-limit-usd call-fn
           thinking]
    :or {agent-id "claude-platform" model "claude-sonnet-5-5"
         key-file default-key-file ledger default-ledger max-tokens 2048
         max-usd 0.25 monthly-limit-usd 200.0 call-fn call!}}]
  (let [month-spend (atom (ledger-month-cost ledger))
        ;; The month the total above belongs to. Until 2026-12-07 the total was
        ;; read once, here, and never again: functions created in November kept
        ;; November's $200 into December, and 馬 and 驴 refused every call from
        ;; 12-01 until the JVM restarted on 12-07 (the ledger shows no charge
        ;; for either seat on those days, and December's real spend was under
        ;; $47). When the month changes, re-read the ledger for the new month.
        spend-month (atom (current-month))]
    (fn [prompt _session-id & _]
      (let [reserved (atom 0.0)]
        (try
          (let [month (current-month)]
            (when (not= month @spend-month)
              (locking spend-month
                (when (not= month @spend-month)
                  (reset! month-spend (ledger-month-cost ledger))
                  (reset! spend-month month)))))
          (let [bound (conservative-cost model prompt max-tokens)]
        (when (> bound max-usd)
          (throw (ex-info "Claude Platform request exceeds per-call budget"
                          {:failure-kind "model/budget"
                           :bound-usd bound :max-usd max-usd})))
        (let [new-total (swap! month-spend + bound)]
          (reset! reserved bound)
          (when (> new-total monthly-limit-usd)
            (swap! month-spend - bound)
            (reset! reserved 0.0)
            (throw (ex-info "Claude Platform monthly budget exhausted"
                            {:error/code :provider/quota
                             :reserved-total-usd new-total
                             :monthly-limit-usd monthly-limit-usd}))))
        (let [started (System/nanoTime)
              response (call-fn {:api-key (read-api-key key-file) :model model
                                 :prompt prompt :max-tokens max-tokens
                                 :thinking thinking})
              text (str (:text response))
              cost (usage-cost model (:usage response))
              sid (str "platform-" (UUID/randomUUID))
              receipt {:schema "claude-platform-invoke.v1" :at (str (Instant/now))
                       :agent-id agent-id :model model :request-id (:request-id response)
                       :usage (:usage response) :cost-usd cost
                       :elapsed-ms (long (/ (- (System/nanoTime) started) 1000000))}]
          (when (str/blank? text)
            (throw (ex-info "Claude Platform response contained no text"
                            {:failure-kind "model/empty-response"
                             :http_status (:http-status response)
                             :stop_reason (:stop-reason response)
                             :content_block_types (:content-block-types response)
                             :usage (:usage response)})))
          (swap! month-spend + (- cost bound))
          (reset! reserved 0.0)
          (record-receipt! ledger receipt)
          {:result text :session-id sid :usage (:usage response)
           :cost-usd cost :request-id (:request-id response)}))
          (catch Throwable t
            (when (pos? @reserved)
              (swap! month-spend - @reserved))
            {:result nil :session-id nil :error (.getMessage t)
             :failure-kind (:failure-kind (ex-data t))
             :error-data (ex-data t)}))))))

(defn make-reader-invoke-fn
  "Construct one of the two approved bounded readers. Caller options may
   lower budgets or select a ledger, but may not silently change the model."
  [{:keys [agent-id model] :as opts}]
  (let [profile (or (get reader-profiles agent-id)
                    (throw (ex-info "No Claude Platform reader profile"
                                    {:agent-id agent-id})))]
    (when (and model (not= model (:model profile)))
      (throw (ex-info "Claude Platform reader model conflicts with its profile"
                      {:agent-id agent-id :model model
                       :required-model (:model profile)})))
    (make-invoke-fn (merge profile opts))))
