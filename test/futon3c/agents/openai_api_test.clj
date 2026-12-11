(ns futon3c.agents.openai-api-test
  "OpenAI shares zai-api's agent loop, so what needs proving is the provider
   seam: the endpoint, the model, the session-id prefix, the key resolver,
   the sampling block — and the output-budget field NAME, because GPT-5 chat
   models 400 on max_tokens and require max_completion_tokens."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [futon3c.agents.openai-api :as openai]
            [futon3c.agents.zai-api :as zai])
  (:import [java.net.http HttpRequest HttpResponse]
           [java.nio ByteBuffer]
           [java.util.concurrent CountDownLatch TimeUnit Flow$Subscriber]))

(defn- text-response [text]
  {:choices [{:message {:role "assistant" :content text}}]})

(defn- make-invoke [opts]
  (openai/make-invoke-fn
   (merge {:agent-id "openai-test"
           :api-key "test-key"
           :initial-session-id "openai-sid-test"
           :evidence-store (atom {:entries {} :order []})
           :memory-mode :none
           :cwd "/tmp"}
          opts)))

(def ^:private requisition
  "Optional since 2026-12-11: openai seats are NOT requisition-gated (Joe:
   the gate is Kimi's quota rule; an openai lane must take plain calls). A
   Requisition line is still accepted, so prompts may keep carrying one."
  "Requisition: M-autoclock-in — openai-api-test\n\n")

(defn- capture-opts
  "Run one turn and return the opts map zai-api handed to chat!."
  [invoke]
  (let [seen (atom nil)]
    (with-redefs [zai/chat! (fn [_client opts _messages]
                              (reset! seen opts)
                              (text-response "done"))]
      (invoke (str requisition "work") nil))
    @seen))

(deftest openai-turns-address-the-openai-platform-endpoint
  (let [opts (capture-opts (make-invoke {}))]
    (is (= openai/default-base-url (:base-url opts)))
    (is (= openai/default-model (:model opts)))
    (is (= "OPENAI" (:env-prefix opts)))))

(deftest openai-names-its-output-budget-max-completion-tokens
  ;; The bad case this guards: zai-api's default field name :max_tokens is
  ;; rejected by GPT-5 chat models with "Unsupported parameter". The shim
  ;; must route through the field-name seam.
  (let [opts (capture-opts (make-invoke {}))]
    (is (= :max_completion_tokens (:output-budget-key opts)))))

(deftest openai-uses-chat-completions-tool-compatible-sampling
  (let [opts (capture-opts (make-invoke {}))]
    (is (nil? (get-in opts [:sampling :temperature])))
    (is (contains? (:sampling opts) :temperature))
    (is (nil? (get-in opts [:sampling :thinking])))
    (is (= "medium" (get-in opts [:sampling :reasoning-effort])))))

(deftest model-selects-its-compatible-api-style
  (is (true? (openai/responses-model? "gpt-6.2-sol")))
  (is (true? (openai/responses-model? "gpt-6.2-astra")))
  (is (true? (openai/responses-model? "gpt-6.1-terra")))
  (is (false? (openai/responses-model? "gpt-5-mini")))
  (is (= :responses (:api-style (capture-opts (make-invoke {})))))
  (is (= :chat-completions
         (:api-style (capture-opts (make-invoke {:model "gpt-5-mini"}))))))

(deftest caller-supplied-model-wins-over-the-openai-default
  (let [opts (capture-opts (make-invoke {:model "gpt-5"}))]
    (is (= "gpt-5" (:model opts)))))

(deftest caller-can-switch-vision-off
  (is (true? (:vision? (capture-opts (make-invoke {})))))
  (is (false? (:vision? (capture-opts (make-invoke {:vision? false}))))))

(deftest fresh-openai-sessions-are-prefixed-openai
  (let [session-id (atom "openai-old")
        invoke (make-invoke {:initial-session-id "openai-old"
                             :session-id-atom session-id})]
    (with-redefs [zai/chat! (fn [_ _ _] (text-response "done"))]
      (let [first-result (invoke (str requisition "first") nil)]
        (reset! session-id nil)
        (let [second-result (invoke (str requisition "second") nil)]
          (is (= "openai-old" (:session-id first-result)))
          (is (str/starts-with? (:session-id second-result) "openai-"))
          (is (not= (:session-id first-result) (:session-id second-result))))))))

(deftest a-keyless-openai-seat-refuses-instead-of-borrowing-the-zai-key
  ;; Same hazard as kimi-api's keyless test: falling through to
  ;; zai-api/resolve-api-key would bill the wrong account and look like it
  ;; worked. Redefs cover construction AND the per-turn resolve.
  (with-redefs [openai/resolve-api-key (constantly nil)
                zai/resolve-api-key (constantly "zai-key-must-not-be-used")]
    (let [invoke (openai/make-invoke-fn
                  {:agent-id "openai-test"
                   :initial-session-id "openai-sid-test"
                   :evidence-store (atom {:entries {} :order []})
                   :memory-mode :none
                   :cwd "/tmp"})
          result (invoke "work" nil)]
      (is (nil? (:result result)))
      (is (= openai/api-key-hint (:error result))))))

(deftest a-plain-call-without-a-requisition-is-admitted
  ;; The exact bad case Joe hit (2026-12-11): the openai emacs-repl lane
  ;; sends plain prompts with no `Requisition:` line, and the inherited Kimi
  ;; gate refused openai-1 with "You can't use a Kimi seat without a
  ;; requisition". The gate is opt-in via :requisition-gated? and openai's
  ;; default policy must leave it off.
  (is (false? (:requisition-gated? openai/default-context-policy)))
  (let [invoke (make-invoke {})
        result (with-redefs [zai/chat! (fn [_ _ _] (text-response "done"))]
                 (invoke "work" nil))]
    (is (= "done" (:result result)))
    (is (nil? (:error result)))))

(deftest a-requisition-line-is-still-accepted
  ;; Callers that DO carry a Requisition line (e.g. a bell quoting one) must
  ;; keep working with the gate off.
  (let [invoke (make-invoke {})
        result (with-redefs [zai/chat! (fn [_ _ _] (text-response "done"))]
                 (invoke (str requisition "work") nil))]
    (is (= "done" (:result result)))
    (is (nil? (:error result)))))

(deftest system-prompt-tells-a-seat-how-to-find-a-sibling-checkout
  ;; Exact failure from openai-6: cwd was /home/joe/code/futon4, Joe supplied
  ;; `./futon3c/emacs/openai-repl.el`, and the seat repeated the cwd-relative
  ;; lookup before incorrectly asking him to paste a readable local file.
  (let [seen (atom nil)
        invoke (make-invoke {:cwd "/home/joe/code/futon4"})]
    (with-redefs [zai/chat! (fn [_ _ messages]
                              (reset! seen messages)
                              (text-response "done"))]
      (invoke "find ./ -name openai-repl.el reports ./futon3c/emacs/openai-repl.el" nil))
    (let [system-prompt (:content (first @seen))]
      (is (str/includes? system-prompt
                         "/home/joe/code is Joe's checkout collection root"))
      (is (str/includes? system-prompt
                         "Treat command output Joe supplies as evidence")))))

;; --- The wire body itself ------------------------------------------------

(defn- body-string
  "Read a real HttpRequest's body publisher to a string."
  [^HttpRequest req]
  (let [sb (StringBuilder.)
        latch (CountDownLatch. 1)]
    (.subscribe (.get (.bodyPublisher req))
                (reify Flow$Subscriber
                  (onSubscribe [_ s] (.request s Long/MAX_VALUE))
                  (onNext [_ items]
                    ;; BodyPublisher adapts Flow<ByteBuffer> to
                    ;; Flow<List<ByteBuffer>>; items may arrive as one
                    ;; ByteBuffer or a sequential of them.
                    (doseq [^ByteBuffer b (if (sequential? items) items [items])]
                      (let [bytes (byte-array (.remaining b))]
                        (.get b bytes)
                        (.append sb (String. bytes "UTF-8")))))
                  (onError [_ _t] (.countDown latch))
                  (onComplete [_] (.countDown latch))))
    (.await latch 5 TimeUnit/SECONDS)
    (str sb)))

(defn- stub-response []
  (proxy [HttpResponse] []
    (statusCode [] 200)
    (body [] (json/generate-string
              {:choices [{:index 0 :finish_reason "stop"
                          :message {:role "assistant" :content "ok"}}]}))))

(defn- response-with-body [body]
  (proxy [HttpResponse] []
    (statusCode [] 200)
    (body [] (json/generate-string body))))

(defn- capture-request-body
  "Call zai-api/chat! with OPTS against a stub HttpClient; return the parsed
   request body the real HttpRequest carried."
  [opts]
  (let [captured (atom nil)
        client (proxy [java.net.http.HttpClient] []
                 (send [req _handler]
                   (reset! captured (body-string req))
                   (stub-response)))]
    (#'zai/chat! client (merge {:api-key "k" :base-url "http://localhost:1/v1"
                                :model "m" :no-tools? true}
                               opts)
                 [{:role "user" :content "hi"}])
    (json/parse-string @captured true)))

(deftest the-wire-body-uses-max-completion-tokens-for-openai
  ;; Constructs the exact bad case the seam is named for: what OpenAI's
  ;; endpoint actually receives, read off the real HttpRequest.
  (let [body (capture-request-body {:output-budget-key :max_completion_tokens})]
    (is (contains? body :max_completion_tokens))
    (is (not (contains? body :max_tokens)))))

(deftest the-wire-body-still-uses-max-tokens-by-default
  ;; Z.AI/Kimi must be unchanged by the seam.
  (let [body (capture-request-body {})]
    (is (contains? body :max_tokens))
    (is (not (contains? body :max_completion_tokens)))))

(deftest responses-wire-preserves-function-call-items-across-rounds
  (let [requests (atom [])
        replies (atom [{:id "resp-1" :model "gpt-6.2-sol" :status "completed"
                        :output [{:type "reasoning" :id "rs-1" :summary []}
                                 {:type "function_call" :id "fc-1"
                                  :call_id "call-1" :name "read_file"
                                  :arguments "{\"path\":\"x\"}"}]
                        :usage {:input_tokens 10 :output_tokens 4 :total_tokens 14
                                :output_tokens_details {:reasoning_tokens 2}}}
                       {:id "resp-2" :model "gpt-6.2-sol" :status "completed"
                        :output [{:type "message" :id "msg-1" :role "assistant"
                                  :content [{:type "output_text" :text "done"}]}]
                        :usage {:input_tokens 20 :output_tokens 3 :total_tokens 23}}])
        client (proxy [java.net.http.HttpClient] []
                 (send [req _handler]
                   (swap! requests conj {:uri (str (.uri req))
                                         :body (json/parse-string (body-string req) true)})
                   (let [reply (first @replies)]
                     (swap! replies rest)
                     (response-with-body reply))))
        opts {:api-key "k" :base-url "http://localhost:1/v1"
              :model "gpt-6.2-sol" :api-style :responses
              :memory-mode :none :sampling {:reasoning-effort "medium"}}
        first-result (#'zai/chat! client opts
                                  [{:role "system" :content "system"}
                                   {:role "user" :content "read x"}])
        assistant (get-in first-result [:choices 0 :message])
        second-result (#'zai/chat! client opts
                                   [{:role "system" :content "system"}
                                    {:role "user" :content "read x"}
                                    assistant
                                    {:role "tool" :tool_call_id "call-1"
                                     :name "read_file" :content "contents"}])
        first-request (first @requests)
        second-input (get-in (second @requests) [:body :input])]
    (is (= "http://localhost:1/v1/responses" (:uri first-request)))
    (is (= {:effort "medium"} (get-in first-request [:body :reasoning])))
    (is (= "read_file" (get-in first-request [:body :tools 0 :name])))
    (is (nil? (get-in first-request [:body :tools 0 :function])))
    (is (= "call-1" (get-in assistant [:tool_calls 0 :id])))
    (is (= ["reasoning" "function_call" "function_call_output"]
           (mapv :type (drop 2 second-input))))
    (is (= "done" (get-in second-result [:choices 0 :message :content])))
    (is (= 23 (get-in second-result [:usage :total_tokens])))))
