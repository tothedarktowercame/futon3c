(ns futon3c.agents.openai-api
  "OpenAI Platform provider for the shared OpenAI-style agent harness.

   OpenAI (api.openai.com, pay-as-you-go platform credits) speaks the
   chat-completions dialect the zai-api harness was built around, including
   tool calls, so the agent loop, tool set, evidence wiring and interrupt
   handling all come from futon3c.agents.zai-api. Only the provider-shaped
   parts live here: the endpoint, the model names, where the key lives, and
   the request-body fields OpenAI will accept.

   Provider facts (check against the live account before widening the model
   set — OpenAI moves these):
   - GPT-5 chat-completions models REJECT :max_tokens ('Unsupported
     parameter') and require :max_completion_tokens, so this shim passes
     :output-budget-key :max_completion_tokens through zai-api's pluggable
     field-name seam.
   - Reasoning models reject an explicit :temperature; they accept
     :reasoning_effort. The chat-completions harness defaults to gpt-5-mini
     with effort 'low'. gpt-6.2-sol cannot currently satisfy this endpoint's
     tool contract: with tools it asks for effort 'none', then rejects 'none'
     as unsupported. It needs a Responses-API adapter instead.
   - Models that are Responses-API-only (e.g. gpt-5-pro, deep-research) will
     404 on /chat/completions; pick a chat-completions model.
   - Vision: gpt-5 chat models accept image_url parts; :vision? true gives an
     openai seat view_image. If a chosen model rejects images, pass
     {:vision? false} at construction."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.agents.zai-api :as zai-api]))

(def default-base-url
  "https://api.openai.com/v1")

(def default-model "gpt-6.2-sol")

(def key-files
  ["~/.openai-key"])

(def default-sampling
  "OpenAI's accepted sampling block. nil omits the field from the request
   body. Reasoning models refuse an explicit temperature; reasoning_effort
   'medium' is OpenAI's recommended starting point for gpt-6.2-sol."
  {:temperature nil
   :thinking nil
   :reasoning-effort "medium"})

(defn responses-model?
  "Whether MODEL requires Responses for this harness's function tools."
  [model]
  (or (str/starts-with? (str model) "gpt-6.2-")
      (str/starts-with? (str model) "gpt-6.1-terra")))

(def default-context-policy
  "Context policy for openai seats. NOT requisition-gated (Joe, 2026-12-11):
   the requisition rule is the 2026-09-24 guard for Kimi's flat-rate
   subscription quota (kimi-api's default carries it); OpenAI is
   pay-per-token platform credits, and a gated openai seat refused every
   plain call with \"You can't use a Kimi seat without a requisition\" — a
   refusal the caller could not answer, since the emacs-repl surface never
   writes Requisition lines. :cap-tokens is a placeholder: a same-target
   conversation past it is cleared until same-target compaction exists.
   gpt-5-mini's context is 400k tokens; 256k leaves a long job room to grow."
  {:cap-tokens 256000
   :requisition-gated? false})

(def api-key-hint
  "OpenAI API key missing; set OPENAI_API_KEY or create ~/.openai-key")

(defn- getenv [k]
  (some-> (System/getenv k) str/trim not-empty))

(defn- read-key-file [path]
  (try
    (let [f (io/file (str/replace-first path #"^~" (System/getProperty "user.home")))]
      (when (.exists f)
        (some-> f slurp str/trim not-empty)))
    (catch Throwable _ nil)))

(defn resolve-api-key
  []
  (or (getenv "OPENAI_API_KEY")
      (some read-key-file key-files)))

(defn make-invoke-fn
  "Return an Agency invoke-fn backed by OpenAI tool calling.

   Takes the same option map as `zai-api/make-invoke-fn`; anything the caller
   supplies wins over the OpenAI defaults applied here."
  [{:keys [agent-id base-url model sampling context-policy vision? api-style] :as opts
    :or {agent-id "openai"}}]
  (let [model* (or model (getenv "OPENAI_MODEL") default-model)]
    (zai-api/make-invoke-fn
     (merge opts
          {:agent-id agent-id
           :api-key-fn resolve-api-key
           :api-key-hint api-key-hint
           :session-id-prefix "openai-"
           :env-prefix "OPENAI"
           :base-url (or base-url (getenv "OPENAI_BASE_URL") default-base-url)
           :model model*
           :api-style (or api-style
                          (if (responses-model? model*) :responses :chat-completions))
           ;; GPT-5 chat models reject :max_tokens; the harness's field-name
           ;; seam exists for this.
           :output-budget-key :max_completion_tokens
           :vision? (if (some? vision?) vision? true)
           :sampling (merge default-sampling sampling)
           :context-policy (merge default-context-policy context-policy)}))))
