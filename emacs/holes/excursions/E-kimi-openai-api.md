Title: E-kimi-openai-api

Requisition: E-kimi-openai-api — implement OpenAI interactive lane (openai API shim + Emacs REPL)

Summary:
Create an interactive OpenAI agent lane analogous to existing Kimi/Codex lanes so Joe can run OpenAI models using a platform API key.

Details:
- Create new provider shim `futon3c/agents/openai_api.clj` based on `kimi_api.clj` with these changes:
  - `default-base-url` -> "https://api.openai.com/v1"
  - `key-files` -> ["~/.openai-key"] and env `OPENAI_API_KEY`
  - `default-model` settable (suggest `gpt-5-mini` fallback)
  - expose sampling options compatible with OpenAI (allow `:output-budget-key` = `:max_completion_tokens`)
- Wire server: update `transport/http.clj` make-invoke-fn to handle `:openai` like `:kimi` and register capabilities/session-file defaults.
- Emacs: add `emacs/openai-repl.el` (already present) to agent-repl-registry if needed so M-x openai-repl works.
- Tests: run a probe turn on the new lane (register an `openai` agent, run a short invoke) and report success/failure.

Inputs:
- Repo: /home/joe/code/futon3c
- Key file: ~/.openai-key

Outputs:
- Code: `src/futon3c/agents/openai_api.clj` and updated `transport/http.clj` patches
- Probe: a successful probe invoke log and any errors written to /tmp/openai-lane-probe-<agent>.json

Auth: run as Kimi agent (kimi-7). If blocked by missing privileges, report exact missing artifact.

Return: JSON summary with fields {"ok":true|false, "changes":[<files committed>], "probe": <path-or-json>, "errors":[...]}.

## Responses tool-loop probe (2026-12-11, codex-16)

The quality ceiling is not `gpt-5-mini`. A live, authenticated probe proved
the two-call Responses protocol with `gpt-6.2-sol` and reasoning effort
`low`:

1. `POST /v1/responses` with a strict `lookup_value` function returned
   response `resp_0edc2ea21d09529a006b1b86fd94f087d2ba503df91bbd2705`, status
   `completed`, and function call `call_d7ddc8c5439e412c80ab991beb8e0bea`
   with arguments `{"name":"REPL_MODEL"}`.
2. A second `POST /v1/responses` carrying that response as
   `previous_response_id` and a `function_call_output` of `gpt-5-mini`
   returned response
   `resp_0edc2ea21d09529a006b1b870a234487d2af9f6a59d13ef678`, status
   `completed`, and output text `gpt-5-mini`.

The second call used 58 input tokens and 9 output tokens (67 total). This is
the verified protocol seam for replacing the inherited ZAI Chat Completions
transport. It must preserve function-call items/call IDs and submit tool
results as `function_call_output`; changing only the model name in the current
Chat Completions request cannot supply this contract.
