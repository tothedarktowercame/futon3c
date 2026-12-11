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
