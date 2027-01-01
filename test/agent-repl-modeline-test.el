;;; agent-repl-modeline-test.el --- Agent REPL names -*- lexical-binding: t; -*-

(require 'ert)
(require 'claude-repl)
(require 'codex-repl)
(require 'kimi-repl)
(require 'openai-repl)
(require 'zai-repl)

(ert-deftest claude-repl-modeline-name ()
  (with-temp-buffer
    (claude-repl-mode)
    (should (equal mode-name "›"))))

(ert-deftest codex-repl-modeline-name ()
  (with-temp-buffer
    (codex-repl-mode)
    (should (equal mode-name "›"))))

(ert-deftest kimi-repl-modeline-name ()
  (with-temp-buffer
    (kimi-repl-mode)
    (should (equal mode-name "›"))))

(ert-deftest openai-repl-modeline-name ()
  (with-temp-buffer
    (openai-repl-mode)
    (should (equal mode-name "›"))))

(ert-deftest zai-repl-modeline-name ()
  (with-temp-buffer
    (zai-repl-mode)
    (should (equal mode-name "›"))))

;;; agent-repl-modeline-test.el ends here
