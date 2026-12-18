;;; agentium.el --- emacs driven agentic coding setup -*- lexical-binding: t -*-

;; Copyright ©  2026 Chris Vale
;;
;; Author: Chris Vale <crispywalrus@gmail.com>

;;; Commentary:

;;; Code:

(use-package gptel
  :ensure t
  :config
  (setq gptel-backend
        (gptel-make-openai "oMLX"
          :host "localhost:8000"
          :protocol "http"
          :endpoint "/v1/chat/completions"
          :stream t
          :key "1234" ; oMLX ignores this locally or uses your set API key
          :models '(Qwen3-Next-80B-A3B-Instruct-4bit Qwen3-Next-80B-A3B-Thinking-4bit Qwen3-Coder-Next-5bit))
        gptel-model 'Qwen3-Next-80B-A3B-Instruct-4bit))

(use-package ob-gptel
  :vc (:url "https://github.com/jwiegley/ob-gptel")
  :after gptel
  :config
  (org-babel-do-load-languages 'org-babel-load-languages '((gptel . t))))

;; Enable inline completion
(use-package gptel-autocomplete
  :vc (:url "https://github.com/JDNdeveloper/gptel-autocomplete")
  :after gptel
  :demand t
  :bind (:map gptel-autocomplete-mode-map
              ("C-<tab>" . gptel-accept-completion)
              ("M-<tab>" . gptel-accept-word))
  :config
  (defun cjv/gptel-autocomplete-custom-backend-advice (orig-fun &rest args)
    "Temporarily bind `gptel-backend' and `gptel-model' during `gptel-complete'."
    (let ((gptel-backend (gptel-get-backend "oMLX"))
          (gptel-model 'Qwen3-Coder-Next-5bit))
      (apply orig-fun args)))
  (advice-add 'gptel-complete :around #'cjv/gptel-autocomplete-custom-backend-advice))

;; make emacs into a hyper powered coding agent
(use-package gptel-agent
  :after gptel
  :config
  (gptel-agent-update))

;; make our coding agent more complete
(use-package gptel-agent-harness
  :after gptel-agent
  :ensure t)

(use-package mcp
  :after gptel)

;;; agentium.el ends here
