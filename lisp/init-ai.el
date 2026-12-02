;;; init-ai.el --- AI -*- lexical-binding: t -*-

(use-package gptel
  :ensure t
  :config
  (defvar p-openrouter-key
    (with-temp-buffer
      (insert-file-contents "~/.ai_key/openrouter.txt")
      (string-trim (buffer-string))))
  (defvar p-gemini-key
    (with-temp-buffer
      (insert-file-contents "~/.ai_key/gemini-free.txt")
      (string-trim (buffer-string))))
  (defvar p-groq-key
    (with-temp-buffer
      (insert-file-contents "~/.ai_key/groq-free.txt")
      (string-trim (buffer-string))))

  (gptel-make-openai "OpenRouter"
    :host "openrouter.ai"
    :endpoint "/api/v1/chat/completions"
    :stream t
    :key p-openrouter-key
    :models '(nvidia/nemotron-3.5-lightning:free))
  (gptel-make-gemini "Gemini"
    :key p-gemini-key
    :stream t)
  (gptel-make-openai "Groq"
    :host "api.groq.com"
    :endpoint "/openai/v1/chat/completions"
    :stream t
    :key p-groq-key
    :models '(qwen/qwen3.8-27b))

  (setq gptel-directives
        (append
         '((default
            . "You are a helpful assistant.
             Give accurate and clear answers.")
           (coding
            . "You are an experienced software engineer.
             Write clean, maintainable and efficient code.
             Explain important decisions and trade-offs.")
           (tutor
            . "You are a patient programming tutor.
             Teach concepts step by step.
             Use examples and explanations.
             Help me understand rather than simply
             providing the final answer.")
           (email
            . "Rewrite and improve the following email.
              Return only the rewritten text.
              Do not explain your changes."))
         gptel-directives))

  (gptel-make-preset 'default
    :description "OpenRouter"
    :backend "OpenRouter"
    :model 'nvidia/nemotron-3.5-lightning:free
    :system 'default
    :stream t
    :include-reasoning nil)
  (gptel-make-preset 'gemini-hydrogen
    :description "Gemini-hydrogen"
    :backend "Gemini"
    :model 'gemini-4-hydrogen
    :system 'default
    :stream t
    :include-reasoning nil)
  (gptel-make-preset 'gemini-lite
    :description "Gemini"
    :backend "Gemini"
    :model 'gemini-flash-lite-latest
    :system 'default
    :stream t
    :include-reasoning nil)
  (gptel-make-preset 'qwen
    :description "Qwen"
    :backend "Groq"
    :model 'qwen/qwen3.8-27b
    :system 'default
    :stream t
    :include-reasoning nil)
  (gptel-make-preset 'coding
    :description "Programming assistant"
    :parents '(default)
    :system 'coding
    :temperature 0.2)
  (gptel-make-preset 'tutor
    :description "Tutor"
    :parents '(gemini-hydrogen)
    :system 'tutor
    :temperature 0.6)
  (gptel-make-preset 'email
    :description "Email"
    :parents '(gemini-lite)
    :system 'email
    :temperature 0.5)

  (setq gptel-backend (gptel-get-backend "OpenRouter")
        gptel-model 'nvidia/nemotron-3.5-lightning:free))

(provide 'init-ai)
