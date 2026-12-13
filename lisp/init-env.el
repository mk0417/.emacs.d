;;; init-env.el --- Eenvironment for my dotemacs -*- lexical-binding: t -*-

;; Inherit variables from .zshrc
;; http://xahlee.info/emacs/emacs/emacs_env_var_paths.html
(let ((emacs-init-env-path
       (list "/opt/homebrew/Caskroom/miniforge/base/bin"
             "/opt/homebrew/bin/"
             "/bin"
             "/sbin"
             "/usr/bin"
             "/usr/sbin"
             "/usr/local/bin"
             "/usr/local/sbin"
             "/Library/TeX/texbin")))
  (setenv "PATH" (mapconcat 'identity emacs-init-env-path ":"))
  (setq exec-path (append emacs-init-env-path (list "." exec-directory))))

;; Fix emacs-jupyter issue for Python 3.11.*
;; https://github.com/nnicandro/emacs-jupyter/issues/439
(setenv "PYDEVD_DISABLE_FILE_VALIDATION" "1")

;; https://github.com/d12frosted/homebrew-emacs-plus/issues/383
;; https://github.com/d12frosted/homebrew-emacs-plus/issues/383#issuecomment-1075742794
(when (eq system-type 'darwin)
  (setq insert-directory-program "/opt/homebrew/bin/gls"))

;; Browser env
(add-to-list 'package-archives '("egfx" . "https://emacs-gfx.github.io/packages/") t)

(use-package egfx-browser
  :ensure t)

;; (add-to-list 'load-path (expand-file-name "~/Dropbox/emacs-gfx/packages/egfx"))
;; (add-to-list 'load-path (expand-file-name "~/Dropbox/emacs-gfx/apps/egfx-browser"))
;; (require 'egfx)
;; (require 'egfx-browser)

(defun p-open-chatgpt-web ()
  (interactive)
  (egfx-browser-open "https://chatgpt.com/"))

(provide 'init-env)
