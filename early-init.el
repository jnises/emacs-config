;;; early-init.el --- Startup policy -*- lexical-binding: t -*-

;; Activate packages only after setting the archive and signature policies.
(setq package-enable-at-startup nil)
(when (version< emacs-version "30.1")
  (error "This configuration requires Emacs 30.1 or later (found %s)" emacs-version))

(set-language-environment "UTF-8")
(setq default-input-method nil)
(provide 'deepness-early-init)
