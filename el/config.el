;;; config.el --- Editor preferences -*- lexical-binding: t -*-

(unless (featurep 'deepness-early-init)
  (load (expand-file-name "../early-init.el" (file-name-directory load-file-name))
        nil 'nomessage))
(add-to-list 'load-path (file-name-directory load-file-name))
(require 'profile-packages)
(require 'deepness-utils)

(setq inhibit-splash-screen t
      inhibit-default-init t
      initial-major-mode 'fundamental-mode
      initial-scratch-message nil
      frame-inhibit-implied-resize t
      ring-bell-function #'ignore
      enable-local-variables :safe
      create-lockfiles nil
      make-backup-files nil
      compilation-scroll-output t
      ediff-split-window-function #'split-window-horizontally
      ediff-window-setup-function #'ediff-setup-windows-plain
      org-replace-disputed-keys t
      uniquify-buffer-name-style 'forward
      ;; Prefer side-by-side windows and keep Emacs's single-window fallback.
      split-height-threshold nil
      redisplay-skip-fontification-on-input t
      fast-but-imprecise-scrolling t)
(setq-default indent-tabs-mode nil tab-width 4)
(when (fboundp 'tool-bar-mode) (tool-bar-mode -1))
(when (memq system-type '(cygwin windows-nt ms-dos)) (menu-bar-mode -1))
(when (eq system-type 'darwin) (setq dired-use-ls-dired nil))
(when (display-graphic-p) (global-unset-key (kbd "C-z")))
(setq modus-themes-to-toggle '(modus-operandi-tinted modus-vivendi-tinted))
(load-theme 'modus-vivendi-tinted t)
(show-paren-mode 1)
(global-hl-line-mode 1)
(line-number-mode 1)
(column-number-mode 1)
(windmove-default-keybindings)
(dolist (command '(narrow-to-region downcase-region upcase-region))
  (put command 'disabled nil))

(global-set-key (kbd "<f5>") #'previous-error)
(global-set-key (kbd "<f6>") #'next-error)
(global-set-key (kbd "C-c c c") #'comment-region)
(global-set-key (kbd "C-c c u") #'uncomment-region)
(global-set-key (kbd "C-c m") #'compile)
(global-set-key (kbd "M-/") #'hippie-expand)
(global-set-key (kbd "C-x C-b") #'ibuffer)
(global-set-key (kbd "C-c TAB") #'completion-at-point)

(use-package project
  :demand t
  :bind ("C-c f" . project-find-file)
  :config (global-set-key (kbd "C-c p") project-prefix-map))

(use-package ido
  :demand t
  :config
  (setq ido-enable-flex-matching t
        ido-auto-merge-delay-time 99999)
  (ido-mode 1)
  (define-key ido-file-dir-completion-map (kbd "C-c C-s")
              (lambda () (interactive) (ido-initiate-auto-merge (current-buffer)))))

(use-package editorconfig
  :demand t
  :config
  (setq editorconfig-trim-whitespaces-mode nil)
  (editorconfig-mode 1))

(use-package python
  :defer t
  :config
  (setq python-indent-offset 4
        python-shell-interpreter "uv"
        ;; Prompt detection calls the executable without the uv subcommand.
        python-shell-prompt-detect-enabled nil
        python-shell-interpreter-args "run python -i"))

(defun c-style-hook-function ()
  (c-set-style "linux")
  (setq-local c-basic-offset 4
              electric-indent-inhibit t
              show-trailing-whitespace t)
  (c-set-offset 'substatement-open 0)
  (c-set-offset 'inline-open 0))
(add-hook 'c-mode-common-hook #'c-style-hook-function)
(add-to-list 'auto-mode-alist '("\\.h\\'" . c++-mode))

(use-package eglot
  :commands eglot-ensure
  :config
  (setq eglot-ignored-server-capabilities
        '(:documentFormattingProvider :documentRangeFormattingProvider
          :documentOnTypeFormattingProvider)))

(defun profile-start-eglot ()
  "Start language services only when a local server is installed."
  (when (and buffer-file-name (not (file-remote-p buffer-file-name))
             (executable-find (if (derived-mode-p 'rust-mode 'rust-ts-mode)
                                  "rust-analyzer" "clangd")))
    (eglot-ensure)))
(dolist (hook '(c-mode-hook c++-mode-hook c-ts-mode-hook c++-ts-mode-hook
                rust-mode-hook rust-ts-mode-hook))
  (add-hook hook #'profile-start-eglot))

(define-derived-mode glog-mode fundamental-mode "glog"
  (setq font-lock-defaults '((("^E.*$" . font-lock-warning-face)
                              ("^W.*$" . font-lock-function-name-face)
                              ("^I.*$" . font-lock-comment-face)))))

(defun highlight-nonascii ()
  (interactive)
  (highlight-regexp "[^[:ascii:]]"))

(defun highlight-log ()
  (interactive)
  (highlight-regexp "error" 'hi-pink)
  (highlight-regexp "warning" 'hi-yellow))

(defun strip-ansi-color-in-buffer ()
  "Remove ANSI escapes from the current buffer."
  (interactive)
  (require 'ansi-color)
  (ansi-color-filter-region (point-min) (point-max)))

(use-package paredit
  :if (package-installed-p 'paredit)
  :hook ((emacs-lisp-mode scheme-mode) . paredit-mode))

(use-package rainbow-delimiters
  :if (package-installed-p 'rainbow-delimiters)
  :hook ((emacs-lisp-mode scheme-mode) . rainbow-delimiters-mode)
  :config
  (require 'color)
  (defun profile-delimiter-colors (theme)
    "Restore custom delimiter colors after enabling THEME."
    (cl-loop with lightness = (if (eq theme 'modus-operandi-tinted) 40 60)
             for depth from 1
             for hue in '(3 7 1 4 6 0 5 8 2)
             for angle = (* hue (/ (* 2 float-pi) 9))
             for rgb = (color-lab-to-srgb lightness (* 60 (cos angle)) (* 60 (sin angle)))
             do (set-face-foreground
                 (intern (format "rainbow-delimiters-depth-%d-face" depth))
                 (apply #'color-rgb-to-hex
                        (append (mapcar (lambda (x) (max 0 (min 1 x))) rgb) '(2))))))
  (add-hook 'enable-theme-functions #'profile-delimiter-colors)
  (profile-delimiter-colors (car custom-enabled-themes)))

(use-package undo-tree
  :if (package-installed-p 'undo-tree)
  :demand t
  :config
  (setq undo-tree-auto-save-history nil)
  (global-undo-tree-mode 1))

(use-package magit
  :if (package-installed-p 'magit)
  :commands magit-status)
