;;; profile-packages.el --- Explicit, signed ELPA installs -*- lexical-binding: t -*-

(require 'package)
(require 'use-package)

;; Keep packages from previous setups out of this profile's activation path.
(setq package-user-dir (expand-file-name "elpa-signed" user-emacs-directory)
      package-directory-list nil
      package-gnupghome-dir (expand-file-name "gnupg" package-user-dir)
      package-quickstart-file (expand-file-name "quickstart.el" package-user-dir)
      package-archives '(("gnu" . "https://elpa.gnu.org/packages/")
                         ("nongnu" . "https://elpa.nongnu.org/nongnu/"))
      package-check-signature t
      package-unsigned-archives nil
      gnutls-verify-error t
      use-package-always-ensure nil)

(package-initialize)

(defconst profile-packages
  '(paredit rainbow-delimiters undo-tree magit rust-mode yaml-mode go-mode))
(setq package-selected-packages (copy-sequence profile-packages))

(defun profile-missing-packages ()
  "Return the optional packages still missing from this profile."
  (seq-remove #'package-installed-p profile-packages))

(when (and (not noninteractive) (profile-missing-packages))
  ;; Wait for idle so later startup messages don't overwrite the reminder.
  (run-with-idle-timer 0 nil #'message
                       "Run M-x profile-install-packages for optional packages, then restart Emacs."))

(defun profile-install-packages ()
  "Install missing profile packages from signed archives.  Restart to activate."
  (interactive)
  (unless (and (eq package-check-signature t) (null package-unsigned-archives))
    (user-error "Restore mandatory package signature checking before installing"))
  (let ((missing (profile-missing-packages)))
    (if (null missing)
        (message "Profile packages already installed")
      (package-refresh-contents)
      (dolist (name missing)
        (package-install name t))
      (message "Restart Emacs to activate the installed packages"))))

(provide 'profile-packages)
