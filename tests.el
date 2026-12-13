;;; tests.el --- Run with emacs -Q --batch -l tests.el -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)

(defconst profile-test-root (file-name-directory load-file-name))
(defconst profile-test-home (make-temp-file "profile-test" t))
(setq user-emacs-directory (file-name-as-directory profile-test-home))
(add-hook 'kill-emacs-hook (lambda () (delete-directory profile-test-home t)))

;; Old installations can leave an activation cache outside the package tree.
(with-temp-file (expand-file-name "package-quickstart.el" user-emacs-directory)
  (insert "(error \"Loaded stale quickstart\")"))
(let ((unexpected (lambda (&rest _) (ert-fail "Startup attempted to download or install"))))
  (cl-letf (((symbol-function 'make-network-process) unexpected)
            ((symbol-function 'package-refresh-contents) unexpected)
            ((symbol-function 'package-install) unexpected))
    (load (expand-file-name "el/config.el" profile-test-root))))

(ert-deftest profile-version-floor ()
  (let ((emacs-version "29.4"))
    (should-error (load (expand-file-name "early-init.el" profile-test-root)))))

(ert-deftest profile-archive-policy ()
  (should (eq (package-check-signature) t))
  (should-not package-unsigned-archives)
  (should (equal (mapcar #'car package-archives) '("gnu" "nongnu")))
  (should (equal package-gnupghome-dir (expand-file-name "gnupg" package-user-dir)))
  (should (equal package-quickstart-file (expand-file-name "quickstart.el" package-user-dir)))
  (let ((package-check-signature 'allow-unsigned))
    (should-error (profile-install-packages) :type 'user-error)))

(ert-deftest profile-rejects-unsigned-package ()
  (let ((package-archives (list (cons "local" user-emacs-directory)))
        (desc (package-desc-create :name 'unsigned :version '(1 0)
                                   :kind 'single :archive "local")))
    (with-temp-file (expand-file-name "unsigned-1.0.el" user-emacs-directory)
      (insert ";;; unsigned.el --- Test\n;; Version: 1.0\n(provide 'unsigned)\n"))
    (should (string-match-p "Unsigned file"
                            (error-message-string
                             (should-error (package-install-from-archive desc)))))
    (should-not (package-installed-p 'unsigned))))

(ert-deftest profile-offline-editing ()
  (should (eq (key-binding (kbd "C-c f")) 'project-find-file))
  (should (eq (key-binding (kbd "C-c p f")) 'project-find-file))
  (should (eq (key-binding (kbd "<f5>")) 'previous-error))
  (with-temp-buffer (emacs-lisp-mode) (should-not (bound-and-true-p paredit-mode)))
  (with-temp-buffer (python-mode)
                    (should (equal (python-shell-calculate-command) "uv run python -i"))))

(ert-deftest profile-time-deltas ()
  (should (= (timedelta "01:00:00" "02:00:00") 3600))
  (should (= (timedelta "12:02:10" "11:01:05") -3665)))

(ert-deftest profile-multisets ()
  (let ((a (list 'c 'a 'a)) (b (list 'b 'a 'b)))
    (should (equal (multi-union a b) '(a a b b c)))
    (should (equal (multi-intersection a b) '(a)))
    (should (equal a '(c a a)))
    (should (equal b '(b a b)))))

(ert-run-tests-batch-and-exit)
