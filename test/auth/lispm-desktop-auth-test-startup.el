;;; lispm-desktop-auth-test-startup.el --- Startup tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Loaded by lispm-desktop-auth-test.el after the shared fixtures.

;;; Code:

(defvar lispm-auth-page-windowed)
(defvar lispm--auth-started)

(ert-deftest lispm-desktop-auth-test-ensure-loads-lispm-auth ()
  "LispM Auth is loaded, from `load-path' or a checkout beside the desktop's."
  (lispm-desktop-auth-test--skip-unless-lispm-auth)
  (let (required)
    (cl-letf (((symbol-function 'require)
               (lambda (feature &rest _) (push feature required) t)))
      (should (lispm-desktop-auth-ensure))
      (should (equal required '(lispm-auth))))))

(ert-deftest lispm-desktop-auth-test-setup-hands-it-the-apps ()
  "The desktop starts with the applications it starts, the desktop first."
  (lispm-desktop-auth-test--skip-unless-lispm-auth)
  (let ((lispm--auth-started nil)
        started)
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-auth-start-apps)
               (lambda (apps) (setq started apps) t)))
      (lispm-desktop-auth-setup)
      (should (equal started '(desktop)))
      (should lispm--auth-started)
      (setq started nil)
      (lispm-desktop-auth-setup '(terminal))
      (should (equal started '(terminal))))))

(ert-deftest lispm-desktop-auth-test-setup-asks-nothing-with-no-apps ()
  "With no application to start, LispM Auth is asked to open nothing."
  (lispm-desktop-auth-test--skip-unless-lispm-auth)
  (let ((lispm-desktop-auth-apps nil)
        (started 'never))
    (cl-letf (((symbol-function 'lispm-auth-start-apps)
               (lambda (apps) (setq started apps) t)))
      (lispm-desktop-auth-setup)
      (should (eq started 'never)))))

;;;; Started out of sight, for an application opened on its own

(defvar lispm-desktop-auth-test--started nil
  "What LispM Auth was asked to start, oldest first.")

(defun lispm-desktop-auth-test--hidden (arguments body)
  "Run BODY with ARGUMENTS the command line, stubbing LispM Auth's starts.
The start functions record (start-apps APPS) and (start-app APP) in
`lispm-desktop-auth-test--started'."
  (let ((command-line-args arguments)
        (lispm-desktop-auth-test--started nil))
    (cl-letf (((symbol-function 'lispm-auth-start-apps)
               (lambda (apps)
                 (push (list 'start-apps apps)
                       lispm-desktop-auth-test--started)
                 t))
              ((symbol-function 'lispm-auth-start-app)
               (lambda (app)
                 (push (list 'start-app app)
                       lispm-desktop-auth-test--started)
                 t))
              ((symbol-function 'lispm-auth-app-requires-password-p) #'ignore)
              ((symbol-function 'lispm-desktop-auth-ensure-service) #'ignore)
              ((symbol-function 'lispm-desktop-auth-ensure) (lambda () t)))
      (funcall body)
      (nreverse lispm-desktop-auth-test--started))))

(ert-deftest lispm-desktop-auth-test-hidden-gomoku-judges-only-gomoku ()
  "Started out of sight for Gomoku, only Gomoku is judged: it declares
nothing, so no page is shown and no store is touched."
  (lispm-desktop-auth-test--skip-unless-lispm-auth)
  (should (equal (lispm-desktop-auth-test--hidden
                  '("Emacs" "--lispm-hidden" "--lispm-app=gomoku")
                  (lambda () (lispm-desktop-auth-setup)))
                 '((start-apps (gomoku))))))

(ert-deftest lispm-desktop-auth-test-hidden-lispm-opens-lispm ()
  "Started out of sight for LispM Agent, LispM is started, and so its
declaration is judged whichever the desktop's own is."
  (lispm-desktop-auth-test--skip-unless-lispm-auth)
  (should (equal (lispm-desktop-auth-test--hidden
                  '("Emacs" "--lispm-hidden" "--lispm-app=lispm")
                  (lambda () (lispm-desktop-auth-setup)))
                 '((start-app lispm))))
  (should (equal (lispm-desktop-auth-test--hidden
                  '("Emacs" "--lispm-hidden" "--lispm-app=lispm-agent")
                  (lambda () (lispm-desktop-auth-setup)))
                 '((start-app lispm)))))

(ert-deftest lispm-desktop-auth-test-hidden-without-an-app-asks-nothing ()
  "Started out of sight, naming no application, nothing is judged."
  (lispm-desktop-auth-test--skip-unless-lispm-auth)
  (should-not (lispm-desktop-auth-test--hidden
               '("Emacs" "--lispm-hidden")
               (lambda () (lispm-desktop-auth-setup)))))

(ert-deftest lispm-desktop-auth-test-password-pages-are-windows-only-on-their-own ()
  "LispM's own start asks for the password across the window, so the
page is not windowed there; an application opened on its own asks in a
window, and LispM Auth draws that one with the desktop's drawing."
  (let ((original (symbol-function 'fboundp)))
    (cl-letf (((symbol-function 'fboundp)
               (lambda (symbol)
                 (or (eq symbol 'lispm-auth-store-exists-p)
                     (funcall original symbol))))
              ((symbol-function 'require) (lambda (&rest _) t)))
      (unwind-protect
          (progn
            (let ((command-line-args '("Emacs")))
              (should (lispm-desktop-auth-ensure))
              (should (eq lispm-auth-page-window-draw-function
                          #'lispm-desktop-auth--setup-page-draw))
              (should-not lispm-auth-page-windowed))
            (let ((command-line-args '("Emacs" "--lispm-hidden"
                                       "--lispm-app=gomoku")))
              (should (lispm-desktop-auth-ensure))
              (should (eq lispm-auth-page-windowed t))))
        (setq lispm-auth-page-windowed nil
              lispm-auth-page-window-draw-function nil)))))

(ert-deftest lispm-desktop-auth-test-app-key-is-read ()
  "The application key is read in either form the command line allows."
  (should (eq (let ((command-line-args '("Emacs" "--lispm-app=gomoku")))
                (lispm-desktop-auth-command-line-app))
              'gomoku))
  (should (eq (let ((command-line-args '("Emacs" "--lispm-app" "tetris")))
                (lispm-desktop-auth-command-line-app))
              'tetris))
  (should-not (let ((command-line-args '("Emacs")))
                (lispm-desktop-auth-command-line-app))))

(ert-deftest lispm-desktop-auth-test-start-lispm-always-starts-lispm ()
  "Focus Mode and LispM's terminal start LispM itself, which always
declares, rather than the desktop, which Control Panels may revoke."
  (lispm-desktop-auth-test--skip-unless-lispm-auth)
  (let (started)
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-desktop-auth-ensure-service) #'ignore)
              ((symbol-function 'lispm-auth-start-app)
               (lambda (app) (setq started app) t))
              ((symbol-function 'lispm-auth-start-apps)
               (lambda (_apps) (ert-fail "the desktop's apps are not judged"))))
      (lispm-desktop-auth-start-lispm)
      (should (eq started 'lispm)))))

(ert-deftest lispm-desktop-auth-test-terminal-path-starts-lispm-before-terminal ()
  "`lispm-desktop--setup-terminal' opens LispM's secrets, for LispM, before
it puts the terminal on the frame."
  (let* ((file (expand-file-name "../lisp/lispm-desktop.el"
                                 lispm-desktop-auth-test--directory))
         (source (with-temp-buffer
                   (insert-file-contents file)
                   (buffer-string)))
         (start (string-match "(defun lispm-desktop--setup-terminal" source)))
    (should start)
    (let* ((end (or (string-match "\n(defun " source (match-end 0))
                    (length source)))
           (body (substring source start end))
           (auth (string-match "(lispm-desktop-auth-start-lispm)" body))
           (terminal (string-match
                      "^  (add-hook 'window-setup-hook #'lispm-desktop-start-as--open-terminal)"
                      body)))
      (should auth)
      (should terminal)
      (should (< auth terminal)))))

(ert-deftest lispm-desktop-auth-test-unavailable-service-warns-and-continues ()
  (let (warning)
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-desktop-auth-ensure-service)
               (lambda () (error "No service for this platform")))
              ((symbol-function 'display-warning)
               (lambda (_type text &rest _) (setq warning text))))
      (should-not (lispm-desktop-auth-prepare))
      (should (string-match-p "Password protection is unavailable" warning)))))

(ert-deftest lispm-desktop-auth-test-client-rejects-bad-digest ()
  (let* ((user-emacs-directory (make-temp-file "auth-client-test-" t))
         (load-path (copy-sequence load-path)))
    (unwind-protect
        (cl-letf (((symbol-function 'url-copy-file)
                   (lambda (_url file &rest _)
                     (with-temp-file file (insert "incorrect archive")))))
          (require 'url)
          (should-error (lispm-desktop-deps--auth-install))
          (should-not (file-exists-p (expand-file-name (concat "lispm-desktop-components/lispm-auth-" lispm-desktop-deps-auth-version) user-emacs-directory))))
      (delete-directory user-emacs-directory t))))

(ert-deftest lispm-desktop-auth-test-client-preserves-user-checkout ()
  (let ((load-path (copy-sequence load-path)) (installed nil))
    (cl-letf (((symbol-function 'locate-library) (lambda (&rest _) "/user/checkout/lispm-auth.el"))
              ((symbol-function 'lispm-desktop-deps--version) (lambda (_) '(0 2 5)))
              ((symbol-function 'lispm-desktop-deps--checkout) (lambda (_) "/user/checkout"))
              ((symbol-function 'lispm-desktop-deps--auth-install) (lambda () (setq installed t))))
      (lispm-desktop-deps-ensure-auth)
      (should-not installed))))

(ert-deftest lispm-desktop-auth-test-upgrades-unchanged-legacy-package ()
  (let* ((package-user-dir (make-temp-file "auth-elpa-" t))
         (main (expand-file-name "lispm-auth/lispm-auth.el" package-user-dir))
         installed)
    (unwind-protect
        (cl-letf (((symbol-function 'locate-library) (lambda (&rest _) main))
                  ((symbol-function 'lispm-desktop-deps--checkout) #'ignore)
                  ((symbol-function 'lispm-desktop-deps--auth-install) (lambda () (setq installed t)))
                  ((symbol-function 'lispm-desktop-deps--git)
                   (lambda (_dir &rest args)
                     (pcase (car args)
                       ("rev-parse" "7f56c31de638c084aaba409a1f3630324180cd9b")
                       ("remote" "https://github.com/LispMachineLab/lispm-auth")
                       ("status" "")))))
          (lispm-desktop-deps-ensure-auth)
          (should installed))
      (delete-directory package-user-dir t))))

(ert-deftest lispm-desktop-auth-test-pinned-client-release ()
  (require 'lispm-desktop-deps)
  (should (equal lispm-desktop-deps-auth-version "0.2.12"))
  (should (equal lispm-desktop-deps-auth-sha256
                 "c1e23185bb37982c3bd6da620d2b04f79922396306d3efba3f6606fcea6292b1"))
  (should (equal lispm-desktop-deps-auth-source-sha256
                 "dee0453641e62b7e28a13bb9ddbd700d71c80e0b05c98bc6a8bda99d1c32b203")))

(ert-deftest lispm-desktop-auth-test-service-is-installed-automatically ()
  (require 'lispm-auth)
  (let ((lispm-auth-service-program nil) (installed nil))
    (cl-letf (((symbol-function 'lispm-auth-service-program)
               (lambda () (if installed "/service" (signal 'lispm-auth-unavailable nil))))
              ((symbol-function 'lispm-auth-install-service)
               (lambda () (setq installed t)))
              ((symbol-function 'yes-or-no-p) (lambda (&rest _) (ert-fail "Unexpected confirmation"))))
      (should (equal (lispm-desktop-auth-ensure-service) "/service"))
      (should installed))))

(ert-deftest lispm-desktop-auth-test-explicit-service-is-not-replaced ()
  (require 'lispm-auth)
  (let ((lispm-auth-service-program "/missing/service"))
    (cl-letf (((symbol-function 'lispm-auth-service-program)
               (lambda () (signal 'lispm-auth-unavailable nil)))
              ((symbol-function 'lispm-auth-install-service)
               (lambda () (ert-fail "Unexpected installation"))))
      (should-error (lispm-desktop-auth-ensure-service) :type 'lispm-auth-unavailable))))

(ert-deftest lispm-desktop-auth-test-cancelled-required-store-stops-startup ()
  (let ((noninteractive nil))
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-auth-store-exists-p) (lambda () t))
              ((symbol-function 'lispm-auth-start-apps) #'ignore)
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_) t)))
      (should-error (lispm-desktop-auth-setup) :type 'user-error))))

(ert-deftest lispm-desktop-auth-test-cancelled-first-time-setup-continues ()
  (let ((noninteractive nil))
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-auth-store-exists-p) (lambda () nil))
              ((symbol-function 'lispm-auth-start-apps) #'ignore)
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_) t)))
      (should-not (lispm-desktop-auth-setup)))))

(ert-deftest lispm-desktop-auth-test-opt-out-does-not-stop-startup ()
  (let ((noninteractive nil))
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-auth-start-apps) #'ignore)
              ((symbol-function 'lispm-auth-app-requires-password-p) #'ignore))
      (should-not (lispm-desktop-auth-setup)))))

(provide 'lispm-desktop-auth-test-startup)
;;; lispm-desktop-auth-test-startup.el ends here
