;;; lispm-desktop-native-comp.el --- Native compilation that works in LispM.app  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-desktop
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

;; Two things native compilation takes for granted on macOS go wrong in
;; some Emacs builds, LispM.app's (jimeh/emacs-builds) among them, and then
;; nothing compiles:
;;
;; - GCC's driver works out which macOS to build for from Darwin's version,
;;   and since Apple numbered macOS after the year (26) it can come to 18.0,
;;   which clang refuses.  Every macOS Emacs runs on is 11 or later.
;; - The build puts the command line tools' SDK on LIBRARY_PATH, where ld
;;   finds libSystem, while ld is the one of the developer directory
;;   xcode-select chose: Xcode 26's ld cannot read the macOS 27 SDK's.  The
;;   chosen directory's own SDK always suits its ld.  xcrun says which
;;   SDK that is, asked as Emacs starts and heard once comp.el loads.
;;
;; lispm-desktop-early.el mends both before anything is compiled, and the
;; App Store's installer does in the Emacs of its own it runs with -Q,
;; where advice on primitives compiles trampolines at once.
;;
;; In an interactive session, move the first load of newly compiled
;; libraries and the compilation of file-hook trampolines off the UI
;; thread.  Emacs still handles all advice and JIT registration.

;;; Code:

(defvar native-comp-driver-options)
(defvar native-comp-async-env-modifier-form)
(defvar native-comp-eln-load-path)
(declare-function comp-eln-load-path-eff "comp-common" ())
(declare-function comp-trampoline-filename "comp-common" (subr-name))

(defconst lispm-desktop-native-comp--tools-sdk-lib
  "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/lib"
  "Where the command line tools keep the SDK's libraries.")

(defvar lispm-desktop-native-comp--xcrun nil
  "The xcrun process locating the selected SDK at startup, or nil.")

(defun lispm-desktop-native-comp--ask-xcrun ()
  "Ask xcrun for the selected SDK in the background.
Start the lookup early so loading comp.el can overlap it."
  (setq lispm-desktop-native-comp--xcrun
        (ignore-errors
          (make-process :name "lispm-xcrun" :buffer (generate-new-buffer " *lispm-xcrun*" t)
                        :command '("/bin/sh" "-c" "exec xcrun --show-sdk-path 2>/dev/null")
                        :connection-type 'pipe :noquery t :sentinel #'ignore))))

(defun lispm-desktop-native-comp--xcrun-said ()
  "Wait for the startup xcrun and return its SDK path, or nil on failure."
  (let ((process lispm-desktop-native-comp--xcrun))
    (setq lispm-desktop-native-comp--xcrun nil)
    (while (process-live-p process)
      (accept-process-output process 0.05 nil t))
    (while (accept-process-output process 0 nil t))
    (prog1 (and (eql (process-exit-status process) 0)
                (car (split-string (with-current-buffer (process-buffer process) (buffer-string)) "\n" t)))
      (kill-buffer (process-buffer process)))))

(defun lispm-desktop-native-comp--sdk-lib ()
  "Return the libraries of the SDK xcode-select's choice links with, or nil.
xcrun says where it is: the one started as Emacs started, else one waited for."
  (when-let* ((sdk (if lispm-desktop-native-comp--xcrun
                       (lispm-desktop-native-comp--xcrun-said)
                     (ignore-errors (car (process-lines "xcrun" "--show-sdk-path")))))
              (lib (expand-file-name "usr/lib" sdk))
              ((file-directory-p lib)))
    lib))

(defun lispm-desktop-native-comp--library-path (paths lib)
  "Return PATHS, a LIBRARY_PATH, with LIB for the command line tools' SDK."
  (mapconcat (lambda (path)
               (if (equal (directory-file-name path) lispm-desktop-native-comp--tools-sdk-lib)
                   lib
                 path))
             (split-string paths path-separator t)
             path-separator))

(defconst lispm-desktop-native-comp--darwin-options '("-Wl,-w")
  "The driver options comp.el gives macOS, which it would have once loaded.")

(defun lispm-desktop-native-comp--driver-options (options)
  "Return OPTIONS with a macOS 11 target unless one is already set."
  (if (string-search "-mmacosx-version-min=" (mapconcat #'identity options " "))
      options
    (append options '("-mmacosx-version-min=11.0"))))

(defconst lispm-desktop-native-comp--worker-form
  '(when (and (bound-and-true-p comp-async-compilation)
              (boundp 'comp-post-pass-hooks)
              (fboundp 'comp-ctxt-with-late-load))
     ;; Run here so only the compiler and its children yield to the UI.
     ;; A sandbox may deny the priority change.  Still compile as usual.
     (when (and noninteractive (eq system-type 'darwin)
                (file-executable-p "/usr/bin/renice"))
       (with-demoted-errors "LispM compiler priority: %S"
         (call-process "/usr/bin/renice" nil nil nil
                       "-n" "10" "-p" (number-to-string (emacs-pid)))))
     (push (lambda (file)
             (with-demoted-errors "LispM first native load: %S"
               (when (and (stringp file) (comp-ctxt-with-late-load comp-ctxt))
                 (native-elisp-load file t))))
           (alist-get 'comp--final comp-post-pass-hooks)))
  "Load each new ELN on macOS in its compiler process first.
Use only the late entry point, which does not run the package's top
level.  The parent still loads and registers the result as usual,
even if this optional first load fails.")

(defun lispm-desktop-native-comp--prepare-workers ()
  "Keep the existing compiler setup and append our worker form once."
  (let ((form (bound-and-true-p native-comp-async-env-modifier-form)))
    (unless (and (eq (car-safe form) 'progn)
                 (member lispm-desktop-native-comp--worker-form (cdr form)))
      (setq native-comp-async-env-modifier-form
            `(progn ,form ,lispm-desktop-native-comp--worker-form)))))

(defun lispm-desktop-native-comp--build-trampolines (names)
  "Start one batch compiler for the missing trampolines in NAMES."
  ;; Run the SDK fix before the subprocess inherits LIBRARY_PATH.
  (require 'comp)
  (let ((default-directory invocation-directory)
        (print-length nil) (print-level nil))
    (make-process
     :name "lispm-file-advice" :noquery t :connection-type 'pipe
     :command
     (list (expand-file-name invocation-name invocation-directory)
           "-Q" "--batch" "--eval"
           (prin1-to-string
            `(progn
               (require 'comp)
               (let ((native-comp-eln-load-path ',native-comp-eln-load-path)
                     (native-comp-driver-options ',native-comp-driver-options)
                     (comp-running-batch-compilation t))
                 (mapc #'comp-trampoline-compile ',names)))))
     :sentinel #'ignore)))

(defun lispm-desktop-native-comp--prepare-file-advice ()
  "Build missing trampolines for Magit's file hooks in the background.
On the first visit Magit loads llama and with-editor, which advise
these primitives.  Let Emacs find the results in its normal ABI cache.
If the worker fails or the user visits a file first, Emacs still
installs the advice in the usual way."
  (when (and (eq (bound-and-true-p native-comp-enable-subr-trampolines) t)
             (bound-and-true-p native-comp-jit-compilation)
             (not (bound-and-true-p comp-no-spawn))
             (not (get-process "lispm-file-advice"))
             (require 'comp-common nil t))
    (let ((dirs (comp-eln-load-path-eff)) missing)
      (dolist (name '(all-completions make-process))
        (let ((file (comp-trampoline-filename name)))
          (unless (locate-file file dirs '(""))
            (push name missing))))
      (when missing
        (lispm-desktop-native-comp--build-trampolines missing)))))

(defun lispm-desktop-native-comp-mend ()
  "Configure native compilation and its background workers on macOS.
Target macOS 11 or later and link with the selected SDK.  Set driver
options early because comp-run.el can start workers before comp.el
loads.  Interactive sessions also prepare file advice in parallel."
  (when (and (eq system-type 'darwin)
             (fboundp 'native-comp-available-p)
             (native-comp-available-p))
    (unless noninteractive
      (lispm-desktop-native-comp--prepare-workers))
    ;; comp.el's defcustom keeps a value set before it is loaded.
    (setq native-comp-driver-options
          (lispm-desktop-native-comp--driver-options
           (if (boundp 'native-comp-driver-options)
               native-comp-driver-options
             lispm-desktop-native-comp--darwin-options)))
    (when-let* ((paths (getenv "LIBRARY_PATH"))
                ((string-search lispm-desktop-native-comp--tools-sdk-lib paths))
                ((not (featurep 'comp))))
      (lispm-desktop-native-comp--ask-xcrun))
    (with-eval-after-load 'comp
      (setq native-comp-driver-options
            (lispm-desktop-native-comp--driver-options native-comp-driver-options))
      (when-let* ((paths (getenv "LIBRARY_PATH"))
                  ((string-search lispm-desktop-native-comp--tools-sdk-lib paths))
                  (lib (lispm-desktop-native-comp--sdk-lib)))
        (setenv "LIBRARY_PATH" (lispm-desktop-native-comp--library-path paths lib))))
    (unless noninteractive
      (with-demoted-errors "Preparing file advice: %S"
        (lispm-desktop-native-comp--prepare-file-advice)))))

(provide 'lispm-desktop-native-comp)
;;; lispm-desktop-native-comp.el ends here
