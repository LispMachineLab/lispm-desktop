;;; lispm-desktop-boundaries-test.el --- Tests for module boundaries, circular requires, and advice hygiene  -*- lexical-binding: t; -*-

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

;; Regression tests verifying:
;; 1. Zero circular `require' edges between `lispm-desktop-app-manager' and
;;    `lispm-desktop-settings', and between `lispm-finder' and
;;    `lispm-finder-choose'.
;; 2. Named, removable, idempotent advice setup and teardown in
;;    `lispm-desktop-store-installer'.
;; 3. Host-integration hook wiring between `lispm-desktop-auth' and
;;    `lispm-auth'.
;; 4. Public `lispm-finder-*' state accessors.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'package-vc)
(require 'lispm-finder)
(require 'lispm-desktop-deps)
(require 'lispm-desktop-auth)
(require 'lispm-desktop-store-installer)

(defvar lispm-auth-translate-function)
(defvar lispm-auth-hidden-predicate)
(defvar lispm-auth-terminal-mode-predicate)
(defvar lispm-auth-screen-frame-function)
(defvar lispm-auth-minibuffer-frame-function)
(defvar lispm-auth-window-sync-functions)
(defvar lispm-auth-dialog-frame-predicate)
(defvar lispm-auth-dialog-frame-parameters)
(defvar lispm-auth-windowed-frame-predicate)
(defvar lispm-auth-service-program)
(defvar lispm-desktop-app-manager-open-function)
(defvar native-comp-jit-compilation)
(declare-function lispm-desktop-app-manager "lispm-desktop-app-manager" ())

(defconst lispm-desktop-boundaries-test--root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the `lispm-desktop' checkout.")

(defun lispm-desktop-boundaries-test--files ()
  "List source tree entries, including new files in a checkout."
  (if (and (file-exists-p ".git") (executable-find "git"))
      (with-temp-buffer
        (should (zerop (process-file "git" nil t nil "ls-files" "-z" "--cached"
                                     "--others" "--exclude-standard" "--" ".")))
        (split-string (buffer-string) "\0" t))
    ;; A source archive has no index.  Skip dependencies and build output.
    (directory-files-recursively
     default-directory "." nil
     (lambda (dir)
       (not (member (file-name-nondirectory dir)
                    '(".git" ".deps" ".cache" "elpa" "eln-cache" "target" "prebuilt")))))))

(defun lispm-desktop-boundaries-test--oversized (root)
  "Return source files exceeding 1000 physical lines in ROOT."
  (let ((default-directory (file-name-as-directory root))
        (extensions '("el" "rs" "sh" "ps1" "cmd" "bat" "py" "swift" "c" "h"
                      "m" "mm" "js" "ts" "yaml" "yml" "patch"))
        oversized)
    (dolist (file (lispm-desktop-boundaries-test--files))
      (when (and (or (equal (file-name-nondirectory file) "Makefile")
                     (member (file-name-extension file) extensions))
                 (file-regular-p file) (not (file-symlink-p file)))
        (with-temp-buffer
          (insert-file-contents-literally file)
          (let ((lines (count-lines (point-min) (point-max))))
            (when (> lines 1000)
              (push (format "%s (%d)" (file-relative-name file root) lines) oversized))))))
    oversized))

(ert-deftest lispm-desktop-boundaries-test-source-line-limit ()
  "Limit each source, entry point and test file to 1000 physical lines."
  (let ((oversized (lispm-desktop-boundaries-test--oversized
                    lispm-desktop-boundaries-test--root)))
    (when oversized
      (ert-fail (concat "Over 1000 lines\n" (mapconcat #'identity (sort oversized) "\n"))))))

(ert-deftest lispm-desktop-boundaries-test-source-line-limit-in-archive ()
  "Check an extracted source tree without Git metadata, ignoring build products."
  (let ((root (make-temp-file "desktop-sources-" t)))
    (unwind-protect
        (progn
          (dolist (path '("test/nested/suite.el" ".deps/lib/helper.el" "native/term/target/output.rs"))
            (let ((file (expand-file-name path root)))
              (make-directory (file-name-directory file) t)
              (with-temp-file file (insert (make-string 1000 ?\n) "x"))))
          (with-temp-file (expand-file-name "install.sh" root)
            (insert (make-string 1000 ?\n)))
          (should (equal (lispm-desktop-boundaries-test--oversized root)
                         '("test/nested/suite.el (1001)"))))
      (delete-directory root t))))

(defun lispm-desktop-boundaries-test--finder-dir ()
  "Return the bundled Finder directory in standalone or monorepo layouts."
  (or (seq-find #'file-directory-p
                (list (expand-file-name "builtin/finder"
                                        lispm-desktop-boundaries-test--root)
                      (expand-file-name "../builtin/finder"
                                        lispm-desktop-boundaries-test--root)))
      (error "Bundled Finder directory not found")))

(defun lispm-desktop-boundaries-test--file-requires (path)
  "Return the list of feature symbols passed to `require' in PATH.
PATH may be absolute or relative to `lispm-desktop-boundaries-test--root'."
  (let ((full-path (if (file-name-absolute-p path)
                       path
                     (expand-file-name path lispm-desktop-boundaries-test--root)))
        (features nil))
    (with-temp-buffer
      (insert-file-contents full-path)
      (goto-char (point-min))
      (while (re-search-forward "(require[ \t\n]+'\\([a-zA-Z0-9_-]+\\)" nil t)
        (push (intern (match-string 1)) features)))
    (nreverse features)))

(ert-deftest lispm-desktop-boundaries-test-no-app-manager-settings-cycle ()
  "`lispm-desktop-app-manager' does not `require' `lispm-desktop-settings'."
  (let ((app-manager-reqs (lispm-desktop-boundaries-test--file-requires
                           "lisp/lispm-desktop-app-manager.el"))
        (settings-reqs (lispm-desktop-boundaries-test--file-requires
                        "lisp/lispm-desktop-settings.el")))
    (should-not (memq 'lispm-desktop-settings app-manager-reqs))
    (should (memq 'lispm-desktop-app-manager settings-reqs))))

(ert-deftest lispm-desktop-boundaries-test-no-finder-choose-cycle ()
  "`lispm-finder' does not `require' `lispm-finder-choose'."
  (let* ((finder-dir (lispm-desktop-boundaries-test--finder-dir))
         (finder-reqs (lispm-desktop-boundaries-test--file-requires
                       (expand-file-name "lispm-finder.el" finder-dir)))
         (choose-reqs (lispm-desktop-boundaries-test--file-requires
                       (expand-file-name "lispm-finder-choose.el" finder-dir))))
    (should-not (memq 'lispm-finder-choose finder-reqs))
    (should (memq 'lispm-finder choose-reqs))))

(ert-deftest lispm-desktop-boundaries-test-installer-advices-named-and-removable ()
  "Store installer advices are named symbols, installed by prepare and removed by teardown."
  (should (consp lispm-desktop-store-installer--advices))
  (dolist (spec lispm-desktop-store-installer--advices)
    (pcase-let ((`(,sym ,how ,fn) spec))
      (should (symbolp sym))
      (should (keywordp how))
      (should (symbolp fn))
      (should (fboundp fn))))
  (let ((lispm-desktop-store-installer--reporting nil)
        (package-vc-register-as-project t)
        (native-comp-jit-compilation (bound-and-true-p native-comp-jit-compilation)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'lispm-desktop-native-comp-mend) #'ignore)
                    ((symbol-function 'lispm-desktop-dir-locals-mend) #'ignore))
            (lispm-desktop-store-installer--prepare))
          (should lispm-desktop-store-installer--reporting)
          (dolist (spec lispm-desktop-store-installer--advices)
            (pcase-let ((`(,sym ,_how ,fn) spec))
              (should (advice-member-p fn sym))))
          (lispm-desktop-store-installer--teardown)
          (should-not lispm-desktop-store-installer--reporting)
          (dolist (spec lispm-desktop-store-installer--advices)
            (pcase-let ((`(,sym ,_how ,fn) spec))
              (should-not (advice-member-p fn sym))))
          ;; Idempotent second teardown.
          (lispm-desktop-store-installer--teardown)
          (should-not lispm-desktop-store-installer--reporting))
      (lispm-desktop-store-installer--teardown))))

(ert-deftest lispm-desktop-boundaries-test-auth-binds-host-hooks ()
  "`lispm-desktop-auth--bind-host-hooks' wires all `lispm-auth' host hooks."
  (let ((lispm-auth-translate-function nil)
        (lispm-auth-hidden-predicate nil)
        (lispm-auth-terminal-mode-predicate nil)
        (lispm-auth-screen-frame-function nil)
        (lispm-auth-minibuffer-frame-function nil)
        (lispm-auth-window-sync-functions nil)
        (lispm-auth-dialog-frame-predicate nil)
        (lispm-auth-dialog-frame-parameters nil)
        (lispm-auth-windowed-frame-predicate nil))
    (lispm-desktop-auth--bind-host-hooks)
    (should (eq lispm-auth-translate-function #'lispm-desktop-auth--tr))
    (should (eq lispm-auth-hidden-predicate #'lispm-desktop-auth-started-hidden-p))
    (should (eq lispm-auth-terminal-mode-predicate #'lispm-desktop-auth--terminal-mode-p))
    (should (eq lispm-auth-screen-frame-function #'lispm-desktop-auth--screen))
    (should (eq lispm-auth-minibuffer-frame-function #'lispm-desktop-auth--minibuffer-window))
    (should (memq #'lispm-desktop-auth--sync-window lispm-auth-window-sync-functions))
    (should (eq lispm-auth-dialog-frame-predicate #'lispm-desktop-auth--dialog-frame-p))
    (should (member '(lispm-desktop-auth-dialog . t) lispm-auth-dialog-frame-parameters))
    (should (eq lispm-auth-windowed-frame-predicate #'lispm-desktop-auth--windowed-frame-p))))

(ert-deftest lispm-desktop-boundaries-test-finder-public-accessors ()
  "Public `lispm-finder-*' accessors read and update Finder state cleanly."
  (let ((saved-focus (lispm-finder-had-focus-p)))
    (unwind-protect
        (progn
          (lispm-finder-set-focus t)
          (should (lispm-finder-had-focus-p))
          (lispm-finder-set-focus nil)
          (should-not (lispm-finder-had-focus-p)))
      (lispm-finder-set-focus saved-focus)))
  (with-temp-buffer
    (setq-local lispm-finder--directory "/tmp"
                lispm-finder--selected "notes.org"
                lispm-finder--selected-app 'editor
                lispm-finder--choosing t
                lispm-finder--choose-title "Pick a File"
                lispm-finder--back '("/")
                lispm-finder--forward '("/var"))
    (should (equal (lispm-finder-directory (current-buffer)) "/tmp"))
    (should (equal (lispm-finder-selected-item (current-buffer)) "notes.org"))
    (should (eq (lispm-finder-selected-app (current-buffer)) 'editor))
    (should (lispm-finder-choosing-p (current-buffer)))
    (should (equal (lispm-finder-choose-title (current-buffer)) "Pick a File"))
    (should (lispm-finder-can-go-back-p (current-buffer)))
    (should (lispm-finder-can-go-forward-p (current-buffer)))))

(ert-deftest lispm-desktop-boundaries-test-auth-compat-with-0-2-12-and-public-api ()
  "`lispm-desktop-auth' works with both `lispm-auth' 0.2.12 and the new public API."
  ;; New public API shape: `lispm-auth-service-program' is a function.
  (cl-letf (((symbol-function 'lispm-auth-service-program) (lambda () "/public/service"))
            ((symbol-function 'lispm-auth--service-program)
             (lambda () (ert-fail "Should prefer public lispm-auth-service-program"))))
    (should (equal (lispm-desktop-auth--service-program) "/public/service")))
  ;; Pinned 0.2.12 shape: `lispm-auth-service-program' is only a variable (not fboundp).
  (let ((saved-fn (and (fboundp 'lispm-auth-service-program)
                       (symbol-function 'lispm-auth-service-program)))
        (lispm-auth-service-program nil))
    (unwind-protect
        (progn
          (fmakunbound 'lispm-auth-service-program)
          (cl-letf (((symbol-function 'lispm-auth--service-program)
                     (lambda () "/legacy/service")))
            (should-not (fboundp 'lispm-auth-service-program))
            (should (equal (lispm-desktop-auth--service-program) "/legacy/service"))))
      (when saved-fn
        (fset 'lispm-auth-service-program saved-fn)))))

(ert-deftest lispm-desktop-boundaries-test-app-manager-autoloads-settings ()
  "`lispm-desktop-app-manager' opens the Apps panel even before Settings registers its hook."
  (require 'lispm-desktop-app-manager)
  (let ((lispm-desktop-app-manager-open-function nil)
        (opened nil))
    (cl-letf (((symbol-function 'lispm-desktop-settings-show)
               (lambda (panel) (setq opened panel))))
      (lispm-desktop-app-manager)
      (should (eq opened 'apps)))))

(ert-deftest lispm-desktop-boundaries-test-deps-prefers-bundled-finder-over-legacy-ui ()
  "`lispm-desktop-deps-ensure' prefers bundled `builtin/finder/' over older `lispm-finder' 0.2.0."
  ;; Keep `:version' at 0.2.0 so Software Update preflight does not block
  ;; existing Desktop installations bundling Finder 0.2.0.
  (should (equal (plist-get (alist-get 'lispm-finder lispm-desktop-deps) :version)
                 "0.2.0"))
  (let* ((legacy-dir (make-temp-file "lispm-legacy-ui-" t))
         (load-path (cons legacy-dir (copy-sequence load-path))))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "lispm-finder.el" legacy-dir)
            (insert ";;; lispm-finder.el --- Legacy Finder  -*- lexical-binding: t; -*-\n"
                    ";; Version: 0.2.0\n"
                    "(provide 'lispm-finder)\n"))
          (lispm-desktop-deps-ensure 'lispm-finder)
          (let ((resolved (locate-library "lispm-finder")))
            (should resolved)
            (should (string-prefix-p
                     (file-truename (lispm-desktop-boundaries-test--finder-dir))
                     (file-truename resolved)))))
      (delete-directory legacy-dir t))))

(ert-deftest lispm-desktop-boundaries-test-deps-reloads-already-loaded-legacy-finder ()
  "`lispm-desktop-deps-ensure' reloads bundled Finder and preserves custom or nil chooser."
  (let ((saved-choosing-p (and (fboundp 'lispm-finder-choosing-p)
                               (symbol-function 'lispm-finder-choosing-p)))
        (custom-chooser (lambda (&rest _) "/custom/file")))
    (unwind-protect
        (dolist (expected (list custom-chooser nil))
          (let ((lispm-ui-choose-file-function expected)
                (load-path (copy-sequence load-path)))
            (should (featurep 'lispm-finder))
            (fmakunbound 'lispm-finder-choosing-p)
            (should-not (fboundp 'lispm-finder-choosing-p))
            (lispm-desktop-deps-ensure 'lispm-finder)
            (should (fboundp 'lispm-finder-choosing-p))
            (should (eq lispm-ui-choose-file-function expected))))
      (when (and saved-choosing-p (not (fboundp 'lispm-finder-choosing-p)))
        (fset 'lispm-finder-choosing-p saved-choosing-p)))))

(ert-deftest lispm-desktop-boundaries-test-deps-prefers-monorepo-bundled-finder ()
  "`lispm-desktop-deps-ensure' resolves monorepo `../builtin/finder' ahead of legacy Finder."
  (let* ((tmp (make-temp-file "lispm-monorepo-" t))
         (desktop-dir (file-name-as-directory (expand-file-name "desktop" tmp)))
         (mono-finder (expand-file-name "builtin/finder" tmp))
         (legacy-dir (make-temp-file "lispm-legacy-ui-" t))
         (lispm-desktop-deps--directory desktop-dir)
         (load-path (cons legacy-dir (copy-sequence load-path))))
    (unwind-protect
        (progn
          (make-directory desktop-dir t)
          (make-directory mono-finder t)
          (with-temp-file (expand-file-name "lispm-finder.el" mono-finder)
            (insert ";;; lispm-finder.el --- Monorepo Finder  -*- lexical-binding: t; -*-\n"
                    ";; Version: 0.3.0\n"
                    "(provide 'lispm-finder)\n"))
          (with-temp-file (expand-file-name "lispm-finder.el" legacy-dir)
            (insert ";;; lispm-finder.el --- Legacy Finder  -*- lexical-binding: t; -*-\n"
                    ";; Version: 0.2.0\n"
                    "(provide 'lispm-finder)\n"))
          (lispm-desktop-deps-ensure 'lispm-finder)
          (let ((resolved (locate-library "lispm-finder")))
            (should resolved)
            (should (string-prefix-p (file-truename mono-finder)
                                     (file-truename resolved)))))
      (delete-directory tmp t)
      (delete-directory legacy-dir t))))

(provide 'lispm-desktop-boundaries-test)
;;; lispm-desktop-boundaries-test.el ends here
