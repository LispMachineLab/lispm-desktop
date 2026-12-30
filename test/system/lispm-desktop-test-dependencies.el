;;; lispm-desktop-test-dependencies.el --- Dependencies tests  -*- lexical-binding: t; -*-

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

;; Loaded by lispm-desktop-test.el after the shared fixtures.

;;; Code:

(ert-deftest lispm-desktop-test-deps-release-tag ()
  "A project's latest release is its newest tag vX.Y.Z, compared as versions."
  (cl-letf (((symbol-function 'call-process)
             (lambda (&rest _)
               (insert "a1\trefs/tags/v0.9.0\nb2\trefs/tags/v0.10.0\nc3\trefs/tags/v0.10.0-rc1\nd4\trefs/tags/vx\n")
               0)))
    (should (equal (lispm-desktop-deps--release-tag "https://example.org/repo") "v0.10.0")))
  (cl-letf (((symbol-function 'call-process) (lambda (&rest _) 128)))
    (should-not (lispm-desktop-deps--release-tag "https://example.org/repo"))))

(ert-deftest lispm-desktop-test-store-installer-installs-lispm-libraries ()
  "A package requiring one of LispM's libraries that no archive holds has
it installed first, from git at its latest release, or the commit that
last changed its version before one; what is still missing is left for
package-vc to say."
  (let ((package-alist nil)
        (installed nil)
        (release "v0.1.0"))
    (cl-letf (((symbol-function 'package-vc-install)
               (lambda (package rev) (push (list package rev) installed)))
              ((symbol-function 'package-installed-p)
               (lambda (name &rest _) (seq-find (lambda (done) (eq (car (car done)) name)) installed)))
              ((symbol-function 'lispm-desktop-store--release-tag) (lambda (_url) release)))
      (should (equal (lispm-desktop-store-installer--libraries
                      (lambda (deps)
                        (should (equal deps '((lispm-ui (0 8 0)) (nowhere (1)))))
                        deps)
                      '((lispm-ui (0 8 0)) (nowhere (1))))
                     '((nowhere (1)))))
      (should (equal installed
                     '(((lispm-ui :url "https://github.com/LispMachineLab/lispm-ui") "v0.1.0"))))
      (setq installed nil release nil)
      (should-not (lispm-desktop-store-installer--libraries (lambda (_deps) '((lispm-ui (0 8 0))))
                                                            '((lispm-ui (0 8 0)))))
      (should (equal (cadr (car installed)) :last-release))
      ;; Nothing missing: nothing more installed.
      (setq installed nil)
      (should-not (lispm-desktop-store-installer--libraries #'ignore '((seq (2 24)))))
      (should-not installed))))

(ert-deftest lispm-desktop-test-deps-requirements ()
  "Of a package's requirements, those not installed are returned; Emacs never."
  (let ((file (make-temp-file "lispm-desktop-test-" nil ".el"
                              (concat ";;; lispm-desktop-test-pkg.el --- A test  -*- lexical-binding: t; -*-\n"
                                      ";; Version: 0.1\n"
                                      ";; Package-Requires: ((emacs \"30.1\") (lispm-desktop-test-missing \"1.0\"))\n"
                                      ";;; Commentary:\n;;; Code:\n"
                                      "(provide 'lispm-desktop-test-pkg)\n;;; lispm-desktop-test-pkg.el ends here\n"))))
    (unwind-protect
        (should (equal (mapcar #'car (lispm-desktop-deps--requirements file)) '(lispm-desktop-test-missing)))
      (delete-file file))))

(defun lispm-desktop-test--declared-packages ()
  "Return the packages the `use-package' declarations of lisp/ install from
the package archives: neither built in nor declared `:ensure nil'."
  (let ((found nil))
    (cl-labels ((walk (form)
                  (when (consp form)
                    (if (and (eq (car form) 'use-package) (symbolp (cadr form)))
                        (unless (or (let ((ensure (memq :ensure (cddr form))))
                                      (and ensure (null (cadr ensure))))
                                    (package-built-in-p (cadr form)))
                          (cl-pushnew (cadr form) found))
                      (while (consp form)
                        (walk (pop form)))))))
      (dolist (file (lispm-desktop-test--source-files))
        (with-temp-buffer
          (insert-file-contents file)
          (condition-case nil
              (while t (walk (read (current-buffer))))
            (end-of-file nil)))))
    found))

(ert-deftest lispm-desktop-test-deps-desktop-requires ()
  "lispm-desktop.el's Package-Requires lists the packages its `use-package'
declarations install, which LispM.app's installer counts; Evil, installed
once chosen, and EXWM, where used, are left out."
  (let ((required (with-temp-buffer
                    (insert-file-contents (expand-file-name "lisp/lispm-desktop.el" lispm-desktop-directory))
                    (delq 'emacs (mapcar #'car (package-desc-reqs (package-buffer-info))))))
        (declared (cl-set-difference (lispm-desktop-test--declared-packages) '(evil exwm))))
    (should (equal (sort (copy-sequence required) #'string<) (sort declared #'string<)))))

(ert-deftest lispm-desktop-test-deps-batch-progress ()
  "Each package installed is said with the how many-th it is of those the
desktop and its projects need, counted at the first; one beyond them counts
one more."
  (let ((said nil)
        (counted 0)
        (lispm-desktop-deps--progress nil))
    (cl-letf (((symbol-function 'package-compute-transaction)
               (lambda (&rest _) (cl-incf counted) (make-list 3 'package)))
              ((symbol-function 'lispm-desktop-deps--required) #'ignore)
              ((symbol-function 'send-string-to-terminal) (lambda (string) (push string said))))
      (dolist (name '(dash s magit treemacs))
        (lispm-desktop-deps--installing (package-desc-create :name name))))
    (should (= counted 1))
    (should (equal (nreverse said)
                   (mapcar (lambda (line) (concat "\n" lispm-desktop-deps-progress-tag line "\n"))
                           '("dash (1/3)" "s (2/3)" "magit (3/3)" "treemacs (4/4)"))))))

(ert-deftest lispm-desktop-test-deps-found-in-order ()
  "A project already on `load-path' is used as it is; else a checkout beside
the desktop's joins `load-path'; else package-vc installs its latest
release from its repository, lisp/ holding its sources."
  (let ((installed nil)
        (found nil)
        (load-path '("/elsewhere")))
    (cl-letf (((symbol-function 'locate-library) (lambda (&rest _) found))
              ((symbol-function 'lispm-desktop-deps--requirements) #'ignore)
              ((symbol-function 'lispm-desktop-deps--release-tag) #'ignore)
              ((symbol-function 'package-load-all-descriptors) #'ignore)
              ((symbol-function 'package-vc-install) (lambda (spec rev) (push (list spec rev) installed))))
      (setq found "/elsewhere/lispm-browser.el")
      (lispm-desktop-deps-ensure 'lispm-browser)
      (should (equal load-path '("/elsewhere")))
      (setq found nil)
      (cl-letf (((symbol-function 'lispm-desktop-deps--checkout)
                 (lambda (name) (and (equal name "lispm-agent") "/beside/lispm-agent/lisp"))))
        (lispm-desktop-deps-ensure 'lispm)
        (should (equal load-path '("/beside/lispm-agent/lisp" "/elsewhere")))
        (should-not installed)
        (lispm-desktop-deps-ensure 'lispm-browser))
      (should (equal installed '(((lispm-browser :url "https://github.com/LispMachineLab/lispm-browser"
                                                 :lisp-dir "lisp")
                                  :last-release)))))))

(ert-deftest lispm-desktop-test-deps-inactive-package ()
  "A project package-vc installs that package.el leaves inactive, as it
leaves one requiring another the desktop has as a checkout, LispM UI
requiring lispm-kit, is activated without its requirements; installed
already, inactive, it is activated, not installed again, though this
Emacs has not read which packages are installed."
  (let* ((desc (package-desc-create :name 'lispm-ui :kind 'vc :dir "/elpa/lispm-ui/"))
         (package-alist nil)
         (installed nil)
         (active nil))
    (cl-letf (((symbol-function 'locate-library)
               (lambda (&rest _) (and active "/elpa/lispm-ui/lispm-ui.el")))
              ((symbol-function 'lispm-desktop-deps--checkout) #'ignore)
              ((symbol-function 'lispm-desktop-deps--requirements) #'ignore)
              ((symbol-function 'lispm-desktop-deps--behind) #'ignore)
              ((symbol-function 'lispm-desktop-deps--release-tag) (lambda (_url) "v0.1.0"))
              ((symbol-function 'package-vc-install)
               (lambda (spec rev)
                 (push (list spec rev) installed)
                 (push (list 'lispm-ui desc) package-alist)))
              ((symbol-function 'package-activate-1)
               (lambda (pkg &rest _) (push pkg active)))
              ((symbol-function 'package-load-all-descriptors) #'ignore))
      (lispm-desktop-deps-ensure 'lispm-ui)
      (should (equal installed '(((lispm-ui :url "https://github.com/LispMachineLab/lispm-ui") "v0.1.0"))))
      (should (equal active (list desc)))
      ;; The next start: installed, left inactive again.
      (setq active nil)
      (lispm-desktop-deps-ensure 'lispm-ui)
      (should (= (length installed) 1))
      (should (equal active (list desc)))
      ;; An Emacs run with -Q, which has not read which packages are
      ;; installed: it reads it, and installs nothing again.
      (setq active nil package-alist nil)
      (cl-letf (((symbol-function 'package-load-all-descriptors)
                 (lambda () (push (list 'lispm-ui desc) package-alist))))
        (lispm-desktop-deps-ensure 'lispm-ui))
      (should (= (length installed) 1))
      (should (equal active (list desc))))))

(ert-deftest lispm-desktop-test-deps-kit-first ()
  "LispM Kit, which translates the desktop's words, is found or installed
before any of them is shown: lispm-desktop-deps.el loads without the
desktop's words, and says what it must in English until they are; a kit
without its engine is too old; installed, its latest release is, its
sources at the top of its repository."
  (let ((emacs (expand-file-name invocation-name invocation-directory)))
    (with-temp-buffer
      (should (eq 0 (call-process emacs nil t nil "-Q" "--batch"
                                  "-L" (expand-file-name "lisp" lispm-desktop-directory)
                                  "-l" "lispm-desktop-deps"
                                  "--eval" "(prin1 (list (featurep 'lispm-desktop-i18n) (featurep 'lispm-desktop-core) (lispm-desktop-deps--tr \"%s lacks %s\" \"kit\" \"words\")))")))
      (should (string-suffix-p "(nil nil \"kit lacks words\")" (buffer-string)))))
  (should (equal (plist-get (alist-get 'lispm-ui lispm-desktop-deps) :version) "0.14.5"))
  (let ((installed nil)
        (load-path '("/elsewhere")))
    (cl-letf (((symbol-function 'locate-library) #'ignore)
              ((symbol-function 'lispm-desktop-deps--checkout) #'ignore)
              ((symbol-function 'lispm-desktop-deps--requirements) #'ignore)
              ((symbol-function 'lispm-desktop-deps--release-tag) (lambda (_url) "v0.8.0"))
              ((symbol-function 'package-load-all-descriptors) #'ignore)
              ((symbol-function 'package-vc-install) (lambda (spec rev) (push (list spec rev) installed))))
      (lispm-desktop-deps-ensure 'lispm-ui))
    (should (equal installed '(((lispm-ui :url "https://github.com/LispMachineLab/lispm-ui") "v0.8.0"))))))

(ert-deftest lispm-desktop-test-deps-catch-up ()
  "A project lacking the library the desktop needs of it is brought up to
its latest release when package-vc installed it, in an Emacs of its own,
before anything of it loads; a checkout lacking it is an error saying
what to update."
  (let* ((desc (package-desc-create :name 'lispm :kind 'vc :dir "/elpa/lispm/"))
         (package-alist (list (list 'lispm desc)))
         (main "/elpa/lispm/lisp/lispm.el")
         (agents nil)
         (jobs nil))
    (cl-letf (((symbol-function 'locate-library)
               (lambda (file &rest _)
                 (pcase file
                   ("lispm.el" main)
                   ("lispm-agents-work" (and agents "/elpa/lispm/lisp/lispm-agents-work.el")))))
              ((symbol-function 'lispm-desktop-deps--requirements) #'ignore)
              ((symbol-function 'lispm-desktop-deps--release) (lambda (_) "0400"))
              ((symbol-function 'lispm-desktop-deps--git) (lambda (_directory &rest _) "0300"))
              ((symbol-function 'lispm-desktop-store-installer-call)
               (lambda (job) (push job jobs) (setq agents t) "0400"))
              (inhibit-message t))
      (lispm-desktop-deps-ensure 'lispm)
      (should (equal jobs '((update lispm "0400" "0300"))))
      ;; Up to date already: nothing is done.
      (lispm-desktop-deps-ensure 'lispm)
      (should (= (length jobs) 1))
      ;; A checkout lacking it.
      (setq agents nil main "/src/lispm-agent/lisp/lispm.el")
      (should (string-match-p "lispm-agent/lisp/ lacks lispm-agents-work"
                              (cadr (should-error (lispm-desktop-deps-ensure 'lispm)))))
      (should (= (length jobs) 1)))))

(ert-deftest lispm-desktop-test-deps-catch-up-checkout ()
  "A clean git checkout on a branch is fast-forwarded to its latest release;
a dirty checkout errors immediately without prompting or opening a progress screen."
  (let* ((root "/src/lispm-agent/")
         (main "/src/lispm-agent/lisp/lispm.el")
         (package-alist nil)
         (agents nil)
         (clean t)
         (preflighted nil)
         (merged nil)
         (prompted nil)
         (progress nil))
    (cl-letf (((symbol-function 'locate-library)
               (lambda (file &rest _)
                 (pcase file
                   ("lispm.el" main)
                   ("lispm-agents-work" (and agents "/src/lispm-agent/lisp/lispm-agents-work.el")))))
              ((symbol-function 'lispm-desktop-deps--version)
               (lambda (_) (if agents '(99 0 0) '(0 1 0))))
              ((symbol-function 'lispm-desktop-deps--requirements) #'ignore)
              ((symbol-function 'lispm-desktop-deps--checkout-root)
               (lambda (_) (and clean root)))
              ((symbol-function 'lispm-desktop-deps--release) (lambda (_) "0400"))
              ((symbol-function 'lispm-desktop-deps--git) (lambda (_directory &rest _) "0300"))
              ((symbol-function 'lispm-desktop-store-checkout-preflight)
               (lambda (dir rev from) (setq preflighted (list dir rev from)) rev))
              ((symbol-function 'lispm-desktop-store--git)
               (lambda (dir &rest args)
                 (setq merged (cons dir args) agents t)
                 ""))
              ((symbol-function 'lispm-desktop-deps--confirm-update)
               (lambda (&rest _) (setq prompted t) t))
              ((symbol-function 'lispm-desktop-assistant-ensure-progress)
               (lambda (status) (setq progress status)))
              (inhibit-message t))
      (let ((lispm-desktop-installer-screen--active nil)
            (lispm-desktop-setup--in-progress nil))
        (lispm-desktop-deps-ensure 'lispm))
      (should prompted)
      (should (equal progress "Updating component: lispm…"))
      (should (equal preflighted (list root "0400" "0300")))
      (should (equal merged (list root "merge" "--ff-only" "--quiet" "--no-autostash"
                                  "--no-overwrite-ignore" "0400")))
      ;; Dirty checkout errors without prompting or opening progress UI.
      (setq agents nil clean nil prompted nil progress nil)
      (should-error (lispm-desktop-deps-ensure 'lispm))
      (should-not prompted)
      (should-not progress))))

(ert-deftest lispm-desktop-test-deps-kernel ()
  "lispm-kernel is got as the other projects are: from a checkout beside the
desktop's, ../lispm-kernel, else its latest release with package-vc, its
newest tag, or what package-vc takes for it before the first."
  (let ((installed nil)
        (release nil)
        (load-path '("/elsewhere")))
    (cl-letf (((symbol-function 'locate-library) #'ignore)
              ((symbol-function 'lispm-desktop-deps--requirements) #'ignore)
              ((symbol-function 'lispm-desktop-deps--release-tag) (lambda (_url) release))
              ((symbol-function 'package-load-all-descriptors) #'ignore)
              ((symbol-function 'package-vc-install) (lambda (spec rev) (push (list spec rev) installed))))
      (cl-letf (((symbol-function 'lispm-desktop-deps--checkout)
                 (lambda (name) (and (equal name "lispm-kernel") "/beside/lispm-kernel/lisp"))))
        (lispm-desktop-deps-ensure 'lispm-kernel)
        (should (equal load-path '("/beside/lispm-kernel/lisp" "/elsewhere")))
        (should-not installed))
      (cl-letf (((symbol-function 'lispm-desktop-deps--checkout) #'ignore))
        (lispm-desktop-deps-ensure 'lispm-kernel))
      (should (equal installed '(((lispm-kernel :url "https://github.com/LispMachineLab/lispm-kernel"
                                                :lisp-dir "lisp")
                                  :last-release))))
      (setq release "v0.2.0" installed nil)
      (cl-letf (((symbol-function 'lispm-desktop-deps--checkout) #'ignore))
        (lispm-desktop-deps-ensure 'lispm-kernel))
      (should (equal installed '(((lispm-kernel :url "https://github.com/LispMachineLab/lispm-kernel"
                                                :lisp-dir "lisp")
                                  "v0.2.0"))))
      ;; Here without installing anything: on `load-path', or beside.
      (cl-letf (((symbol-function 'lispm-desktop-deps--checkout) #'ignore))
        (should-not (lispm-desktop-deps-present-p 'lispm-kernel)))
      (cl-letf (((symbol-function 'lispm-desktop-deps--checkout)
                 (lambda (name) (and (equal name "lispm-kernel") "/beside/lispm-kernel/lisp"))))
        (should (lispm-desktop-deps-present-p 'lispm-kernel))))))

(ert-deftest lispm-desktop-test-deps-libraries ()
  "A project whose sources are at the top of its repository, as a
library's, is its checkout itself and installs without a :lisp-dir; a
copy older than the :version the desktop needs is brought up to date
when package-vc installed it, else an error says what to update."
  (let* ((lispm-desktop-deps
          '((lispm-desktop-test-lib :url "https://example.org/lib" :checkout "lispm-desktop-test-lib"
                                    :version "0.2.0")))
         (beside (expand-file-name "../lispm-desktop-test-lib" lispm-desktop-directory))
         (installed nil)
         (main nil)
         (load-path '("/elsewhere")))
    (cl-letf (((symbol-function 'file-directory-p) (lambda (dir) (equal (directory-file-name dir) beside)))
              ((symbol-function 'locate-library) (lambda (file &rest _)
                                                   (and (equal file "lispm-desktop-test-lib.el") main)))
              ((symbol-function 'lispm-desktop-deps--requirements) #'ignore)
              ((symbol-function 'lispm-desktop-deps--release-tag) #'ignore)
              ((symbol-function 'package-load-all-descriptors) #'ignore)
              ((symbol-function 'package-vc-install) (lambda (spec rev) (push (list spec rev) installed))))
      ;; Beside the desktop, the checkout itself joins `load-path'.
      (should (equal (lispm-desktop-deps--checkout "lispm-desktop-test-lib") beside))
      (lispm-desktop-deps-ensure 'lispm-desktop-test-lib)
      (should (equal load-path (list beside "/elsewhere")))
      ;; Else installed from the top of its repository.
      (cl-letf (((symbol-function 'lispm-desktop-deps--checkout) #'ignore))
        (lispm-desktop-deps-ensure 'lispm-desktop-test-lib))
      (should (equal installed '(((lispm-desktop-test-lib :url "https://example.org/lib") :last-release))))
      ;; Older than the desktop needs: a checkout is an error saying so.
      (setq main "/src/lispm-desktop-test-lib/lispm-desktop-test-lib.el")
      (cl-letf (((symbol-function 'lispm-desktop-deps--version) (lambda (_) '(0 1 0))))
        (should (string-match-p "lispm-desktop-test-lib/ is older than 0\\.2\\.0"
                                (cadr (should-error (lispm-desktop-deps-ensure 'lispm-desktop-test-lib))))))
      (cl-letf (((symbol-function 'lispm-desktop-deps--version) (lambda (_) '(0 2 0))))
        (lispm-desktop-deps-ensure 'lispm-desktop-test-lib))
      ;; A main file saying no version is taken as it is.
      (cl-letf (((symbol-function 'lispm-desktop-deps--version) #'ignore))
        (lispm-desktop-deps-ensure 'lispm-desktop-test-lib)))))

(ert-deftest lispm-desktop-test-deps-requirements-found ()
  "A requirement found already is not installed from the package archives:
one on `load-path', as a checkout of a LispM library, or a project of the
desktop's here without installing."
  (let ((file (make-temp-file "lispm-desktop-test-" nil ".el"
                              (concat ";;; lispm-desktop-test-pkg.el --- A test  -*- lexical-binding: t; -*-\n"
                                      ";; Version: 0.1\n"
                                      ";; Package-Requires: ((emacs \"30.1\") (lispm-desktop-test-found \"0.1\")"
                                      " (lispm-browser \"0.1\") (lispm-desktop-test-missing \"1.0\"))\n"
                                      ";;; Commentary:\n;;; Code:\n"
                                      "(provide 'lispm-desktop-test-pkg)\n;;; lispm-desktop-test-pkg.el ends here\n")))
        (found (make-temp-file "lispm-desktop-test-found" t)))
    (unwind-protect
        (let ((load-path (cons found load-path)))
          (write-region "" nil (expand-file-name "lispm-desktop-test-found.el" found) nil 'silent)
          (cl-letf (((symbol-function 'lispm-desktop-deps-present-p) (lambda (feature) (eq feature 'lispm-browser))))
            (should (equal (mapcar #'car (lispm-desktop-deps--requirements file))
                           '(lispm-desktop-test-missing)))))
      (delete-file file)
      (delete-directory found t))))

(provide 'lispm-desktop-test-dependencies)
;;; lispm-desktop-test-dependencies.el ends here
