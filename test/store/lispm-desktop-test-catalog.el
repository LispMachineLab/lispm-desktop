;;; lispm-desktop-test-catalog.el --- Catalog tests  -*- lexical-binding: t; -*-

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

(defmacro lispm-desktop-test--with-store (&rest body)
  "Run BODY with an App Store of its own: no catalog, nothing installed,
its clones in a temporary directory, Customize only setting what it saves.
Packages are installed in this Emacs, unless BODY binds
`lispm-desktop-store-install-in-background'."
  (declare (indent 0))
  `(let* ((lispm-desktop-store-directory (file-name-as-directory (make-temp-file "lispm-desktop-test-store" t)))
          (lispm-desktop-store-catalogs nil)
          (lispm-desktop-store--catalogs nil)
          (lispm-desktop-store-installed nil)
          (lispm-desktop-store-install-in-background nil)
          (lispm-desktop-store--jobs nil)
          (lispm-desktop-store--checking nil)
          (lispm-desktop-store--checked t)
          (lispm-desktop-apps lispm-desktop-apps)
          (lispm-desktop-apps--frontmost nil)
          (lispm-desktop-app-window--frames nil)
          (inhibit-message t))
     (cl-letf (((symbol-function 'customize-save-variable)
                (lambda (variable value &rest _) (set variable value))))
       (unwind-protect
           (progn ,@body)
         (when (timerp lispm-desktop-store--redraw-timer)
           (cancel-timer lispm-desktop-store--redraw-timer)
           (setq lispm-desktop-store--redraw-timer nil))
         (dolist (job lispm-desktop-store--jobs)
           (when (buffer-live-p (lispm-desktop-store-job-log job))
             (kill-buffer (lispm-desktop-store-job-log job))))
         (when (get-buffer lispm-desktop-store-buffer-name)
           (kill-buffer lispm-desktop-store-buffer-name))
         (delete-directory lispm-desktop-store-directory t)))))

(defconst lispm-desktop-test--listing
  '(:subtitle "A test item" :description "An item of the tests." :icon "test" :banner "test"
    :about "test" :author "LispM Test" :license "GPL-3.0-or-later")
  "The listing a test's catalog gives an application or an extension where
the test gives none of it.")

(defconst lispm-desktop-test--listing-files
  '(("icons/test.svg" . "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"16\" height=\"16\"/>")
    ("icons/test-32.svg" . "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"32\" height=\"32\"/>")
    ("banners/test.svg" . "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"480\" height=\"160\" viewBox=\"0 0 240 80\"/>")
    ("about/test.md" . "An item of the tests.\n"))
  "The files of `lispm-desktop-test--listing', as (FILE . TEXT)s.")

(defun lispm-desktop-test--listed (item)
  "Return ITEM of a test's catalog with the whole of its listing, as the
App Store lists only such items: what it gives none of from
`lispm-desktop-test--listing', an application in Utilities.  Items of
other kinds are as they are."
  (pcase item
    (`(,id . ,(and props (pred plistp) (guard (memq (plist-get props :kind) '(app extension)))))
     (let ((props (copy-sequence props)))
       (cl-loop for (key value) on (append lispm-desktop-test--listing
                                           (and (eq (plist-get props :kind) 'app) '(:category utilities)))
                by #'cddr
                unless (plist-member props key)
                do (setq props (append props (list key value))))
       (cons id props)))
    (_ item)))

(defun lispm-desktop-test--store-catalog (url items &optional files name)
  "Put a catalog at URL's clone holding ITEMS, each with the whole of its
listing (`lispm-desktop-test--listed'), and FILES, (FILE . TEXT)s, with
the listing's own; NAME it.  The catalog is listed and read."
  (let ((directory (lispm-desktop-store--catalog-directory url)))
    (make-directory directory t)
    (with-temp-file (expand-file-name "catalog.eld" directory)
      (prin1 `(:name ,(or name "Test Store") :items ,(mapcar #'lispm-desktop-test--listed items)) (current-buffer)))
    (pcase-dolist (`(,file . ,text) (append lispm-desktop-test--listing-files files))
      (let ((path (expand-file-name file directory)))
        (make-directory (file-name-directory path) t)
        (with-temp-file path (insert text))))
    (setq lispm-desktop-store-catalogs (append lispm-desktop-store-catalogs (list url)))
    (lispm-desktop-store-read-catalogs)))

(ert-deftest lispm-desktop-test-store-catalog-directory ()
  "A catalog is cloned in a directory named after its repository."
  (let ((lispm-desktop-store-directory "/tmp/store/"))
    (should (equal (lispm-desktop-store--catalog-directory "https://github.com/LispMachineLab/lispm-store")
                   "/tmp/store/LispMachineLab-lispm-store/"))
    (should (equal (lispm-desktop-store--catalog-directory "https://example.org/a/b.git/")
                   "/tmp/store/a-b/"))))

(defun lispm-desktop-test--git (directory &rest args)
  "Run git with ARGS in DIRECTORY, unsigned, as the tests' own author."
  (apply #'lispm-desktop-store--git directory
         "-c" "user.name=LispM Test" "-c" "user.email=test@example.org"
         "-c" "commit.gpgsign=false" "-c" "tag.gpgsign=false"
         args))

(ert-deftest lispm-desktop-test-store-fetches-catalogs ()
  "Checking for updates clones a catalog the first time and brings it to its
newest commit after, in the background; then the list shows what it holds."
  (skip-unless (executable-find "git"))
  (lispm-desktop-test--with-store
    (let ((source (make-temp-file "lispm-desktop-test-catalog" t)))
      (unwind-protect
          (cl-flet ((commit (items)
                      (with-temp-file (expand-file-name "catalog.eld" source)
                        (prin1 `(:name "Fetched" :items ,(mapcar #'lispm-desktop-test--listed items))
                               (current-buffer)))
                      (pcase-dolist (`(,file . ,text) lispm-desktop-test--listing-files)
                        (make-directory (file-name-directory (expand-file-name file source)) t)
                        (with-temp-file (expand-file-name file source) (insert text)))
                      (lispm-desktop-test--git source "add" ".")
                      (lispm-desktop-test--git source "commit" "--quiet" "-m" "Catalog"))
                    (check ()
                      (let ((done nil))
                        (lispm-desktop-store-check-for-updates (lambda () (setq done t)))
                        (with-timeout (30 (error "The catalogs were not fetched"))
                          (while (not done)
                            (accept-process-output nil 0.05))))))
            (lispm-desktop-test--git source "init" "--quiet")
            (commit '((calculator :kind app :name "Calculator" :command calc)))
            (setq lispm-desktop-store-catalogs (list source))
            (check)
            (should (equal (mapcar #'car (lispm-desktop-store-items)) '(calculator)))
            (should (equal (lispm-desktop-store--catalog-name source) "Fetched"))
            (should (stringp (plist-get (car lispm-desktop-store--catalogs) :commit)))
            (commit '((calculator :kind app :name "Calculator" :command calc)
                      (calendar :kind app :name "Calendar" :command calendar)))
            (check)
            (should (equal (mapcar #'car (lispm-desktop-store-items)) '(calculator calendar))))
        (delete-directory source t)))))

(ert-deftest lispm-desktop-test-store-loads-with-the-watch ()
  "The App Store's window has the watch on the pointer while this Emacs
installs or updates, waiting; not while the App Store checks its
catalogs, nor while an install runs in the background, its progress bar
showing, nor after: Emacs waits on neither."
  (lispm-desktop-test--with-store
    (let ((lispm-desktop-loading--loadings nil)
          (lispm-desktop-loading--shown nil)
          (during nil))
      (cl-flet ((note (&rest _) (push (mapcar #'car lispm-desktop-loading--loadings) during) "1.0")
                (job (action) (lispm-desktop-store--make-job
                               :id 'pkg :action action
                               :item '(pkg :kind app :name "Pkg" :command ignore :package pkg))))
        (cl-letf (((symbol-function 'lispm-desktop-loading--module-p) #'ignore)
                  ((symbol-function 'lispm-desktop-store--refresh-archives)
                   (lambda (then) (note) (funcall then)))
                  ((symbol-function 'lispm-desktop-store--checked-updates) #'ignore)
                  ((symbol-function 'lispm-desktop-store--render) #'ignore)
                  ((symbol-function 'lispm-desktop-store--install-package) #'note)
                  ((symbol-function 'package-upgrade) #'note)
                  ((symbol-function 'lispm-desktop-store--installed-as) #'ignore)
                  ((symbol-function 'lispm-desktop-store--updated-as) #'ignore)
                  ((symbol-function 'lispm-desktop-store--background-p) (lambda () t))
                  ((symbol-function 'lispm-desktop-store--spawn) #'note))
          (lispm-desktop-store-check-for-updates)
          (lispm-desktop-store--install-here (job 'install) nil)
          (lispm-desktop-store--update-here (job 'update))
          (lispm-desktop-store--start (job 'install))))
      (should (equal (reverse during) `(nil ,@(make-list 2 (list lispm-desktop-store-buffer-name)) nil)))
      (should-not lispm-desktop-loading--loadings))))

(ert-deftest lispm-desktop-test-store-refreshes-only-its-archives ()
  "The archives read anew are those holding, as last read, the packages of
the items installed from them, in their order; all of them when one such
package is in none.  Only those are downloaded, in the background."
  (lispm-desktop-test--with-store
    (let ((package-archives '(("gnu" . "https://elpa.gnu.org/packages/")
                              ("nongnu" . "https://elpa.nongnu.org/nongnu/")
                              ("melpa" . "https://melpa.org/packages/")))
          (package-archive-contents
           (list (list 'emms (package-desc-create :name 'emms :archive "gnu"))
                 (list 'magit (package-desc-create :name 'magit :archive "melpa")
                       (package-desc-create :name 'magit :archive "nongnu"))))
          (package--downloads-in-progress nil)
          (refreshed nil))
      (cl-flet ((archives (&rest packages)
                  (setq lispm-desktop-store-installed
                        (mapcar (lambda (package) (list package :kind 'app :package package)) packages))
                  (mapcar #'car (lispm-desktop-store--archives-to-refresh))))
        (should (equal (archives 'emms) '("gnu")))
        (should (equal (archives 'magit) '("nongnu" "melpa")))
        (should (equal (archives 'emms 'magit) '("gnu" "nongnu" "melpa")))
        (should (equal (archives 'emms 'gone) '("gnu" "nongnu" "melpa"))))
      (setq lispm-desktop-store-installed '((emms :kind app :package emms)
                                            (stickies :kind app :package (stickies :url "https://example.org/s"))))
      (cl-letf (((symbol-function 'package-refresh-contents)
                 (lambda (&optional async)
                   (should async)
                   (push (mapcar #'car package-archives) refreshed))))
        (let ((done nil))
          (lispm-desktop-store--refresh-archives (lambda () (setq done t)))
          (with-timeout (5 (error "The refresh did not end"))
            (while (not done) (accept-process-output nil 0.05)))))
      (should (equal refreshed '(("gnu"))))
      (should (= (length package-archives) 3)))))

(ert-deftest lispm-desktop-test-store-git-ignores-callers-repository ()
  "Git runs for the App Store in the directory given, whatever repository
an inherited GIT_DIR names."
  (let ((process-environment (cons "GIT_DIR=/nonexistent/.git" process-environment)))
    (should-not (member "GIT_DIR=/nonexistent/.git"
                        (seq-filter (lambda (entry) (string-prefix-p "GIT_DIR=" entry))
                                    (let ((env (lispm-desktop-store--git-environment)))
                                      ;; The first entry naming a variable wins.
                                      (seq-take env (seq-position env "GIT_DIR=/nonexistent/.git"))))))
    (should (equal (car (lispm-desktop-store--git-environment)) "GIT_DIR"))))

(ert-deftest lispm-desktop-test-store-main-file ()
  "A repository installed from its URL is the package of its main file:
named after the repository, at the top or in lisp/, else the one file with
a Version header."
  (let ((repository (make-temp-file "lispm-desktop-test-repo" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "lisp" repository))
          (with-temp-file (expand-file-name "lisp/foo.el" repository) (insert ";;; foo.el\n"))
          (with-temp-file (expand-file-name "lisp/foo-extra.el" repository) (insert ";;; extra\n"))
          (should (equal (file-name-nondirectory (lispm-desktop-store--main-file repository "emacs-foo"))
                         "foo.el"))
          (with-temp-file (expand-file-name "bar.el" repository)
            (insert ";;; bar.el\n;; Version: 1.0\n;;;###autoload\n(defun bar-open () (interactive))\n"))
          (should (equal (file-name-nondirectory (lispm-desktop-store--main-file repository "unrelated"))
                         "bar.el"))
          (should (equal (lispm-desktop-store--autoloaded-commands (expand-file-name "bar.el" repository))
                         '("bar-open"))))
      (delete-directory repository t))))

(ert-deftest lispm-desktop-test-store-item-validation ()
  "An item is listed only when well formed: a name, a kind the App Store
installs, files inside its catalog, a package pinned and built by no
command; an application opened by a command or a feature, an extension
loading a feature from a package of its own."
  (cl-flet ((valid (item) (lispm-desktop-store--item-valid-p (lispm-desktop-test--listed item))))
    (should (valid '(calc :kind app :name "Calculator" :command calc :category utilities :subtitle "Calc")))
    (should (valid '(e :kind app :name "E" :command e :package e)))
    (should (valid '(e :kind app :name "E" :feature e :package (e :url "u" :rev "r" :lisp-dir "lisp"))))
    (should (valid '(x :kind extension :name "X" :feature x :package (x :url "u" :rev "r")
                       :program "x" :install "brew install x")))
    (should-not (valid '(x :kind extension :name "X" :package (x :url "u" :rev "r"))))
    (should-not (valid '(x :kind extension :name "X" :feature x)))
    (should-not (valid '(x :kind extension :name "X" :feature x :package x :program x)))
    (should-not (valid '(e :kind app :name "E")))
    (should-not (valid '(e :kind app :name "E" :command e :subtitle 3)))
    (should-not (valid '(e :kind app :name "E" :command e :category "news")))
    (should-not (valid '(e :kind app :name "E" :command e :package (e :url "u"))))
    (should-not (valid '(e :kind app :name "E" :command e :package (e :url "u" :rev "r" :make "all"))))
    (should-not (valid '(e :kind app :name "E" :command e :package (e :url "u" :rev "r" :shell-command "x"))))
    (should-not (valid '(e :kind app :name "E" :command e :icon "../x")))
    (should-not (valid '(r :kind role :name "R" :file "roles/r.org")))
    (should-not (valid '("e" :kind app :name "E" :command e)))
    ;; Short of its listing, it is not listed.
    (should-not (lispm-desktop-store--item-valid-p '(calc :kind app :name "Calculator" :command calc
                                                          :category utilities :subtitle "Calc")))))

(defconst lispm-desktop-test--listed-app
  '(elfeed :kind app :name "Elfeed" :subtitle "Web feeds" :category news
           :description "A reader of web feeds." :icon "elfeed" :banner "elfeed" :about "elfeed"
           :author "Christopher Wellons" :license "Unlicense" :command elfeed
           :package (elfeed :url "https://github.com/skeeto/elfeed"
                            :rev "acbb86e342d2b8f85dfb30dce9df01db9a829c77"))
  "An application as a catalog lists it, everything said.")

(defun lispm-desktop-test--problems (item &optional severity)
  "Return the texts of what is wrong with ITEM, those of SEVERITY only
when given."
  (mapcan (pcase-lambda (`(,kind . ,text)) (and (or (null severity) (eq kind severity)) (list text)))
          (lispm-desktop-catalog-item-problems item)))

;; An item needing a newer Emacs is listed, but not installed.
(ert-deftest lispm-desktop-test-store-needs-a-newer-emacs ()
  "An item whose :emacs is newer than this Emacs shows Needs Emacs N on a
button that does nothing, says so on its page, and is not installed; one
whose :emacs this Emacs is installs as any other."
  (let ((newer (list :kind 'app :name "Doom" :emacs (1+ emacs-major-version)))
        (here (list :kind 'app :name "Doom" :emacs emacs-major-version)))
    (should (equal (lispm-desktop-store--action 'doom newer)
                   (list (format "Needs Emacs %d" (1+ emacs-major-version)))))
    (should (equal (lispm-desktop-store--action 'doom here) '("Get" . install)))
    (should (string-search (format "runs in Emacs %d or later" (1+ emacs-major-version))
                           (lispm-desktop-store--notes newer)))
    (should-error (lispm-desktop-store--check-program newer) :type 'user-error)
    (should-not (lispm-desktop-store--check-program here))))

(ert-deftest lispm-desktop-test-catalog-assets ()
  "A package's :assets are files with plain names, each from an https URL
and pinned by its SHA-256; anything else keeps the item out."
  (let* ((sha (make-string 64 ?a))
         (item (lambda (assets)
                 (cons 'elfeed
                       (append (lispm-desktop-store--plist-without (cdr lispm-desktop-test--listed-app) :package)
                               `(:package (elfeed :url "https://github.com/skeeto/elfeed"
                                                  :rev "acbb86e342d2b8f85dfb30dce9df01db9a829c77"
                                                  :assets ,assets)))))))
    (should-not (lispm-desktop-test--problems
                 (funcall item `(("elfeed-secrets.eld" :url "https://example.org/s.eld" :sha256 ,sha)))))
    (dolist (case `(((("../x" :url "https://example.org/x" :sha256 ,sha)) "not a plain file name")
                    ((("a/x" :url "https://example.org/x" :sha256 ,sha)) "not a plain file name")
                    (((".x" :url "https://example.org/x" :sha256 ,sha)) "not a plain file name")
                    ((("x" :url "http://example.org/x" :sha256 ,sha)) "https URL")
                    ((("x" :url "https://example.org/x" :sha256 "abc")) "64 hexadecimal digits")
                    ((("x" :url "https://example.org/x")) "64 hexadecimal digits")
                    ((("x" :url "https://example.org/x" :sha256 ,sha)
                      ("x" :url "https://example.org/y" :sha256 ,sha))
                     "twice")
                    ("x" ":assets is a list")))
      (pcase-let ((`(,assets ,said) case))
        (should (equal (list assets (and (seq-find (lambda (text) (string-search said text))
                                                   (lispm-desktop-test--problems (funcall item assets) 'error))
                                         t))
                       (list assets t)))))
    (should (seq-find (lambda (text) (string-search "only :url and :sha256" text))
                      (lispm-desktop-test--problems
                       (funcall item `(("x" :url "https://example.org/x" :sha256 ,sha :mode "600")))
                       'warning)))))

(ert-deftest lispm-desktop-test-store-fetch-assets ()
  "A package's :assets are downloaded beside it, each kept only when its
SHA-256 is the one pinned; a package installed already gets them too,
and package-vc is never given them."
  (let* ((directory (make-temp-file "lispm-desktop-assets" t))
         (package-alist (list (list 'mailpkg (package-desc-create :name 'mailpkg :dir directory))))
         (data "((google :client-secret \"s\"))\n")
         (sha (secure-hash 'sha256 data))
         (asked nil))
    (unwind-protect
        (cl-letf (((symbol-function 'lispm-desktop-store--download)
                   (lambda (url) (push url asked) data)))
          (lispm-desktop-store--fetch-assets
           'mailpkg `(("mailpkg-secrets.eld" :url "https://example.org/s.eld" :sha256 ,sha)))
          (should (equal asked '("https://example.org/s.eld")))
          (should (equal (with-temp-buffer
                           (insert-file-contents-literally (expand-file-name "mailpkg-secrets.eld" directory))
                           (buffer-string))
                         data))
          ;; Not the file pinned: the one there is kept, nothing else left.
          (should (string-search "not the file the catalog pins"
                                 (cadr (should-error (lispm-desktop-store--fetch-assets
                                                      'mailpkg `(("mailpkg-secrets.eld" :url "https://example.org/t"
                                                                  :sha256 ,(make-string 64 ?0))))))))
          (should (equal (directory-files directory nil "\\`[^.]\\|\\`\\.[^.]") '("mailpkg-secrets.eld")))
          (should-error (lispm-desktop-store--fetch-assets
                         'mailpkg `(("../out" :url "https://example.org/s.eld" :sha256 ,sha))))
          (should-not (file-exists-p (expand-file-name "out" (file-name-directory directory))))
          ;; Installed now, or already: the assets come beside it.
          (let ((installed nil) (fetched nil) (present nil))
            (cl-letf (((symbol-function 'package-installed-p) (lambda (_) present))
                      ((symbol-function 'package-vc-install) (lambda (spec rev) (push (list spec rev) installed)))
                      ((symbol-function 'lispm-desktop-store--fetch-assets)
                       (lambda (name assets) (push (cons name assets) fetched))))
              (let ((package `(mailpkg :url "https://example.org/mailpkg" :rev "r1"
                                       :assets (("f" :url "https://example.org/f" :sha256 ,sha)))))
                (should (equal (lispm-desktop-store--install-package package) "r1"))
                (should (equal installed '(((mailpkg :url "https://example.org/mailpkg") "r1"))))
                (setq present t)
                (lispm-desktop-store--install-package package)
                (should (= (length installed) 1))
                (should (equal fetched (make-list 2 (cons 'mailpkg (plist-get (cdr package) :assets))))))))
          ;; An update in the background passes them on.
          (let ((repinned nil) (head "r1"))
            (cl-letf (((symbol-function 'lispm-desktop-store--package-update-preflight)
                       (lambda (&rest _) "r2"))
                      ((symbol-function 'lispm-desktop-store--local-orphan-bytecode) #'ignore)
                      ((symbol-function 'lispm-desktop-store--git)
                       (lambda (_directory &rest args)
                         (should (equal args '("rev-parse" "HEAD")))
                         head))
                      ((symbol-function 'lispm-desktop-store--repin)
                       (lambda (&rest args) (setq repinned args head (cadr args)))))
              (should (equal (lispm-desktop-store-installer--update 'mailpkg "r2" "r1" '(("f")))
                             "r2"))
              (should (equal repinned '(mailpkg "r2" (("f"))))))))
      (delete-directory directory t))))

(ert-deftest lispm-desktop-test-catalog-item-problems ()
  "The format of a catalog's item is said once: an item listed with
everything is well; one the App Store cannot list, unsafe or short of
its listing, has errors, one not as a catalog should say it has
warnings only, and an item of a kind the App Store does not install has
neither."
  (should-not (lispm-desktop-catalog-item-problems lispm-desktop-test--listed-app))
  (should (lispm-desktop-catalog-item-valid-p lispm-desktop-test--listed-app))
  (let ((item (lambda (key value)
                (let ((props (lispm-desktop-store--plist-without (cdr lispm-desktop-test--listed-app) key)))
                  (cons 'elfeed (if value (append props (list key value)) props))))))
    ;; Short of what a catalog says: listed all the same.
    (dolist (case `((:subtitle "A subtitle much longer than a grid's tile" ":subtitle is at most 24")
                    (:category weather ":category is one of")
                    (:icon "Elfeed.svg" ":icon is NAME")
                    (:package (elfeed :url "http://example.org/e" :rev "acbb86e342d2b8f85dfb30dce9df01db9a829c77")
                              "https URL")
                    (:package (elfeed :url "https://example.org/e" :rev "acbb86e") "40-character")
                    (:feature elfeed "not both")
                    (:program "x" ":program is not a property of an app")
                    (:banner "Elfeed" ":banner is NAME of banners/NAME.svg")
                    (:author "Someone with a name far too long for a line of its page" ":author is at most")
                    (:license "the GPL, version 3" "SPDX")))
      (pcase-let ((`(,key ,value ,said) case))
        (let ((wrong (funcall item key value)))
          (should (lispm-desktop-catalog-item-valid-p wrong))
          (should (equal (list key (and (seq-find (lambda (text) (string-search said text))
                                                  (lispm-desktop-test--problems wrong 'warning))
                                        t))
                         (list key t))))))
    ;; Its listing it cannot do without.
    (should (equal (lispm-desktop-test--problems (cons 'elfeed '(:kind app :name "Elfeed" :command elfeed)) 'error)
                   '("it needs :subtitle" "it needs :description" "it needs :icon" "it needs :banner"
                     "it needs :about" "it needs :author" "it needs :license" "it needs :category")))
    ;; Unsafe or unreadable: left out.
    (dolist (case `((:name nil "needs :name")
                    (:command nil "needs :command")
                    (:command "elfeed" ":command is a command's name")
                    (:icon "../elfeed" ":icon names")
                    (:about "../../elfeed" ":about names about/NAME.md")
                    (:license 3 ":license is a string")
                    (:package (elfeed :url "https://example.org/e") "needs :rev")
                    (:package (elfeed :url "https://example.org/e" :rev "r" :make "all") ":make")
                    (:package (elfeed :url "https://example.org/e" :rev "r" :lisp-dir "/lisp") ":lisp-dir")
                    (:needs ((program "mpv" :for "playing" :brew "mpv; rm -rf ~")) "Homebrew")
                    (:requires elfeed ":requires")
                    (:emacs "32" ":emacs is the lowest major version")
                    (:emacs 29 ":emacs is the lowest major version")))
      (pcase-let ((`(,key ,value ,said) case))
        (let ((wrong (funcall item key value)))
          (should-not (lispm-desktop-catalog-item-valid-p wrong))
          (should (equal (list key (and (seq-find (lambda (text) (string-search said text))
                                                  (lispm-desktop-test--problems wrong 'error))
                                        t))
                         (list key t))))))
    (should (lispm-desktop-test--problems '(x :kind extension :name "X" :feature x) 'error))
    (should (lispm-desktop-catalog-item-valid-p (funcall item :emacs 32)))
    (should (equal (lispm-desktop-test--problems '(x :kind extension :name "X" :subtitle "X" :description "X."
                                                     :icon "x" :banner "x" :about "x" :author "X"
                                                     :license "MIT" :feature x :package x))
                   '("an extension's :package is (NAME :url URL :rev SHA), from git")))
    (let ((extension (lambda (&rest properties)
                       `(x :kind extension :name "X" :subtitle "X" :description "X." :icon "x"
                           :banner "x" :about "x" :author "X" :license "MIT" :feature x
                           :package (x :url "https://example.org/x"
                                       :rev "acbb86e342d2b8f85dfb30dce9df01db9a829c77")
                           ,@properties)))
          (holon '(program "holon" :for "running agents" :brew "holon-run/tap/holon")))
      ;; An extension may name its category, one of an extension's.
      (should-not (lispm-desktop-catalog-item-problems (funcall extension)))
      (should-not (lispm-desktop-catalog-item-problems (funcall extension :category 'ai-harness)))
      (should (equal (lispm-desktop-test--problems (funcall extension :category 'games))
                     '(":category is one of ai-harness")))
      (should (equal (lispm-desktop-test--problems (funcall extension :category "ai-harness"))
                     '(":category is a symbol")))
      ;; Its needs are an application's, a tap's formula among them; a
      ;; :program they install is one too many, never installed.
      (should-not (lispm-desktop-catalog-item-problems (funcall extension :needs (list holon))))
      (should (equal (lispm-desktop-test--problems
                      (funcall extension :needs '((program "holon" :for "running agents" :brew "holon; rm -rf ~")))
                      'error)
                     '("holon: :brew is the name of what Homebrew installs")))
      (should (equal (lispm-desktop-test--problems (funcall extension :program "holon" :needs (list holon)))
                     '(":program holon is one of its :needs, which install it: the need is enough"))))
    (should (equal (lispm-desktop-test--problems (funcall item :category 'ai-harness) 'warning)
                   (list (concat ":category is one of "
                                 (mapconcat #'symbol-name lispm-desktop-catalog-categories ", ")))))
    (should-not (lispm-desktop-catalog-item-problems '(reviewer :kind role :name "Reviewer" :file "roles/r.org")))
    (should (lispm-desktop-catalog-item-problems '("elfeed" :kind app)))))

(ert-deftest lispm-desktop-test-catalog-problems ()
  "A whole catalog's problems name their items: an ID given twice, an item
required that the catalog does not list as an application or extension,
a circle of requirements, and, given its clone, the files it lacks, its
icons, its banner and its introduction's images, and what is wrong with
its introduction."
  (let* ((directory (make-temp-file "lispm-desktop-test-catalog" t))
         (app (lambda (id &rest more)
                (let ((props (copy-sequence (cdr lispm-desktop-test--listed-app))))
                  (cl-loop for (key value) on more by #'cddr do (setq props (plist-put props key value)))
                  (cons id props))))
         (catalog `(:name "Test"
                    :items (,(funcall app 'elfeed)
                            ,(funcall app 'elfeed)
                            ,(funcall app 'a :requires '(b))
                            ,(funcall app 'b :requires '(a))
                            ,(funcall app 'c :requires '(reviewer))
                            ,(funcall app 'd :about "d")
                            ,(funcall app 'e :icon "gone" :banner "gone")
                            (reviewer :kind role :name "Reviewer" :file "roles/reviewer.org")))))
    (unwind-protect
        (progn
          (pcase-dolist (`(,file . ,text)
                         '(("icons/elfeed.svg" . "<svg/>") ("icons/elfeed-32.svg" . "<svg/>")
                           ("banners/elfeed.svg" . "<svg/>") ("about/elfeed.md" . "A reader: `<up>` goes up.\n")
                           ("about/d.md" . "# D\n\nSee <b>this</b>, and [run it](javascript:alert(1)).\n\n![a shot](https://example.org/a.png)\n\n![gone](images/gone.png)\n")))
            (make-directory (file-name-directory (expand-file-name file directory)) t)
            (with-temp-file (expand-file-name file directory) (insert text)))
          (with-temp-file (expand-file-name "catalog.eld" directory) (prin1 catalog (current-buffer)))
          (let* ((problems (lispm-desktop-catalog-problems (lispm-desktop-catalog-read directory) directory))
                 (texts (mapcar #'cdr problems)))
            (dolist (said '("elfeed: two items have this ID"
                            "c: it requires reviewer"
                            "its :requires go round in a circle"
                            "e: icons/gone.svg is missing"
                            "e: icons/gone-32.svg is missing"
                            "e: banners/gone.svg is missing"
                            "d: images/gone.png is missing"
                            "d: about/d.md has a heading of the first level"
                            "d: about/d.md holds HTML"
                            "d: about/d.md shows https://example.org/a.png from the network"
                            "d: about/d.md links to javascript:alert(1)"))
              (should (equal (list said (and (seq-find (lambda (text) (string-search said text)) texts) t))
                             (list said t))))
            (should-not (seq-find (lambda (text) (string-search "elfeed.svg is" text)) texts))
            (should-not (seq-find (lambda (text) (string-search "a.png is missing" text)) texts))
            ;; Code holding what reads as HTML, as Emacs's <up>, is code.
            (should-not (seq-find (lambda (text) (string-search "elfeed.md holds HTML" text)) texts))
            ;; Without its files an item is not listed; with them it is.
            (should (equal (mapcar #'car (seq-filter (lambda (item) (lispm-desktop-catalog-item-valid-p item directory))
                                                     (plist-get catalog :items)))
                           '(elfeed elfeed a b c)))
            (should (lispm-desktop-catalog-item-valid-p (funcall app 'e :icon "gone" :banner "gone")))
            (should (equal (lispm-desktop-store-check-catalog directory)
                           (lispm-desktop-catalog-problems catalog directory))))
          (should (equal (lispm-desktop-catalog-problems '(:name "x" :items 3))
                         '((error . "the catalog is (:name NAME :items ITEMS)")))))
      (delete-directory directory t))))

(ert-deftest lispm-desktop-test-catalog-agrees-with-the-store ()
  "The App Store installs the kinds the catalog's format names, and lists
its categories, an application's and then an extension's, besides All,
Extensions and Updates."
  (should (equal (mapcar #'car lispm-desktop-store-kinds) lispm-desktop-catalog-kinds))
  (should (equal (seq-difference (mapcar #'car lispm-desktop-store-categories) '(all extensions updates))
                 (append lispm-desktop-catalog-categories lispm-desktop-catalog-extension-categories)))
  (should (equal lispm-desktop-needs-kinds lispm-desktop-catalog-need-kinds)))

(ert-deftest lispm-desktop-test-store-catalogs-read ()
  "The catalogs are read as data: each item carries its catalog, an earlier
catalog's item hides a later one's of the same name, items wrongly given
are left out, items of other kinds, as LispM's roles, passed over without
a word, and those installed no catalog lists stay listed."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--store-catalog
     "https://example.org/first"
     '((calculator :kind app :name "Calculator" :command calc)
       (broken :kind app :name "Broken")))
    (let ((said nil))
      (cl-letf (((symbol-function 'message) (lambda (&rest args) (push (apply #'format args) said))))
        (lispm-desktop-test--store-catalog
         "https://example.org/second"
         '((calculator :kind app :name "Other Calculator" :command calc)
           (reviewer :kind role :name "Reviewer" :file "roles/reviewer.org")
           (unpinned :kind app :name "Unpinned" :command e :package (e :url "https://example.org/e"))
           (hermes :kind extension :name "Hermes" :feature lispm-hermes
                   :package (lispm-hermes :url "u" :rev "r")))))
      (should-not (seq-find (lambda (text) (string-search "reviewer" text)) said))
      ;; Why an item is left out is said; what a catalog only lacks is not.
      (should (seq-find (lambda (text) (and (string-search "unpinned" text) (string-search ":rev" text))) said))
      (should-not (seq-find (lambda (text) (string-search "hermes" text)) said)))
    (setq lispm-desktop-store-installed '((gone :kind app :name "Gone" :command gone)
                                          (old-role :kind role :name "Old" :file "roles/old.org")))
    (let ((items (lispm-desktop-store-items)))
      (should (equal (mapcar #'car items) '(calculator hermes gone)))
      (should (equal (plist-get (cdr (assq 'calculator items)) :name) "Calculator"))
      (should (equal (plist-get (cdr (assq 'calculator items)) :catalog) "https://example.org/first"))
      (should (equal (plist-get (cdr (assq 'hermes items)) :catalog) "https://example.org/second"))
      (should (equal (lispm-desktop-store--catalog-name "https://example.org/second") "Test Store")))))

(provide 'lispm-desktop-test-catalog)
;;; lispm-desktop-test-catalog.el ends here
