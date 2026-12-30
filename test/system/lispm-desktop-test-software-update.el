;;; lispm-desktop-test-software-update.el --- Software update tests  -*- lexical-binding: t; -*-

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

;;;; Software Update

(defmacro lispm-desktop-test--with-update (&rest body)
  "Run BODY with a Software Update of its own: nothing checked, found or
logged, its file a temporary one, installing as LispM quits."
  (declare (indent 0))
  `(let* ((lispm-desktop-update-file (make-temp-file "lispm-desktop-test-update" nil ".eld"))
          (lispm-desktop-update--checking nil)
          (lispm-desktop-update--checked nil)
          (lispm-desktop-update--waiting nil)
          (lispm-desktop-update--results nil)
          (lispm-desktop-update--log nil)
          (lispm-desktop-update--announced nil)
          (lispm-desktop-update--announced-kept nil)
          (lispm-desktop-update--requested nil)
          (lispm-desktop-update--reopen nil)
          (lispm-desktop-update--installed nil)
          (lispm-desktop-update--installed-generation 0)
          (lispm-desktop-update--working-out nil)
          (lispm-desktop-update--boot-commits nil)
          (lispm-desktop-update-check-automatically t)
          (lispm-desktop-update-schedule 'daily)
          (lispm-desktop-update-install-automatically t)
          (lispm-desktop-update-changed-hook nil)
          (inhibit-message t))
     (unwind-protect
         (progn ,@body)
       (delete-file lispm-desktop-update-file))))

(defun lispm-desktop-test--update-commit (directory file subject)
  "Commit FILE, made in the checkout DIRECTORY, with SUBJECT."
  (with-temp-file (expand-file-name file directory)
    (insert subject "\n"))
  (lispm-desktop-test--git directory "add" file)
  (lispm-desktop-test--git directory "commit" "--quiet" "-m" subject))

(defun lispm-desktop-test--update-push (directory file subject)
  "Commit FILE with SUBJECT in the clone DIRECTORY, and push it to its origin."
  (lispm-desktop-test--update-commit directory file subject)
  (lispm-desktop-test--git directory "push" "--quiet" "origin" "HEAD:main"))

(defun lispm-desktop-test--update-release (directory tag)
  "Release what the clone DIRECTORY holds as TAG, and push the tag."
  (lispm-desktop-test--git directory "tag" "-a" tag "-m" tag)
  (lispm-desktop-test--git directory "push" "--quiet" "origin" tag))

(defun lispm-desktop-test--update-repositories ()
  "Return (ROOT CHECKOUT WORK) of new repositories in ROOT: a bare origin
with a first commit on main, CHECKOUT a clone of it following main, as
install.sh clones, and WORK another, whose pushes are the updates."
  (let* ((root (file-name-as-directory (make-temp-file "lispm-desktop-test-update-repos" t)))
         (origin (concat root "origin.git"))
         (checkout (concat root "checkout/"))
         (work (concat root "work/")))
    (lispm-desktop-test--git root "init" "--quiet" "--bare" origin)
    (lispm-desktop-test--git origin "symbolic-ref" "HEAD" "refs/heads/main")
    (make-directory work)
    (lispm-desktop-test--git work "init" "--quiet")
    (lispm-desktop-test--git work "remote" "add" "origin" origin)
    (lispm-desktop-test--update-push work "a.txt" "First")
    (lispm-desktop-test--git root "clone" "--quiet" "--depth" "1" (concat "file://" origin) checkout)
    (list root checkout work)))

(defun lispm-desktop-test--update-check (directory)
  "Check the checkout DIRECTORY and return what was found."
  (let ((result 'pending))
    (lispm-desktop-update--check-checkout "Test" directory (lambda (found) (setq result found)))
    (with-timeout (30 (error "The checkout was not checked"))
      (while (eq result 'pending)
        (accept-process-output nil 0.05)))
    result))

(ert-deftest lispm-desktop-test-update-checks-and-installs ()
  "A check fetches the branch a checkout follows and its tags, and tells
what its latest release brings, changing nothing; commits not released
yet are no update.  Installing moves the checkout on to the release and
logs it, and the log is read back at the next start."
  (skip-unless (executable-find "git"))
  (lispm-desktop-test--with-update
    (pcase-let ((`(,root ,checkout ,work) (lispm-desktop-test--update-repositories)))
      (unwind-protect
          (let ((before (lispm-desktop-update--git checkout "rev-parse" "HEAD")))
            ;; Before the first release, there is nothing to update to.
            (lispm-desktop-test--update-push work "b.txt" "Second")
            (let ((result (lispm-desktop-test--update-check checkout)))
              (should (eq (plist-get result :state) 'current))
              (should-not (plist-get result :release)))
            (should (string-match-p "\\`[0-9a-f]+, [0-9-]+\\'" (lispm-desktop-update-version checkout)))
            (lispm-desktop-test--update-push work "c.txt" "Third")
            (lispm-desktop-test--update-release work "v0.2.0")
            (lispm-desktop-test--update-release work "v0.2.0-rc1")
            (lispm-desktop-test--update-push work "d.txt" "Fourth")
            (let ((result (lispm-desktop-test--update-check checkout)))
              (should (eq (plist-get result :state) 'update))
              (should (equal (plist-get result :release) "v0.2.0"))
              (should (equal (lispm-desktop-update-title result) "Test 0.2.0"))
              (should (equal (plist-get result :changes) '("Third" "Second")))
              (should (equal (plist-get result :from) before))
              (should (equal (plist-get result :to) (lispm-desktop-update--git work "rev-parse" "v0.2.0^{commit}")))
              (should-not (plist-get result :app))
              ;; Fetched only: the files are as they were.
              (should (equal (lispm-desktop-update--git checkout "rev-parse" "HEAD") before))
              (should-not (file-exists-p (expand-file-name "b.txt" checkout)))
              (should (equal (lispm-desktop-update-install (list result)) (list result)))
              (should (equal (lispm-desktop-update--git checkout "rev-parse" "HEAD") (plist-get result :to)))
              (should (file-exists-p (expand-file-name "c.txt" checkout)))
              (should-not (file-exists-p (expand-file-name "d.txt" checkout)))
              (should (equal (lispm-desktop-update-version checkout) "0.2.0"))
              (pcase-let ((`(,_time ,name ,from ,to ,changes) (car lispm-desktop-update--log)))
                (should (equal (list name from to changes)
                               (list "Test 0.2.0" before (plist-get result :to) '("Third" "Second")))))
              (let ((log lispm-desktop-update--log))
                (setq lispm-desktop-update--log nil)
                (lispm-desktop-update--load)
                (should (equal lispm-desktop-update--log log)))
              (should (eq (plist-get (lispm-desktop-test--update-check checkout) :state) 'current))
              ;; Past the release, as a developer's checkout on main is, it
              ;; is up to date too.
              (lispm-desktop-test--git checkout "merge" "--quiet" "--ff-only" "origin/main")
              (let ((result (lispm-desktop-test--update-check checkout)))
                (should (eq (plist-get result :state) 'current))
                (should (equal (plist-get result :release) "v0.2.0")))
              (should (string-match-p "\\`0\\.2\\.0\\+1, [0-9a-f]+\\'" (lispm-desktop-update-version checkout)))))
        (delete-directory root t)))))

(defun lispm-desktop-test--update-install (root tag)
  "Return a checkout of ROOT's origin made as install.sh makes one: cloned
shallow at the release TAG, on main following origin's main."
  (let ((checkout (concat root "installed/")))
    (lispm-desktop-test--git root "clone" "--quiet" "--depth" "1" "--branch" tag
                             (concat "file://" root "origin.git") checkout)
    (lispm-desktop-test--git checkout "remote" "set-branches" "origin" "main")
    (lispm-desktop-test--git checkout "fetch" "--quiet" "origin")
    (lispm-desktop-test--git checkout "checkout" "--quiet" "-B" "main")
    (lispm-desktop-test--git checkout "branch" "--quiet" "--set-upstream-to=origin/main" "main")
    checkout))

(ert-deftest lispm-desktop-test-update-changes-by-pull-request ()
  "An update lists what was merged since along the branch's own line: a
pull request by its title and number, a commit pushed straight by its
subject.  In a checkout cloned shallow at a release, as install.sh clones,
a pull request branched before the release brings no older history in."
  (skip-unless (executable-find "git"))
  (should (equal (lispm-desktop-update--changes
                  "Merge pull request #3 from a/b\x1f\x1e\nPlain\x1f\x1e\n\x1f\x1e")
                 '("Merge pull request #3 from a/b" "Plain")))
  (should-not (lispm-desktop-update--changes nil))
  (lispm-desktop-test--with-update
    (pcase-let ((`(,root ,_checkout ,work) (lispm-desktop-test--update-repositories)))
      (unwind-protect
          (let ((first (lispm-desktop-update--git work "rev-parse" "HEAD"))
                (branch (lispm-desktop-update--git work "rev-parse" "--abbrev-ref" "HEAD")))
            (lispm-desktop-test--update-push work "b.txt" "Second")
            (lispm-desktop-test--update-release work "v0.2.0")
            (let ((installed (lispm-desktop-test--update-install root "v0.2.0")))
              (should (equal (lispm-desktop-update-version installed) "0.2.0"))
              ;; A pull request branched from First, before the release.
              (lispm-desktop-test--git work "checkout" "--quiet" "-b" "fix" first)
              (lispm-desktop-test--update-commit work "fix.txt" "Mend the box")
              (lispm-desktop-test--git work "checkout" "--quiet" branch)
              (lispm-desktop-test--git work "merge" "--quiet" "--no-ff" "fix"
                                       "-m" "Merge pull request #26 from LispMachineLab/fix"
                                       "-m" "Stand the boxes clear of the corners")
              (lispm-desktop-test--update-push work "c.txt" "Straight to main")
              (lispm-desktop-test--update-release work "v0.2.1")
              (let ((result (lispm-desktop-test--update-check installed)))
                (should (eq (plist-get result :state) 'update))
                (should (equal (plist-get result :changes)
                               '("Straight to main" "Stand the boxes clear of the corners (#26)")))
                (should (lispm-desktop-update-install (list result)))
                (should (equal (lispm-desktop-update-version installed) "0.2.1")))))
        (delete-directory root t)))))

(defun lispm-desktop-test--update-shallow-package (root tag)
  "Return the package bar of ROOT's origin, as the App Store clones one in
ROOT's elpa/: shallow at the release TAG, following origin's main."
  (let ((package (concat root "elpa/bar/")))
    (lispm-desktop-test--git root "clone" "--quiet" "--depth" "1" "--branch" tag
                             (concat "file://" root "origin.git") package)
    (lispm-desktop-test--git package "remote" "set-branches" "origin" "main")
    (lispm-desktop-test--git package "fetch" "--quiet" "origin")
    (lispm-desktop-test--git package "remote" "set-head" "origin" "main")
    (file-name-as-directory (file-truename package))))

(ert-deftest lispm-desktop-test-update-keeps-shallow-checkouts-shallow ()
  "A check finding a new release fetches into a checkout cloned shallow, as
install.sh and the App Store clone them, only what the update needs: not
the history of every older release, nor the history behind a pull
request branched before the checkout's release, a film deleted long ago
in it.  The checkout stays shallow, and the update is found and
installed as in a whole clone; the desktop's own check of a package's
latest release fetches as little."
  (skip-unless (executable-find "git"))
  (lispm-desktop-test--with-update
    (pcase-let ((`(,root ,_checkout ,work) (lispm-desktop-test--update-repositories)))
      (unwind-protect
          (let* ((package-user-dir (concat root "elpa/"))
                 (branch (lispm-desktop-update--git work "rev-parse" "--abbrev-ref" "HEAD"))
                 (film (progn (lispm-desktop-test--update-push work "demo.gif" "A film")
                              (lispm-desktop-update--git work "rev-parse" "HEAD:demo.gif")))
                 (old (lispm-desktop-update--git work "rev-parse" "HEAD"))
                 (fork (progn (lispm-desktop-test--git work "rm" "--quiet" "demo.gif")
                              (lispm-desktop-test--git work "commit" "--quiet" "-m" "No films")
                              (lispm-desktop-test--git work "push" "--quiet" "origin" "HEAD:main")
                              (lispm-desktop-test--update-release work "v0.1.0")
                              (lispm-desktop-update--git work "rev-parse" "HEAD"))))
            (lispm-desktop-test--update-push work "b.txt" "Second")
            (lispm-desktop-test--update-release work "v0.2.0")
            (let ((installed (lispm-desktop-test--update-install root "v0.2.0"))
                  (package (lispm-desktop-test--update-shallow-package root "v0.2.0")))
              (cl-flet ((shallow-p (directory)
                          (should (equal (lispm-desktop-update--git directory "rev-parse" "--is-shallow-repository")
                                         "true"))
                          (should-not (lispm-desktop-update--git directory "cat-file" "-e" film))
                          (should-not (lispm-desktop-update--git directory "cat-file" "-e" old))
                          t))
                (should (shallow-p installed))
                (should (shallow-p package))
                ;; A pull request branched before the release, merged after.
                (lispm-desktop-test--git work "checkout" "--quiet" "-b" "fix" fork)
                (lispm-desktop-test--update-commit work "fix.txt" "Mend the box")
                (lispm-desktop-test--git work "checkout" "--quiet" branch)
                (lispm-desktop-test--git work "merge" "--quiet" "--no-ff" "fix"
                                         "-m" "Merge pull request #26 from LispMachineLab/fix"
                                         "-m" "Stand the boxes clear of the corners")
                (lispm-desktop-test--update-push work "c.txt" "Straight to main")
                (lispm-desktop-test--update-release work "v0.3.0")
                (let ((result (lispm-desktop-test--update-check installed))
                      (release (lispm-desktop-update--git work "rev-parse" "v0.3.0^{commit}")))
                  (should (eq (plist-get result :state) 'update))
                  (should (equal (plist-get result :release) "v0.3.0"))
                  (should (equal (plist-get result :to) release))
                  (should (equal (plist-get result :changes)
                                 '("Straight to main" "Stand the boxes clear of the corners (#26)")))
                  (should (shallow-p installed))
                  (should (lispm-desktop-update-install (list result)))
                  (should (equal (lispm-desktop-update-version installed) "0.3.0"))
                  (let ((result (lispm-desktop-test--update-check installed)))
                    (should (eq (plist-get result :state) 'current))
                    (should (equal (plist-get result :release) "v0.3.0")))
                  (should (shallow-p installed))
                  ;; A package, as Software Update checks one and as the
                  ;; desktop finds the release it needs.
                  (let ((result (lispm-desktop-test--update-check package)))
                    (should (eq (plist-get result :state) 'update))
                    (should (eq (plist-get result :package) 'bar))
                    (should (equal (plist-get result :to) release)))
                  (should (equal (lispm-desktop-deps--release package) release))
                  (should (shallow-p package))))))
        (delete-directory root t)))))

(ert-deftest lispm-desktop-test-update-leaves-checkouts-alone ()
  "A checkout with changes of its own, commits of its own, or on no branch
is left as it is; an update found is not installed once the checkout has
changes since."
  (skip-unless (executable-find "git"))
  (lispm-desktop-test--with-update
    (pcase-let ((`(,root ,checkout ,work) (lispm-desktop-test--update-repositories)))
      (unwind-protect
          (cl-flet ((reason () (let ((result (lispm-desktop-test--update-check checkout)))
                                 (should (eq (plist-get result :state) 'kept))
                                 (plist-get result :reason))))
            (lispm-desktop-test--update-push work "b.txt" "Second")
            (lispm-desktop-test--update-release work "v0.2.0")
            (with-temp-file (expand-file-name "a.txt" checkout) (insert "mine\n"))
            (should (equal (reason) "has changes of its own"))
            (lispm-desktop-test--git checkout "checkout" "--quiet" "--" "a.txt")
            (let ((result (lispm-desktop-test--update-check checkout))
                  (before (lispm-desktop-update--git checkout "rev-parse" "HEAD")))
              (should (eq (plist-get result :state) 'update))
              (with-temp-file (expand-file-name "a.txt" checkout) (insert "mine\n"))
              (should-not (lispm-desktop-update-install (list result)))
              (should (equal (lispm-desktop-update--git checkout "rev-parse" "HEAD") before))
              (should-not lispm-desktop-update--log))
            (lispm-desktop-test--git checkout "checkout" "--quiet" "--" "a.txt")
            (lispm-desktop-test--update-commit checkout "mine.txt" "Mine")
            (should (equal (reason) "has commits of its own"))
            (lispm-desktop-test--git checkout "checkout" "--quiet" "--detach")
            (should (equal (reason) "follows no branch")))
        (delete-directory root t)))))

(ert-deftest lispm-desktop-test-update-check-failure ()
  "A checkout whose repository cannot be reached is told of; the last check
then is not moved, so the next hour tries again.  A check that reached
every repository is kept for the next start."
  (skip-unless (executable-find "git"))
  (lispm-desktop-test--with-update
    (pcase-let ((`(,root ,checkout ,_work) (lispm-desktop-test--update-repositories)))
      (unwind-protect
          (cl-letf (((symbol-function 'lispm-desktop-update-checkouts)
                     (lambda (&optional callback)
                       (let ((checkouts (list (cons "Test" checkout))))
                         (if callback (funcall callback checkouts) checkouts)))))
            (cl-flet ((check ()
                        (let ((done 'pending) (changes 0))
                          (add-hook 'lispm-desktop-update-changed-hook (lambda () (cl-incf changes)))
                          (lispm-desktop-update-check (lambda (updates) (setq done updates)))
                          (should (lispm-desktop-update-checking-p))
                          ;; Asked again meanwhile: told once the check running ends.
                          (lispm-desktop-update-check (lambda (_updates) (cl-incf changes 10)))
                          (with-timeout (30 (error "Software Update did not check"))
                            (while (eq done 'pending)
                              (accept-process-output nil 0.05)))
                          (should (= changes 12))
                          (setq lispm-desktop-update-changed-hook nil)
                          done)))
              (lispm-desktop-test--git checkout "remote" "set-url" "origin" (concat root "missing.git"))
              (should-not (check))
              (should (eq (plist-get (car (lispm-desktop-update-results)) :state) 'failed))
              (should (stringp (plist-get (car (lispm-desktop-update-results)) :reason)))
              (should-not (lispm-desktop-update-last-check))
              (lispm-desktop-test--git checkout "remote" "set-url" "origin" (concat root "origin.git"))
              (should-not (check))
              (should (lispm-desktop-update-last-check))
              (let ((checked (lispm-desktop-update-last-check)))
                (setq lispm-desktop-update--checked nil)
                (lispm-desktop-update--load)
                (should (equal (lispm-desktop-update-last-check) checked)))))
        (delete-directory root t)))))

(ert-deftest lispm-desktop-test-update-app-needs-installer ()
  "An update changing install.sh, in the desktop's checkout, needs install.sh
while LispM.app runs: it is installed as LispM quits only when Restart to
Update asked for it, and install.sh is then run, after."
  (skip-unless (executable-find "git"))
  (lispm-desktop-test--with-update
    (pcase-let ((`(,root ,checkout ,work) (lispm-desktop-test--update-repositories)))
      (unwind-protect
          (let ((ran nil))
            (cl-letf (((symbol-function 'lispm-desktop-update--desktop-p) #'always)
                      ((symbol-function 'lispm-desktop-update-check-dependencies) #'always)
                      ((symbol-function 'lispm-desktop-update--app) (lambda () "/Applications/LispM.app"))
                      ((symbol-function 'lispm-desktop-update--run-installer)
                       (lambda (app reopen) (setq ran (list app reopen)))))
              (lispm-desktop-test--update-push work "install.sh" "Use a newer Emacs")
              (lispm-desktop-test--update-release work "v0.2.0")
              (let ((result (lispm-desktop-test--update-check checkout)))
                (should (plist-get result :app))
                (setq lispm-desktop-update--results (list result))
                (should (lispm-desktop-update-needs-installer-p))
                (should-not (lispm-desktop-update-installs-on-quit-p))
                (lispm-desktop-update--install-on-quit)
                (should-not ran)
                (should (equal (lispm-desktop-update--git checkout "rev-parse" "HEAD") (plist-get result :from)))
                (setq lispm-desktop-update--requested t
                      lispm-desktop-update--reopen t)
                (should (lispm-desktop-update-installs-on-quit-p))
                (lispm-desktop-update--install-on-quit)
                (should (equal ran '("/Applications/LispM.app" t)))
                (should (equal (lispm-desktop-update--git checkout "rev-parse" "HEAD") (plist-get result :to)))
                (should-not (lispm-desktop-update-updates))))
            ;; Out of LispM.app, as in a developer's own Emacs, the files are all.
            (cl-letf (((symbol-function 'lispm-desktop-update--app) #'ignore))
              (setq lispm-desktop-update--results (list '(:state update :app t)))
              (should-not (lispm-desktop-update-needs-installer-p))))
        (delete-directory root t)))))

(ert-deftest lispm-desktop-test-update-asking-waits ()
  "With Ask me before installing updates on, nothing installs as LispM
quits until Restart to Update asked for it; a batch Emacs never installs."
  (lispm-desktop-test--with-update
    (let ((installed 0))
      (cl-letf (((symbol-function 'lispm-desktop-update-install) (lambda (&rest _) (cl-incf installed)))
                ((symbol-function 'lispm-desktop-update--app) #'ignore))
        (setq lispm-desktop-update--results (list '(:name "Test" :state update))
              lispm-desktop-update-install-automatically nil)
        (lispm-desktop-update--install-on-quit)
        (should (= installed 0))
        (setq lispm-desktop-update--requested t)
        (lispm-desktop-update--install-on-quit)
        (should (= installed 1))
        (lispm-desktop-update--quit)
        (should (= installed 1))
        (setq lispm-desktop-update--results (list '(:name "Test" :state kept)))
        (should-not (lispm-desktop-update-installs-on-quit-p))))))

(ert-deftest lispm-desktop-test-update-restarts-when-disk-moved-since-boot ()
  "When a checkout on disk moved to a new release while LispM ran, Update Now
and the Software Update panel offer Restart to Update instead of reporting
LispM up to date, and restarting does not re-merge git on quit."
  (skip-unless (executable-find "git"))
  (lispm-desktop-test--with-update
    (pcase-let ((`(,root ,checkout ,work) (lispm-desktop-test--update-repositories)))
      (unwind-protect
          (cl-letf (((symbol-function 'lispm-desktop-update-checkouts)
                     (lambda (&optional callback)
                       (let ((checkouts (list (cons "Test" checkout))))
                         (if callback (funcall callback checkouts) checkouts)))))
            (lispm-desktop-update--record-boot-commits)
            (with-timeout (30 (error "Boot commits were not recorded"))
              (while (null lispm-desktop-update--boot-commits)
                (accept-process-output nil 0.05)))
            ;; External git pull advances the checkout on disk while LispM runs.
            (lispm-desktop-test--update-push work "b.txt" "Second")
            (lispm-desktop-test--update-release work "v0.2.0")
            (lispm-desktop-test--git checkout "pull" "--quiet" "--ff-only")
            (let ((alert-detail nil)
                  (restarted 0)
                  (checked nil))
              (cl-letf (((symbol-function 'lispm-ui-popup-available-p) #'always)
                        ((symbol-function 'lispm-ui-alert)
                         (lambda (_icon _message _choices &optional detail)
                           (setq alert-detail detail)
                           'restart))
                        ((symbol-function 'restart-emacs)
                         (lambda (&rest _) (cl-incf restarted))))
                (lispm-desktop-update-now)
                (with-timeout (30 (error "Update Now did not finish"))
                  (while (or (lispm-desktop-update-checking-p) (= restarted 0))
                    (accept-process-output nil 0.05)))
                (setq checked (lispm-desktop-update-restarts))
                (should-not (lispm-desktop-update-updates))
                (should (= (length checked) 1))
                (should (equal (lispm-desktop-update--summary checked) "Test 0.2.0"))
                (should (string-search "Test 0.2.0" alert-detail))
                (should (= restarted 1))
                (should-not lispm-desktop-update--requested)
                (should-not (lispm-desktop-update-installs-on-quit-p))
                ;; Unasked background checks do not interrupt when only disk moved.
                (setq alert-detail nil)
                (lispm-desktop-update--offer nil)
                (should-not alert-detail)
                (with-temp-buffer
                  (lispm-desktop-settings--update-status)
                  (should (string-search "Test 0.2.0" (buffer-string)))
                  (let ((pos (text-property-not-all (point-min) (point-max)
                                                    'lispm-ui-label nil)))
                    (should (equal (and pos (get-text-property pos 'lispm-ui-label))
                                   "Restart to Update")))))))
        (delete-directory root t)))))

(ert-deftest lispm-desktop-test-update-schedule ()
  "A check by itself is due once a day, or a week, has passed since the
last; with checking by itself off, none is made."
  (lispm-desktop-test--with-update
    (let ((checks 0))
      (cl-letf (((symbol-function 'lispm-desktop-update-check) (lambda (&rest _) (cl-incf checks))))
        (should (lispm-desktop-update--due-p))
        (setq lispm-desktop-update--checked (current-time))
        (should-not (lispm-desktop-update--due-p))
        (setq lispm-desktop-update--checked (time-subtract nil (* 2 24 60 60)))
        (should (lispm-desktop-update--due-p))
        (setq lispm-desktop-update-schedule 'weekly)
        (should-not (lispm-desktop-update--due-p))
        (setq lispm-desktop-update--checked (time-subtract nil (* 8 24 60 60)))
        (should (lispm-desktop-update--due-p))
        (lispm-desktop-update--tick)
        (should (= checks 1))
        (setq lispm-desktop-update-check-automatically nil)
        (lispm-desktop-update--tick)
        (should (= checks 1))))))

(ert-deftest lispm-desktop-test-update-announces-once ()
  "Updates a check of its own found are told of once: in a line when they
install as LispM quits, else by an alert, once Emacs is idle."
  (lispm-desktop-test--with-update
    (let ((said nil) (idle nil)
          (updates (list '(:name "LispM Desktop" :state update :release "v0.3.0" :to "abc"
                                 :changes ("A" "B")))))
      (cl-letf (((symbol-function 'message) (lambda (format &rest args) (push (apply #'format format args) said)))
                ((symbol-function 'run-with-idle-timer) (lambda (&rest args) (push args idle)))
                ((symbol-function 'lispm-desktop-update--app) #'ignore))
        (setq lispm-desktop-update--results updates)
        (lispm-desktop-update--announce updates)
        (lispm-desktop-update--announce updates)
        (should (= (length said) 1))
        (should (string-search "LispM Desktop 0.3.0, 2 changes" (car said)))
        (should-not idle)
        (setq lispm-desktop-update--announced nil
              lispm-desktop-update-install-automatically nil)
        (lispm-desktop-update--announce updates)
        (should (= (length said) 1))
        (should (equal (cddr (car idle)) '(lispm-desktop-update--offer nil)))))))

(ert-deftest lispm-desktop-test-update-announces-kept-release-once ()
  "Kept checkouts with a newer release emit a one-time notice without installing."
  (lispm-desktop-test--with-update
    (let ((said nil)
          (idle nil)
          (kept (list '(:name "LispM Agent" :state kept :reason "has changes of its own"
                              :release "v0.24.0" :from "old1" :to "new2"))))
      (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) said)))
                ((symbol-function 'run-with-idle-timer) (lambda (&rest args) (push args idle)))
                ((symbol-function 'lispm-desktop-update--app) #'ignore))
        (setq lispm-desktop-update--results kept)
        (lispm-desktop-update--announce nil)
        (lispm-desktop-update--announce nil)
        (should (= (length said) 1))
        (should (string-search "LispM Agent 0.24.0" (car said)))
        (should-not idle)
        ;; Current or up-to-date kept checkouts produce no notice.
        (setq said nil
              lispm-desktop-update--announced-kept nil
              lispm-desktop-update--results
              (list '(:name "LispM UI" :state kept :release "v0.9.0" :from "same" :to "same")
                    '(:name "LispM Desktop" :state current :release "v0.26.0" :from "x" :to "x")))
        (lispm-desktop-update--announce nil)
        (should-not said)))))

(ert-deftest lispm-desktop-test-update-offer ()
  "The alert offering to restart has Restart as its default only when the
check was asked for; without its window, a check of its own only says so."
  (lispm-desktop-test--with-update
    (let ((buttons nil) (restarted 0) (said nil))
      (cl-letf (((symbol-function 'lispm-ui-alert)
                 (lambda (_icon _message choices &optional _detail) (setq buttons choices) 'restart))
                ((symbol-function 'lispm-ui-popup-available-p) #'always)
                ((symbol-function 'lispm-desktop-update-restart) (lambda () (cl-incf restarted)))
                ((symbol-function 'lispm-desktop-update--app) #'ignore)
                ((symbol-function 'message) (lambda (&rest args) (push args said))))
        (setq lispm-desktop-update--results (list '(:name "LispM Agent" :state update :changes ("A"))))
        (lispm-desktop-update--offer t)
        (should (= restarted 1))
        (should (eq (nth 2 (assoc "Restart" buttons)) 'default))
        (lispm-desktop-update--offer nil)
        (should (= restarted 2))
        (should-not (nth 2 (assoc "Restart" buttons)))
        (cl-letf (((symbol-function 'lispm-ui-popup-available-p) #'ignore))
          (setq buttons nil)
          (lispm-desktop-update--offer nil)
          (should-not buttons)
          (should said))))))

(ert-deftest lispm-desktop-test-update-checkouts ()
  "The checkouts are the projects' git checkouts, each once, and the
packages package-vc installed from git, known by their names; a package
from the archives, in no checkout, is left out."
  (skip-unless (executable-find "git"))
  (let* ((root (file-name-as-directory (make-temp-file "lispm-desktop-test-update-projects" t)))
         (package-user-dir (concat root "elpa/"))
         (lispm-desktop-update-projects '(("One" . "one.el") ("Two" . "two.el") ("Package" . "three.el")
                                          ("Archive" . "four.el")))
         (files `(("one.el" . ,(concat root "repo/lisp/one.el"))
                  ("two.el" . ,(concat root "repo/lisp/two.el"))
                  ("three.el" . ,(concat root "elpa/three/lisp/three.el"))
                  ("four.el" . ,(concat root "elpa/four-1.0/four.el")))))
    (unwind-protect
        (progn
          (dolist (file files)
            (make-directory (file-name-directory (cdr file)) t)
            (write-region "" nil (cdr file)))
          (lispm-desktop-test--git (concat root "repo") "init" "--quiet")
          (lispm-desktop-test--git (concat root "elpa/three") "init" "--quiet")
          (cl-letf (((symbol-function 'locate-library)
                     (lambda (file &rest _) (cdr (assoc file files)))))
            (let ((checkouts (lispm-desktop-update-checkouts)))
              (should (equal checkouts
                             (list (cons "One" (file-name-as-directory (file-truename (concat root "repo"))))
                                   (cons "Package" (file-name-as-directory
                                                    (file-truename (concat root "elpa/three")))))))
              (should-not (lispm-desktop-update--package (cdar checkouts)))
              (should (eq (lispm-desktop-update--package (cdadr checkouts)) 'three))
              ;; The same, git running in the background.
              (let ((later 'pending))
                (should-not (lispm-desktop-update-checkouts (lambda (found) (setq later found))))
                (with-timeout (10 (error "Software Update found no checkouts"))
                  (while (eq later 'pending)
                    (accept-process-output nil 0.02)))
                (should (equal later checkouts))))))
      (delete-directory root t))))

(ert-deftest lispm-desktop-test-update-installed-in-the-background ()
  "What the checkouts hold is worked out in the background, git describing
each at once: nil until then, the change hook run once it is known; a
check or an install forgets it, and what was being worked out then is
not kept."
  (skip-unless (executable-find "git"))
  (lispm-desktop-test--with-update
    (pcase-let ((`(,root ,checkout ,_work) (lispm-desktop-test--update-repositories)))
      (unwind-protect
          (let ((changes 0)
                (lispm-desktop-update-changed-hook nil))
            (add-hook 'lispm-desktop-update-changed-hook (lambda () (cl-incf changes)))
            (cl-letf (((symbol-function 'lispm-desktop-update-checkouts)
                       (lambda (&optional callback)
                         (let ((checkouts (list (cons "Test" checkout))))
                           (if callback (funcall callback checkouts) checkouts)))))
              (should-not (lispm-desktop-update-installed))
              (should-not (lispm-desktop-update-installed))
              (with-timeout (10 (error "Software Update worked out nothing"))
                (while (zerop changes)
                  (accept-process-output nil 0.02)))
              (should (= changes 1))
              (should (equal (lispm-desktop-update-installed)
                             (list (list "Test" checkout (lispm-desktop-update-version checkout)))))
              (should (string-match-p "\\`[0-9a-f]+, [0-9-]+\\'" (nth 2 (car (lispm-desktop-update-installed)))))
              ;; Forgotten meanwhile: what was worked out is not kept.
              (lispm-desktop-update--forget-installed)
              (should-not (lispm-desktop-update-installed))
              (lispm-desktop-update--forget-installed)
              (with-timeout (10 (error "Software Update worked out nothing"))
                (while (= changes 1)
                  (accept-process-output nil 0.02)))
              (should-not lispm-desktop-update--installed)
              (should-not (lispm-desktop-update-installed))
              (with-timeout (10 (error "Software Update worked out nothing"))
                (while (= changes 2)
                  (accept-process-output nil 0.02)))
              (should (lispm-desktop-update-installed)))
            (should (= changes 3)))
        (delete-directory root t)))))

(defun lispm-desktop-test--update-package (root tag)
  "Return the package foo of ROOT's origin, made as package-vc makes one
in ROOT's elpa/ and updated as the App Store updates one: a clone, its
release TAG checked out on no branch."
  (let ((package (concat root "elpa/foo/")))
    (lispm-desktop-test--git root "clone" "--quiet" (concat "file://" root "origin.git") package)
    (lispm-desktop-test--git package "checkout" "--quiet" "--detach" tag)
    (file-name-as-directory (file-truename package))))

(ert-deftest lispm-desktop-test-update-packages ()
  "A package package-vc installed from git is checked as a checkout is,
on no branch following its origin's main, and installed as the App Store
updates one: checked out at the release and built again, in an Emacs of
its own.  It goes before the checkouts, which wait while it fails."
  (skip-unless (executable-find "git"))
  (lispm-desktop-test--with-update
    (pcase-let ((`(,root ,checkout ,work) (lispm-desktop-test--update-repositories)))
      (unwind-protect
          (let ((package-user-dir (concat root "elpa/"))
                (jobs nil)
                (fails nil))
            (lispm-desktop-test--update-push work "b.txt" "Second")
            (lispm-desktop-test--update-release work "v0.1.0")
            (let ((package (lispm-desktop-test--update-package root "v0.1.0")))
              (lispm-desktop-test--update-push work "c.txt" "Third")
              (lispm-desktop-test--update-release work "v0.2.0")
              (lispm-desktop-test--update-push work "d.txt" "Fourth")
              (cl-letf (((symbol-function 'lispm-desktop-store-installer-call)
                         (lambda (job)
                           (push job jobs)
                           (when fails (error "No network"))
                           (pcase-let ((`(update ,_ ,rev ,_) job))
                             (lispm-desktop-test--git package "checkout" "--quiet" "--detach" rev)
                             rev))))
                (let ((update (lispm-desktop-test--update-check package))
                      (other (lispm-desktop-test--update-check checkout))
                      (release (lispm-desktop-update--git work "rev-parse" "v0.2.0^{commit}")))
                  (should (eq (plist-get update :state) 'update))
                  (should (eq (plist-get update :package) 'foo))
                  (should (equal (plist-get update :release) "v0.2.0"))
                  (should (equal (plist-get update :to) release))
                  (should (equal (plist-get update :changes) '("Third")))
                  (should (eq (plist-get other :state) 'update))
                  (should-not (plist-get other :package))
                  ;; The package fails: the checkout waits.
                  (setq fails t)
                  (should-not (lispm-desktop-update-install (list other update)))
                  (should (equal (car jobs) `(update foo ,release ,(plist-get update :from))))
                  (should (equal (lispm-desktop-update--git checkout "rev-parse" "HEAD") (plist-get other :from)))
                  ;; Then both, the package first.
                  (setq fails nil jobs nil)
                  (should (equal (lispm-desktop-update-install (list other update)) (list update other)))
                  (should (equal (length jobs) 1))
                  (should (equal (lispm-desktop-update--git package "rev-parse" "HEAD") release))
                  (should (equal (lispm-desktop-update--git checkout "rev-parse" "HEAD") release))
                  (should (equal (lispm-desktop-update-version package) "0.2.0"))
                  (should (eq (plist-get (lispm-desktop-test--update-check package) :state) 'current))))))
        (delete-directory root t)))))

(ert-deftest lispm-desktop-test-update-installer-command ()
  "install.sh runs once this Emacs has quit, for the checkouts' home and
the application's folder, opening LispM after only when restarting."
  (let* ((lispm-desktop-directory "/Users/me/.lispm/lispm-desktop/")
         (command (lispm-desktop-update--installer-command "/Applications/LispM.app" t)))
    (should (string-search (format "kill -0 %d" (emacs-pid)) command))
    (should (string-search "LISPM_HOME=/Users/me/.lispm " command))
    (should (string-search "LISPM_APP_DIR=/Applications " command))
    (should (string-search "LISPM_OPEN=1" command))
    (should (string-search "/Users/me/.lispm/lispm-desktop/install.sh" command))
    (should (string-search "LISPM_OPEN=0" (lispm-desktop-update--installer-command "/Applications/LispM.app" nil)))))

(provide 'lispm-desktop-test-software-update)
;;; lispm-desktop-test-software-update.el ends here
