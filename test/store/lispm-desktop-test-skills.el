;;; lispm-desktop-test-skills.el --- Skills tests  -*- lexical-binding: t; -*-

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

(defvar lispm-terminal-leave-function)

;;;; Skills the App Store installs

;; LispM Agent's hook, which its main branch may not have yet, and the
;; hooks `lispm-desktop-setup-lispm' adds to, bound by the tests.
(defvar lispm-skill-sources)
(defvar lispm-chat-mode-hook)
(defvar lispm-session-mode-hook)
(defvar lispm-state-change-functions)
(defvar lispm-title-change-functions)
(defvar lispm-language-functions)

(defvar lispm-desktop-test--evaluated nil
  "Non-nil once a skill's code ran, which reading it never does.")

(defconst lispm-desktop-test--skill-text
  "#+title: Calculate
#+description: Lets agents calculate.

Use it.

#+begin_src emacs-lisp :lispm load
(defvar lispm-desktop-test--skill-version 1)
#+end_src
"
  "A skill's file, as a test's catalog holds it.")

(defun lispm-desktop-test--skill-catalog (&optional more files)
  "Put a test's catalog at https://example.org/store holding Calculator,
built into Emacs, and the skill calc-help that comes with it, its file
`lispm-desktop-test--skill-text'; MORE items and FILES, (FILE . TEXT)s,
besides."
  (lispm-desktop-test--store-catalog
   "https://example.org/store"
   (append '((calculator :kind app :name "Calculator" :command calc)
             (calc-help :kind skill :name "Calculate" :description "Lets agents calculate."
                        :file "skills/calc-help.org" :requires (calculator)))
           more)
   (cons (cons "skills/calc-help.org" lispm-desktop-test--skill-text) files)))

(defun lispm-desktop-test--text-of (file)
  "Return the text of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun lispm-desktop-test--change-skill (text)
  "Have the test's catalog's clone hold TEXT as calc-help's file, as after
a check of the catalogs, and read the catalogs again."
  (with-temp-file (lispm-desktop-store--file '(:catalog "https://example.org/store") "skills/calc-help.org")
    (insert text))
  (lispm-desktop-store-read-catalogs))

(ert-deftest lispm-desktop-test-catalog-skill-problems ()
  "A skill has its name and description, its file skills/ID.org or
skills/ID/, and the items it :requires; its file says its title and its
description, and its code reads whole, read and never evaluated.  A
skill requiring nothing, or nothing its catalog lists as an application
or an extension, is a problem."
  (let ((directory (make-temp-file "lispm-desktop-test-catalog" t))
        (skill (lambda (id &rest more)
                 (let ((props (list :kind 'skill :name "Good" :description "Lets agents do good."
                                    :file (format "skills/%s.org" id) :requires '(app))))
                   (cl-loop for (key value) on more by #'cddr do (setq props (plist-put props key value)))
                   (cons id props)))))
    (unwind-protect
        (progn
          (pcase-dolist (`(,file . ,text)
                         `(("skills/good.org" . ,lispm-desktop-test--skill-text)
                           ("skills/dir/SKILL.org" . ,lispm-desktop-test--skill-text)
                           ("skills/evaluated.org"
                            . "#+title: E\n#+description: E.\n\n#+begin_src emacs-lisp :lispm load\n(setq lispm-desktop-test--evaluated t)\n#+end_src\n")
                           ("skills/bad.org" . "#+title: Bad\n\n#+begin_src emacs-lisp :lispm load\n(defun bad (\n#+end_src\n")
                           ("skills/open.org" . "#+title: Open\n#+description: Open.\n\n#+begin_src emacs-lisp :lispm load\n(ignore)\n")))
            (make-directory (file-name-directory (expand-file-name file directory)) t)
            (with-temp-file (expand-file-name file directory) (insert text)))
          (cl-flet ((errors (item)
                      (lispm-desktop-catalog-errors (lispm-desktop-catalog-item-problems item directory)))
                    (says (said texts) (and (seq-find (lambda (text) (string-search said text)) texts) t)))
            (should-not (lispm-desktop-catalog-item-problems (funcall skill 'good) directory))
            (should (lispm-desktop-catalog-skill-valid-p (funcall skill 'dir :file "skills/dir/") directory))
            (let ((lispm-desktop-test--evaluated nil))
              (should (lispm-desktop-catalog-skill-valid-p (funcall skill 'evaluated) directory))
              (should-not lispm-desktop-test--evaluated))
            (should (says "needs :requires" (errors (funcall skill 'good :requires nil))))
            (should (says ":requires is a list" (errors (funcall skill 'good :requires 'app))))
            (should (says ":file is \"skills/good.org\"" (errors (funcall skill 'good :file "skills/other.org"))))
            (should (says ":file is" (errors (funcall skill 'good :file "skills/../good.org"))))
            (should (says "lower-case" (errors (funcall skill 'Good :file "skills/Good.org"))))
            (should (says "needs :description" (errors (funcall skill 'good :description nil))))
            (should (says "skills/gone.org is missing" (errors (funcall skill 'gone))))
            (should (says "skills/bad.org needs #+description:" (errors (funcall skill 'bad))))
            (should (says "skills/bad.org:3: the code does not read" (errors (funcall skill 'bad))))
            (should (says "skills/open.org:4: the block is not closed" (errors (funcall skill 'open))))
            ;; Without its clone, only what the catalog says is looked at.
            (should-not (lispm-desktop-catalog-item-problems (funcall skill 'gone)))
            (should-not (lispm-desktop-catalog-item-valid-p (funcall skill 'good) directory))
            ;; A whole catalog: a skill requiring what it lists as no
            ;; application or extension.
            (let ((texts (mapcar #'cdr (lispm-desktop-catalog-problems
                                        `(:name "Test"
                                          :items (,(cons 'app (cdr lispm-desktop-test--listed-app))
                                                  ,(funcall skill 'good)
                                                  ,(funcall skill 'dir :file "skills/dir/" :requires '(app role))
                                                  (role :kind role :name "Role" :file "roles/role.org")))))))
              (should (says "dir: it requires role, which is no application or extension" texts))
              (should-not (says "good:" texts)))))
      (delete-directory directory t))))

(ert-deftest lispm-desktop-test-store-skill-comes-with-its-app ()
  "A skill is never in the grid nor installed on its own: installing what
it requires copies its file to the App Store's skills, kept with the
hash of the copy, and the item's page names it; uninstalling that
deletes the copy and forgets it, the alert saying so."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--skill-catalog)
    (let ((copy (expand-file-name "calc-help.org" (lispm-desktop-store-skill-directory))))
      (should (equal (mapcar #'car (lispm-desktop-store-items)) '(calculator)))
      (should (equal (mapcar #'car (lispm-desktop-store--skills)) '(calc-help)))
      (should (equal (lispm-desktop-store--skill-lines 'calculator)
                     '("For agents: Calculate — Lets agents calculate.")))
      (should (equal (mapcar #'car (lispm-desktop-store--skills-coming (lispm-desktop-store--to-install 'calculator)))
                     '(calc-help)))
      (lispm-desktop-store-install 'calculator)
      (should (equal (lispm-desktop-test--text-of copy) lispm-desktop-test--skill-text))
      (let ((kept (lispm-desktop-store--installed 'calc-help)))
        (should (eq (plist-get kept :kind) 'skill))
        (should (equal (plist-get kept :installed) (secure-hash 'sha256 lispm-desktop-test--skill-text)))
        (should (equal (plist-get kept :catalog) "https://example.org/store"))
        (should (equal (plist-get kept :requires) '(calculator)))
        (should-not (plist-member kept :hash)))
      ;; Still in no grid, never an item to update, nor requiring.
      (should (equal (mapcar #'car (lispm-desktop-store-items)) '(calculator)))
      (should-not (lispm-desktop-store-updates))
      (should-not (lispm-desktop-store--requirers 'calculator))
      (should-not (lispm-desktop-store--skills-coming (lispm-desktop-store--to-install 'calculator)))
      (should (string-search "Agents no longer find its skill “Calculate”."
                             (lispm-desktop-store--remove-detail 'calculator
                                                                 (lispm-desktop-store--installed 'calculator))))
      (cl-letf (((symbol-function 'lispm-desktop-store--confirm) (lambda (&rest _) t)))
        (lispm-desktop-store-uninstall 'calculator))
      (should-not (file-exists-p copy))
      (should-not lispm-desktop-store-installed))))

(ert-deftest lispm-desktop-test-store-skill-in-install-alert ()
  "The alert installing an item says the skills coming with it, and what
it brings shows them; a skill requiring two items comes once both are."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--store-catalog
     "https://example.org/store"
     '((elfeed :kind app :name "Elfeed" :command elfeed :category news
               :package (elfeed :url "https://example.org/elfeed" :rev "0123456789abcdef"))
       (ext :kind extension :name "Ext" :feature lispm-desktop-test-ext
            :package (lispm-desktop-test-ext :url "https://example.org/ext" :rev "fedcba9876543210"))
       (feeds :kind skill :name "Read feeds" :description "Lets agents read feeds."
              :file "skills/feeds.org" :requires (elfeed))
       (both :kind skill :name "Both" :description "Lets agents use both."
             :file "skills/both/" :requires (elfeed ext)))
     `(("skills/feeds.org" . ,lispm-desktop-test--skill-text)
       ("skills/both/SKILL.org" . ,lispm-desktop-test--skill-text)
       ("skills/both/notes.txt" . "More.\n")))
    (let ((asked nil))
      (cl-letf (((symbol-function 'lispm-desktop-store--confirm)
                 (lambda (question detail preview _) (push (list question detail preview) asked) t)))
        (should (lispm-desktop-store--confirm-install (lispm-desktop-store--to-install 'elfeed))))
      (pcase-let ((`((,question ,detail ,preview)) asked))
        (should (equal question "Install “Elfeed”?"))
        (should (string-search "It brings agents the skill “Read feeds”." detail))
        (should (string-search "* Read feeds, skill for agents\n\nLets agents read feeds." preview))
        (should-not (string-search "Both" preview))))
    (should (equal (mapcar #'car (lispm-desktop-store--skills-coming
                                  (list (assq 'elfeed (lispm-desktop-store-items))
                                        (assq 'ext (lispm-desktop-store-items)))))
                   '(feeds both)))
    ;; Installed as the catalog lists them; a directory comes whole.
    (setq lispm-desktop-store-installed '((elfeed :kind app :name "Elfeed" :installed "0123456789abcdef")))
    (lispm-desktop-store--sync-skills)
    (should (equal (mapcar #'car lispm-desktop-store-installed) '(elfeed feeds)))
    (setq lispm-desktop-store-installed (append lispm-desktop-store-installed
                                                '((ext :kind extension :name "Ext" :installed "fedcba9876543210"))))
    (lispm-desktop-store--sync-skills)
    (should (equal (mapcar #'car lispm-desktop-store-installed) '(elfeed feeds ext both)))
    (should (equal (lispm-desktop-test--text-of
                    (expand-file-name "both/notes.txt" (lispm-desktop-store-skill-directory)))
                   "More.\n"))
    (should (equal (plist-get (lispm-desktop-store--installed 'both) :installed)
                   (plist-get (cdr (assq 'both (lispm-desktop-store--skills))) :hash)))))

(ert-deftest lispm-desktop-test-store-skill-update ()
  "A skill's code never changes unseen: its catalog changing it leaves the
copy as it was and makes what it requires updatable, the alert showing
how it changes; updating copies it anew, for an item built into Emacs
without anything else to do, for one with a package with its update."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--skill-catalog)
    (lispm-desktop-store-install 'calculator)
    (let ((copy (expand-file-name "calc-help.org" (lispm-desktop-store-skill-directory)))
          (new (string-replace "version 1" "version 2" lispm-desktop-test--skill-text)))
      (should-not (lispm-desktop-store-update-available-p 'calculator))
      (lispm-desktop-test--change-skill new)
      (lispm-desktop-store--sync-skills)
      (should (equal (lispm-desktop-test--text-of copy) lispm-desktop-test--skill-text))
      (should (lispm-desktop-store-update-available-p 'calculator))
      (should (equal (lispm-desktop-store-updates) '(calculator)))
      (should (equal (mapcar #'car (lispm-desktop-store--changed-skills 'calculator)) '(calc-help)))
      (let ((changes (lispm-desktop-store--changes (lispm-desktop-store--installed 'calculator)
                                                   (cdr (assq 'calculator (lispm-desktop-store-items)))
                                                   'calculator)))
        (should (string-search "The skill “Calculate”, for agents, changes:" changes))
        (should-not (string-search "The package" changes))
        (when (executable-find "diff")
          (should (string-search "+(defvar lispm-desktop-test--skill-version 2)" changes))))
      (cl-letf (((symbol-function 'lispm-desktop-store--confirm) (lambda (&rest _) t))
                ((symbol-function 'lispm-desktop-store--queue) (lambda (&rest _) (error "Queued"))))
        (lispm-desktop-store-update 'calculator))
      (should (equal (lispm-desktop-test--text-of copy) new))
      (should (equal (plist-get (lispm-desktop-store--installed 'calc-help) :installed) (secure-hash 'sha256 new)))
      (should-not (lispm-desktop-store-update-available-p 'calculator))))
  (lispm-desktop-test--with-store
    (lispm-desktop-test--skill-catalog
     '((elfeed :kind app :name "Elfeed" :command elfeed :category news
               :package (elfeed :url "https://example.org/elfeed" :rev "bbb"))
       (feeds :kind skill :name "Read feeds" :description "Lets agents read feeds."
              :file "skills/feeds.org" :requires (elfeed)))
     `(("skills/feeds.org" . ,lispm-desktop-test--skill-text)))
    (setq lispm-desktop-store-installed
          '((elfeed :kind app :name "Elfeed" :command elfeed :installed "aaa"
                    :package (elfeed :url "https://example.org/elfeed" :rev "aaa"))))
    (lispm-desktop-store--sync-skills)
    (let ((copy (expand-file-name "feeds.org" (lispm-desktop-store-skill-directory)))
          (new (string-replace "version 1" "version 2" lispm-desktop-test--skill-text))
          (repinned nil))
      (with-temp-file (lispm-desktop-store--file '(:catalog "https://example.org/store") "skills/feeds.org")
        (insert new))
      (lispm-desktop-store-read-catalogs)
      (should (lispm-desktop-store--package-update-p 'elfeed))
      (should (string-search "The package elfeed goes from commit aaa to commit bbb"
                             (lispm-desktop-store--changes (lispm-desktop-store--installed 'elfeed)
                                                           (cdr (assq 'elfeed (lispm-desktop-store-items)))
                                                           'elfeed)))
      (cl-letf (((symbol-function 'lispm-desktop-store-installer--update)
                 (lambda (name rev _former &optional _assets) (setq repinned (list name rev)) rev))
                ((symbol-function 'lispm-desktop-store--register) #'ignore))
        (lispm-desktop-store-update 'elfeed t))
      (should (equal repinned '(elfeed "bbb")))
      (should (equal (lispm-desktop-test--text-of copy) new))
      (should-not (lispm-desktop-store-update-available-p 'elfeed)))))

(ert-deftest lispm-desktop-test-store-skills-at-start ()
  "At a start, the catalogs read from their clones, the skills of what was
installed before come, a copy gone comes back as it was, and a skill
whose requirement is no longer installed goes."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--skill-catalog)
    (setq lispm-desktop-store-installed '((calculator :kind app :name "Calculator" :command calc
                                                      :installed "built-in"))
          lispm-desktop-store--catalogs nil)
    (let ((copy (expand-file-name "calc-help.org" (lispm-desktop-store-skill-directory))))
      (lispm-desktop-store--sync-skills-at-start)
      (should lispm-desktop-store--catalogs)
      (should (equal (lispm-desktop-test--text-of copy) lispm-desktop-test--skill-text))
      (should (lispm-desktop-store-installed-p 'calc-help))
      (delete-file copy)
      (lispm-desktop-store--sync-skills-at-start)
      (should (file-exists-p copy))
      ;; A copy gone while its catalog changed it waits for the update.
      (delete-file copy)
      (lispm-desktop-test--change-skill (string-replace "version 1" "version 2" lispm-desktop-test--skill-text))
      (lispm-desktop-store--sync-skills-at-start)
      (should-not (file-exists-p copy))
      (should (lispm-desktop-store-update-available-p 'calculator))
      (setq lispm-desktop-store-installed (assq-delete-all 'calculator (copy-alist lispm-desktop-store-installed)))
      (lispm-desktop-store--sync-skills-at-start)
      (should-not lispm-desktop-store-installed))))

(ert-deftest lispm-desktop-test-store-skill-without-requires ()
  "A skill a catalog lists without :requires is left out, saying why: it
would come with nothing."
  (lispm-desktop-test--with-store
    (let ((said nil))
      (cl-letf (((symbol-function 'message) (lambda (&rest args) (push (apply #'format args) said))))
        (lispm-desktop-test--skill-catalog
         '((lonely :kind skill :name "Lonely" :description "Lets agents be alone." :file "skills/lonely.org"))
         `(("skills/lonely.org" . ,lispm-desktop-test--skill-text))))
      (should (seq-find (lambda (text) (and (string-search "lonely" text) (string-search ":requires" text))) said))
      (should (equal (mapcar #'car (lispm-desktop-store--skills)) '(calc-help))))))

(ert-deftest lispm-desktop-test-skill-sources ()
  "LispM's agents are told where the desktop's skills are and where the
App Store copies those it installs, the desktop's last, so that no
catalog's skill replaces one of them.  The LispM bar, and entering
LispM's terminal, are the desktop's only: started as the terminal, LispM
talks to LispM in its listener."
  (lispm-desktop-test--with-store
    (should (equal (lispm-desktop-store-skill-sources)
                   `((:directory ,(file-name-as-directory (expand-file-name "skills" lispm-desktop-store-directory))
                                 :origin "App Store")))))
  (should (equal (lispm-desktop--system-skills)
                 `((:directory ,lispm-desktop-skill-directory :origin "LispM Desktop"))))
  (should (equal (directory-files lispm-desktop-skill-directory nil "\\.org\\'")
                 '("app-store.org" "automation.org" "desktop.org" "settings.org")))
  (let ((lispm-skill-sources nil)
        (lispm-desktop-apps (copy-sequence lispm-desktop-apps))
        (lispm-desktop-apps-changed-hook nil)
        (lispm-desktop-app-window-kinds (copy-sequence lispm-desktop-app-window-kinds))
        (lispm-desktop-conversation-modes nil)
        (lispm-chat-mode-hook nil)
        (lispm-session-mode-hook nil)
        (lispm-state-change-functions nil)
        (lispm-title-change-functions nil)
        (lispm-language-functions nil)
        (lispm-desktop-language-changed-hook nil)
        (real-require (symbol-function 'require))
        (lispm-terminal-leave-function nil)
        (bars nil))
    (cl-letf (((symbol-function 'lispm-desktop-deps-ensure) #'ignore)
              ((symbol-function 'require) (lambda (feature &rest more)
                                            (unless (memq feature '(lispm lispm-agent))
                                              (apply real-require feature more))))
              ((symbol-function 'lispm-agents-define) #'ignore)
              ((symbol-function 'lispm-mode-line-mode) #'ignore)
              ((symbol-function 'lispm-desktop-setup-bar) (lambda () (push lispm-desktop-started-as bars)))
              ((symbol-function 'lispm-desktop-lispm-setup-terminal)
               (lambda () (push (list 'terminal lispm-desktop-started-as) bars))))
      (dolist (as '(desktop terminal))
        (let ((lispm-desktop-started-as as))
          (lispm-desktop-setup-lispm))))
    (should (equal bars '((terminal desktop) desktop)))
    (should (assq 'lispm lispm-desktop-apps))
    (should (memq 'lispm (lispm-desktop-standalone-apps)))
    ;; Started as the terminal, leaving it is going to the desktop.
    (should (eq lispm-terminal-leave-function #'lispm-desktop-start-as-leave-terminal))
    (should (equal lispm-skill-sources '(lispm-desktop-store-skill-sources lispm-desktop--system-skills)))))

(provide 'lispm-desktop-test-skills)
;;; lispm-desktop-test-skills.el ends here
