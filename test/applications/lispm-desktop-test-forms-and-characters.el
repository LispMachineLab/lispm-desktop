;;; lispm-desktop-test-forms-and-characters.el --- Forms and characters tests  -*- lexical-binding: t; -*-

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

;;;; Controls in buffers, forms and characters

(ert-deftest lispm-desktop-test-popups-from-lispm-ui ()
  "The toolkit owns popup drawing and input; Desktop keeps Emacs's glue."
  (dolist (entry '((lispm-ui-popup-make-frame . "lispm-ui-popup.el")
                   (lispm-ui-alert . "lispm-ui-ask.el")
                   (lispm-ui-alert-default . "lispm-ui-alert.el")
                   (lispm-ui-menu . "lispm-ui-menu.el")
                   (lispm-ui-icon . "lispm-ui-icons.el")
                   (lispm-ui-raster . "lispm-ui-raster.el")))
    ;; An installed copy defines the function in its .elc, which names the
    ;; same file: compare without the extension.
    (should (equal (file-name-sans-extension
                    (file-name-nondirectory (symbol-file (car entry) 'defun)))
                   (file-name-sans-extension (cdr entry)))))
  (should-not (memq #'lispm-desktop-popup-apply-faces enable-theme-functions))
  (should-not (boundp 'lispm-ui-icon))
  (with-temp-buffer
    (setq-local lispm-desktop-platinum-window-icon "WINDOW")
    (should (equal (lispm-desktop-platinum--buffer-icon (current-buffer)) "WINDOW"))))

(ert-deftest lispm-desktop-test-ui-icon-resolution ()
  "The desktop supplies look icons, with the toolkit as fallback, and its
saved text-icon option is the value the toolkit reads."
  (let ((lispm-desktop-look 'os2))
    (should (string-match-p "/icons/os2/trash-32\\.svg\\'" (lispm-ui-icon-file "trash-32")))
    (should-not (lispm-desktop-platinum-resolve-icon "no-desktop-icon"))
    (should (equal (lispm-ui-icon-file "no-desktop-icon")
                   (expand-file-name "icons/no-desktop-icon.svg" lispm-ui-directory)))
    (should (equal (lispm-ui-icon-file 'lambda)
                   (expand-file-name "icons/lispm-lambda.png" lispm-desktop-directory)))
    (should (equal (lispm-ui-icon-file "/tmp/an-app-icon.svg") "/tmp/an-app-icon.svg")))
  (should (eq (indirect-variable 'lispm-ui-text-icons) 'lispm-desktop-platinum-text-icons))
  (let ((lispm-desktop-platinum-text-icons '(("folder" . "F"))))
    (should (equal (substring-no-properties (lispm-ui-text-icon "folder-git")) "F"))))

(ert-deftest lispm-desktop-test-ui-alert-uses-terminal-renderer ()
  "A toolkit alert gives its image and its window to the desktop's
terminal renderer; unsupported terminals keep the toolkit's text."
  (should (eq lispm-ui-tty-image-function #'lispm-desktop-tty-images-blank))
  (should (eq lispm-ui-tty-image-show-function #'lispm-desktop-tty-images-show-marked))
  (lispm-desktop-test--on-tty
    (let ((lispm-ui-current-palette (lispm-desktop-test--platinum-palette))
          (marked nil) (shown nil))
      (cl-letf (((symbol-function 'lispm-desktop-tty-images-blank)
                 (lambda (&rest args) (setq marked args) '("        " "        " "        " "        ")))
                ((symbol-function 'lispm-desktop-tty-images-show-marked)
                 (lambda (window) (setq shown window)))
                ((symbol-function 'lispm-ui-popup-fill) #'ignore))
        (unwind-protect
            (progn
              (lispm-ui-alert--draw (selected-frame) 'caution "Continue?" nil
                                     '(("OK" ok default)) nil nil)
              (should (equal marked '(icon "caution" nil 8 4)))
              (should (eq shown (frame-root-window))))
          (set-frame-parameter nil 'lispm-ui-popup-buttons nil))))))

(ert-deftest lispm-desktop-test-form-menu-uses-ui-choice ()
  "A form's drawn menu keeps its checked value and uses the public UI
choice hook, while the text fallback remains the form's own."
  (with-temp-buffer
    (insert "field")
    (goto-char 3)
    (let* ((seen nil)
           (lispm-ui-choose-function
           (lambda (&rest args) (setq seen args) '(second))))
      (cl-letf (((symbol-function 'lispm-ui-popup-available-p) #'always))
        (should (equal (lispm-desktop-form-choose "Field" '((first . "One") (second . "Two")) 'first nil)
                       '(second)))
        (should (equal seen '(((first . "One") (second . "Two")) first 3 "Field"))))))
  (cl-letf (((symbol-function 'lispm-ui-popup-available-p) #'ignore)
            ((symbol-function 'lispm-ui-form-choose)
             (lambda (label choices value event) (list label choices value event))))
    (should (equal (lispm-desktop-form-choose "Field" '((first . "One")) 'first 'event)
                   '("Field" ((first . "One")) first event)))))

(ert-deftest lispm-desktop-test-strip-leaves-ui-popup-above ()
  "Toolkit menus and alerts remain above the Control Strip."
  (with-temp-buffer
    (rename-buffer " *lispm-ui-popup*" t)
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (cl-letf (((symbol-function 'frame-visible-p) #'always)
                ((symbol-function 'frame-list) (lambda () (list (selected-frame)))))
        (should (lispm-desktop-strip--popup-up-p))
        (rename-buffer " *lispm-desktop-test-normal*" t)
        (should-not (lispm-desktop-strip--popup-up-p))))))

(ert-deftest lispm-desktop-test-ui-asks-on-the-desktop ()
  "LispM UI keeps its alert, menu and file hooks.
It speaks the desktop's language before
LispM's agent's, which follows the desktop's too; told when it changes."
  (let ((lispm-ui-alert-function nil)
        (lispm-ui-choose-function nil)
        (lispm-ui-choose-file-function nil)
        (lispm-ui-language-functions (list (lambda () 'fr)))
        (lispm-ui-language nil)
        (lispm-ui-form-glyph-function nil)
        (lispm-ui-form-group-function nil)
        (lispm-ui-form-choose-function #'lispm-ui-form-choose)
        (lispm-ui-form-choose-file-function nil)
        (lispm-ui-form-mode-hook nil)
        (lispm-ui-form-drawn-hook nil)
        (enable-theme-functions nil)
        (lispm-desktop-language-changed-hook nil)
        (lispm-desktop-language 'de)
        (changed 0))
    (lispm-desktop-form-setup)
    (should-not lispm-ui-alert-function)
    (should-not lispm-ui-choose-function)
    (should-not lispm-ui-choose-file-function)
    (should-not lispm-ui-form-choose-file-function)
    (should (eq (lispm-ui-current-language) 'de))
    (let ((lispm-ui-language-changed-hook (list (lambda () (setq changed (1+ changed))))))
      (run-hooks 'lispm-desktop-language-changed-hook)
      (should (= changed 1)))))

(ert-deftest lispm-desktop-test-form-chooses-pictures ()
  "Desktop setup leaves LispM UI choosing pictures with a preview."
  (let ((lispm-ui-form-choose-file-function #'lispm-ui-form-choose-file)
        (lispm-ui-choose-file-function #'lispm-ui-file-dialog)
        (lispm-ui-language-functions nil)
        (lispm-ui-language 'en)
        (lispm-ui-form-mode-hook nil)
        (lispm-desktop-language-changed-hook nil)
        (asked nil))
    (cl-letf (((symbol-function 'lispm-ui-file-dialog)
               (lambda (&rest args) (push args asked) "/tmp/ada.png")))
      (lispm-desktop-form-setup)
      (should (eq lispm-ui-form-choose-file-function #'lispm-ui-form-choose-file))
      (should (eq lispm-ui-choose-file-function #'lispm-ui-file-dialog))
      (should (equal (funcall lispm-ui-form-choose-file-function
                              'picture "Picture" "/tmp/bob.png" #'ignore)
                     "/tmp/ada.png"))
      (should (equal (car asked)
                     (list :title "Choose a Picture" :file "/tmp/bob.png"
                           :directory "/tmp/" :predicate #'ignore :preview t))))))

(defun lispm-desktop-test--batch-ui-eval (form)
  "Evaluate FORM in a child batch Emacs with Desktop and LispM UI on `load-path'."
  (let* ((kit-dir (file-name-directory (locate-library "lispm-kit-i18n")))
         (dlg-dir (file-name-directory (locate-library "lispm-ui-file-dialog")))
         (ui-lib (locate-library "lispm-ui"))
         (ui-root (and ui-lib (file-name-directory ui-lib)))
         (src-dir (and ui-root (expand-file-name "src" ui-root)))
         (dirs (delete-dups
                (delq nil
                      (append (list (expand-file-name "lisp" lispm-desktop-directory)
                                    kit-dir dlg-dir ui-root)
                              (when (and src-dir (file-directory-p src-dir))
                                (seq-filter #'file-directory-p
                                            (directory-files src-dir t "\\`[^.]"))))))))
    (apply #'call-process
           (expand-file-name invocation-name invocation-directory) nil t nil
           "-Q" "--batch"
           (append (cl-mapcan (lambda (dir) (list "-L" dir)) dirs)
                   (list "--eval" (prin1-to-string form))))))

(ert-deftest lispm-desktop-test-file-dialog-history-compat ()
  "History saved under the old name becomes LispM UI's Recent menu."
  (require 'savehist)
  (let ((lispm-ui-choose-recent nil)
        (old (with-temp-buffer
               (insert-file-contents
                (expand-file-name "scripts/lispm-ui-renames.eld" lispm-desktop-directory))
               (intern (car (rassoc "lispm-ui-choose-recent" (read (current-buffer))))))))
    ;; savehist reads the forms written by an earlier desktop session.
    (eval `(setq ,old '("/tmp/old.png")))
    (should (equal lispm-ui-choose-recent '("/tmp/old.png")))
    (lispm-ui-file-dialog--remember "/tmp/new.png")
    (should (equal (symbol-value old) '("/tmp/new.png" "/tmp/old.png")))
    (should (memq 'lispm-ui-choose-recent savehist-additional-variables))
    ;; savehist can also restore the old name before the desktop loads.
    ;; A separate Emacs starts without this one's compatibility aliases.
    (pcase-dolist (`(,previous ,current ,expected)
                   '((("/tmp/old.png") nil ("/tmp/old.png"))
                     (("/tmp/shared.png" "/tmp/old.png")
                      ("/tmp/new.png" "/tmp/shared.png")
                      ("/tmp/new.png" "/tmp/shared.png" "/tmp/old.png"))))
      (with-temp-buffer
        (should
         (eq 0 (lispm-desktop-test--batch-ui-eval
                `(progn
                   (setq ,old ',previous lispm-ui-choose-recent ',current)
                   (require 'lispm-desktop-ui-compat)
                   (let ((restored (list (symbol-value ',old) lispm-ui-choose-recent)))
                     (setq lispm-ui-choose-recent '("/tmp/fresh.png"))
                     (load "lispm-desktop-ui-compat" nil t)
                     (prin1 (list restored (symbol-value ',old) lispm-ui-choose-recent)))))))
        (should
         (string-suffix-p
          (prin1-to-string (list (list expected expected)
                                '("/tmp/fresh.png") '("/tmp/fresh.png")))
          (buffer-string)))))))

(ert-deftest lispm-desktop-test-file-dialog-savehist-compat ()
  "Both Recent names in an old savehist file survive either load order."
  (let* ((old (with-temp-buffer
                (insert-file-contents
                 (expand-file-name "scripts/lispm-ui-renames.eld" lispm-desktop-directory))
                (intern (car (rassoc "lispm-ui-choose-recent" (read (current-buffer)))))))
         (folder (make-temp-file "lispm-desktop-test-history" t))
         (file (expand-file-name "history" folder)))
    (unwind-protect
        (dolist (restore '(before after stopped))
          (dolist (variables `((,old lispm-ui-choose-recent)
                              (lispm-ui-choose-recent ,old)
                              (,old)))
            (dolist (current '(nil ("/tmp/new.png" "/tmp/shared.png")))
              (when (or (cdr variables) (null current))
                (with-temp-buffer
                  (should
                   (eq 0 (lispm-desktop-test--batch-ui-eval
                          `(progn
                             (require 'lispm-ui-file-dialog)
                             (require 'savehist)
                             (setq savehist-file ,file
                                   savehist-autosave-interval nil
                                   savehist-save-minibuffer-history nil
                                   savehist-additional-variables
                                   '(lispm-desktop-test-history-shared ,@variables)
                                   lispm-desktop-test-history-shared
                                   (let ((shared (list "same"))) (list shared shared))
                                   ,old '("/tmp/shared.png" "/tmp/old.png")
                                   lispm-ui-choose-recent ',current
                                   lispm-desktop-test-history-evaluations 0)
                             (savehist-save)
                             ;; savehist evaluates this once; the migration
                             ;; must only read its data, never evaluate it.
                             (with-temp-buffer
                               (insert "\n(setq lispm-desktop-test-history-evaluations (1+ lispm-desktop-test-history-evaluations))\n")
                               (append-to-file (point-min) (point-max) savehist-file))
                             (setq ,old nil lispm-ui-choose-recent nil)
                             ,@(when (memq restore '(before stopped))
                                 '((savehist-mode 1)))
                             ,@(when (eq restore 'stopped) '((savehist-mode -1)))
                             (require 'lispm-desktop-ui-compat)
                             ,@(when (eq restore 'after) '((savehist-mode 1)))
                             (let ((restored (list (symbol-value ',old) lispm-ui-choose-recent)))
                               (setq lispm-ui-choose-recent '("/tmp/fresh.png"))
                               (load "lispm-desktop-ui-compat" nil t)
                               (savehist-mode -1)
                               (savehist-mode 1)
                               (prin1 (list restored (symbol-value ',old) lispm-ui-choose-recent
                                            (not (memq #'lispm-desktop-ui-compat--restore-recent
                                                       savehist-mode-hook))
                                            lispm-desktop-test-history-evaluations)))))))
                  (let ((expected (delete-dups
                                   (append current '("/tmp/shared.png" "/tmp/old.png") nil))))
                    (should
                     (string-suffix-p
                      (prin1-to-string (list (list expected expected)
                                            '("/tmp/fresh.png") '("/tmp/fresh.png") t 1))
                      (buffer-string)))))))))
      (delete-directory folder t))))

(ert-deftest lispm-desktop-test-file-dialog-live-history ()
  "Choices made before savehist restores stay ahead of the saved history."
  (let* ((old (with-temp-buffer
                (insert-file-contents
                 (expand-file-name "scripts/lispm-ui-renames.eld" lispm-desktop-directory))
                (intern (car (rassoc "lispm-ui-choose-recent" (read (current-buffer)))))))
         (folder (make-temp-file "lispm-desktop-test-live-history" t))
         (file (expand-file-name "history" folder)))
    (unwind-protect
        (dolist (variables `((,old) (,old lispm-ui-choose-recent)
                             (lispm-ui-choose-recent ,old)
                             (lispm-ui-choose-recent) nil))
          (if variables
              (with-temp-file file
                (dolist (variable variables)
                  (prin1 `(setq ,variable
                                ',(if (eq variable old)
                                      '("/tmp/shared.png" "/tmp/old.png")
                                    '("/tmp/shared.png" "/tmp/saved-ui.png")))
                         (current-buffer))
                  (insert "\n")))
            (delete-file file))
          (with-temp-buffer
            (should
             (eq 0 (lispm-desktop-test--batch-ui-eval
                    `(progn
                       (require 'lispm-ui-file-dialog)
                       (setq savehist-file ,file savehist-autosave-interval nil)
                       (lispm-ui-file-dialog--remember "/tmp/before.png")
                       (require 'lispm-desktop-ui-compat)
                       (lispm-ui-file-dialog--remember "/tmp/shared.png")
                       ;; Exercise the savehist autoload and a disable call
                       ;; before its first restoration, with more choices later.
                       (savehist-mode -1)
                       (lispm-ui-file-dialog--remember "/tmp/after.png")
                       (savehist-mode 1)
                       (let ((restored (list (symbol-value ',old) lispm-ui-choose-recent)))
                         (setq lispm-ui-choose-recent nil)
                         (load "lispm-desktop-ui-compat" nil t)
                         (savehist-mode -1)
                         (savehist-mode 1)
                         (princ (format "\n%S" (list restored
                                                     (symbol-value ',old) lispm-ui-choose-recent
                                                     (not (memq #'lispm-desktop-ui-compat--restore-recent
                                                                savehist-mode-hook))
                                                     (not (advice-member-p
                                                           #'lispm-desktop-ui-compat--capture-recent
                                                            'savehist-mode)))))
                          (savehist-mode -1))))))
            (let ((expected (append '("/tmp/after.png" "/tmp/shared.png" "/tmp/before.png")
                                    (and (memq 'lispm-ui-choose-recent variables)
                                         '("/tmp/saved-ui.png"))
                                    (and (memq old variables) '("/tmp/old.png")))))
              (should (string-suffix-p
                       (prin1-to-string (list (list expected expected) nil nil t t))
                       (buffer-string))))))
      (delete-directory folder t))))

(defmacro lispm-desktop-test--with-characters (&rest body)
  "Run BODY with LispM's characters in a scratch directory, their applications
followed, and the applications and icons of the test's own."
  (declare (indent 0))
  `(let* ((home (make-temp-file "lispm-desktop-test-characters" t))
          (lispm-directory (expand-file-name "lispm/" home))
          (lispm-git nil)
          (lispm--characters nil)
          (lispm--agents nil)
          (lispm-characters--apps nil)
          (lispm-desktop-characters--apps nil)
          (lispm-desktop-characters-icon-directory (expand-file-name "icons/" home))
          (lispm-desktop-apps (copy-sequence lispm-desktop-apps))
          (lispm-desktop-aliases nil)
          (lispm-character-change-functions (list #'lispm-desktop-characters--changed))
          (lispm-desktop-apps-changed-hook nil)
          (inhibit-message t))
     (unwind-protect
         (progn ,@body)
       (when-let* ((buffer (get-buffer lispm-desktop-characters-buffer-name)))
         (kill-buffer buffer))
       (delete-directory home t))))

(ert-deftest lispm-desktop-test-characters-apps ()
  "Each character the user makes is an application of its own, its picture
its icon, an SVG holding it its large icon, in the Applications folder;
the Characters application lists them; deleted, its application goes."
  (skip-unless (lispm-desktop-characters-available-p))
  (lispm-desktop-test--with-characters
    (let ((picture (expand-file-name "ada.png" home)))
      (let ((coding-system-for-write 'binary))
        (with-temp-file picture
          (set-buffer-multibyte nil)
          (insert (base64-decode-string
                   "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg=="))))
      (lispm-create-character "Ada" :description "Reviews changes." :avatar picture)
      (let ((app (alist-get 'character-ada lispm-desktop-apps)))
        (should app)
        (should (equal (plist-get app :name) "Ada"))
        (should (string-match-p "/characters/ada/avatar-" (plist-get app :icon)))
        (let ((large (plist-get app :folder)))
          (should (string-suffix-p "-32.svg" large))
          (should (string-match-p "data:image/png;base64," (with-temp-buffer
                                                             (insert-file-contents large)
                                                             (buffer-string)))))
        (should (plist-get app :standalone))
        (should (memq 'character-ada (lispm-desktop-standalone-apps))))
      ;; The Characters application lists it.
      (with-current-buffer (lispm-desktop-characters--buffer)
        (should (string-match-p "^   Ada Reviews changes\\.$" (buffer-string)))
        ;; Below the list, who the one point is on is.
        (should (eq lispm-desktop-characters--selected 'ada))
        (should (eq (lispm-character-name (lispm-desktop-characters--at-point)) 'ada)))
      ;; Its name changed, its application is called so.
      (lispm-save-character 'ada :title "Ada L.")
      (should (equal (plist-get (alist-get 'character-ada lispm-desktop-apps) :name) "Ada L."))
      (lispm-delete-character "ada")
      (should-not (alist-get 'character-ada lispm-desktop-apps))
      (with-current-buffer (lispm-desktop-characters--buffer)
        (should (equal (buffer-string) ""))))))

(ert-deftest lispm-desktop-test-characters-windows ()
  "The Characters window has its title, and a character's window wraps its
conversation at words, as LispM's chat does, where an application's
lines are cut off."
  (skip-unless (and (lispm-desktop-characters-available-p) (require 'lispm-chat nil t)))
  (let ((lispm-desktop-app-ui-skins nil))
    (lispm-desktop-characters--define-skins)
    (lispm-desktop-test--with-characters
      (with-current-buffer (lispm-desktop-characters--buffer)
        (lispm-desktop-app-ui-mode)
        (should (equal (lispm-desktop-platinum-title-text) "Characters"))))
    (with-temp-buffer
      (lispm-chat-mode)
      (lispm-desktop-app-ui-mode)
      (should-not truncate-lines)
      (should visual-line-mode))))

(ert-deftest lispm-desktop-test-characters-pane-lines ()
  "The list of characters says of a conversation where it is and how it
is, and of a line of a diary when it was and who asked what."
  (should (equal (substring-no-properties
                  (lispm-desktop-characters--conversation-line '(:home t :live nil :time nil)))
                 "At home · "))
  (should (equal (substring-no-properties
                  (lispm-desktop-characters--conversation-line
                   `(:root "/tmp/p/" :live ,(list 'agent) :state requesting)))
                 "In /tmp/p/ · working now"))
  (let ((today (format-time-string "%Y-%m-%d")))
    (should (equal (substring-no-properties
                    (lispm-desktop-characters--day-line
                     `(:day ,today :title "14:02 ada@p" :text "In ~/p, the user asked: look\nYou replied: ok")
                     1000))
                   "14:02  You: look"))
    (should (equal (substring-no-properties
                    (lispm-desktop-characters--day-line
                     '(:day "2026-10-01" :title "09:00 ada" :text "In your own conversation, codex asked: hi")
                     1000))
                   "2026-10-01 09:00  codex: hi"))
    (should (string-suffix-p "…" (lispm-desktop-characters--fit (make-string 200 ?x) 50)))))

(ert-deftest lispm-desktop-test-store-apps-are-characters ()
  "An application installed from the App Store with a skill is a character
of its kind, its skill its soul, listed in the Characters application
with no application of its own besides; uninstalled, it is a character
no more."
  (skip-unless (lispm-desktop-characters-available-p))
  (lispm-desktop-test--with-characters
    (let ((lispm-desktop-store-installed nil)
          (lispm-desktop-store--catalogs nil)
          (lispm-desktop-apps-changed-hook (list #'lispm-desktop-characters--sync-apps)))
      ;; At install, the application is registered before its skill is synced.
      (lispm-desktop-define-app 'notes :name "Notes" :icon "lispm" :store t
                                :description "Keeps notes." :activate #'ignore)
      (should-not (lispm-get-character "notes" t))
      (setq lispm-desktop-store-installed
            '((notes :kind app) (notes-skill :kind skill :requires (notes))))
      (lispm-desktop-store--sync-skills)
      (let ((notes (lispm-get-character "notes")))
        (should (equal (lispm-character-skill notes) "notes-skill"))
        (should (equal (lispm-character-title* notes) "Notes"))
        (should (lispm-character-avatar notes))
        (should (equal (cdr (lispm-desktop-characters--icons notes))
                       (lispm-character-avatar notes))))
      (should-not (alist-get 'character-notes lispm-desktop-apps))
      (with-current-buffer (lispm-desktop-characters--buffer)
        (should (string-match-p "^   Notes Keeps notes\\.$" (buffer-string)))
        (should (eq lispm-desktop-characters--selected 'notes))
        (should (eq (lispm-character-name (lispm-desktop-characters--at-point)) 'notes)))
      (lispm-desktop-remove-app 'notes)
      (should-not (lispm-get-character "notes" t))
      (with-current-buffer (lispm-desktop-characters--buffer)
        (should (equal (buffer-string) ""))))))

(ert-deftest lispm-desktop-test-characters-card-tabs-and-grid ()
  "The character card shows Soul, Self, Memory and Skill sections across
its tabs, opens their files on Return, and switches between list and
avatar grid views."
  (skip-unless (lispm-desktop-characters-available-p))
  (lispm-desktop-test--with-characters
    (lispm-create-character "Ada"
                            :description "Reviews changes."
                            :soul "Plain-spoken and thorough."
                            :role 'reviewer)
    (let ((dir (lispm-character-directory 'ada)))
      (with-temp-file (expand-file-name "self.org" dir)
        (insert "#+title: Ada, in its own words\n\nI check edge cases first.\n"))
      (with-temp-file (expand-file-name "memory.org" dir)
        (insert "#+title: Memory of Ada\n* Prefer small diffs  :style:\nKeep commits atomic.\n")))
    (with-current-buffer (lispm-desktop-characters--buffer)
      (should (string-match-p "Plain-spoken and thorough\\." (buffer-string)))
      (should (string-match-p "I check edge cases first\\." (buffer-string)))
      (should (string-match-p "Prefer small diffs" (buffer-string)))
      ;; Tab switching cycles through Soul, Memory and Conversations.
      (lispm-desktop-characters-next-tab)
      (should (eq lispm-desktop-characters--tab 'soul))
      (should (string-match-p "Plain-spoken and thorough\\." (buffer-string)))
      (lispm-desktop-characters-next-tab)
      (should (eq lispm-desktop-characters--tab 'memory))
      (should (string-match-p "Keep commits atomic\\." (buffer-string)))
      (lispm-desktop-characters-next-tab)
      (should (eq lispm-desktop-characters--tab 'knowledge))
      (should (string-match-p "No knowledge files yet\\." (buffer-string)))
      (lispm-desktop-characters-next-tab)
      (should (eq lispm-desktop-characters--tab 'conversations))
      (should (string-match-p "No conversations yet\\." (buffer-string)))
      (lispm-desktop-characters-select-tab 'memory)
      (should (eq lispm-desktop-characters--tab 'memory))
      ;; Return on a memory line visits memory.org at that entry.
      (goto-char (point-min))
      (should (search-forward "Prefer small diffs" nil t))
      (goto-char (match-beginning 0))
      (lispm-desktop-characters-talk-here)
      (should (string-suffix-p "/characters/ada/memory.org" (buffer-file-name)))
      (kill-buffer (current-buffer))
      ;; Toggle between list and avatar grid view.
      (lispm-desktop-characters-select-tab 'all)
      (lispm-desktop-characters-toggle-view)
      (should (eq lispm-desktop-characters--view 'grid))
      (should (text-property-any (point-min) (point-max) 'lispm-desktop-characters-name 'ada))
      (lispm-desktop-characters-toggle-view)
      (should (eq lispm-desktop-characters--view 'list))
      ;; Right-click context menu items for person and app characters.
      (let ((items (lispm-desktop-characters--menu-items)))
        (should (seq-some (lambda (it) (and (consp it) (equal (plist-get it :label) "Change…"))) items))
        (should (seq-some (lambda (it) (and (consp it) (equal (plist-get it :label) "Open character file"))) items)))
      (let ((app-items (lispm-desktop-characters-app-menu-items 'character-ada)))
        (should (= (length app-items) 1))
        (should (equal (plist-get (car app-items) :label) "Change…"))))))

(provide 'lispm-desktop-test-forms-and-characters)
;;; lispm-desktop-test-forms-and-characters.el ends here
