;;; lispm-desktop-test-language-and-tty-security.el --- Language and TTY security tests  -*- lexical-binding: t; -*-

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

;;;; The language LispM speaks

(defun lispm-desktop-test--messages ()
  "Return the messages the desktop's code gives to translate; see
`lispm-kit-i18n-messages'.  The names of the languages, LispM Kit's,
are the desktop's words too: its Language panel shows them."
  (lispm-kit-i18n-messages (cons (locate-library "lispm-kit-i18n.el") (lispm-desktop-test--source-files))
                           :tr '(lispm-desktop-tr lispm-desktop-deps--tr) :tr-n 'lispm-desktop-tr-n
                           :tr-in 'lispm-desktop-tr-in
                           :tr-noop '(lispm-desktop-tr-noop lispm-kit-tr-noop)
                           :format-time 'lispm-desktop-format-time))

(ert-deftest lispm-desktop-test-i18n-translates-every-message ()
  "Every language but English translates every message the code gives,
a plural in as many forms as the language has; no catalog holds a
message the code no longer gives, and each says its language's name."
  (let ((messages (lispm-desktop-test--messages)))
    (should (> (hash-table-count messages) 1000))
    (should-not (lispm-kit-i18n-problems 'lispm-desktop messages '(nameless stale missing)))))

(ert-deftest lispm-desktop-test-i18n-keeps-arguments ()
  "A translation takes the arguments its message takes, in any order; a
time format may say the time its own way."
  (should-not (lispm-kit-i18n-problems 'lispm-desktop (lispm-desktop-test--messages) '(arguments))))

(ert-deftest lispm-desktop-test-i18n-english-spelling ()
  "The code's English spells as Britain does: American English changes
every message spelled so, and British English every one spelled the
American way; neither keeps the other's spelling."
  (should-not (lispm-kit-i18n-problems 'lispm-desktop (lispm-desktop-test--messages)
                                       '(spelled-as-written spelling))))

(ert-deftest lispm-desktop-test-i18n-translates ()
  "A message shows in the language spoken, formatted, as written where
the catalog lacks it; a plural takes the language's form for the count;
a message said in a context is looked up in it."
  (let ((lispm-kit-i18n--catalogs nil)
        (lispm-desktop-language 'fr))
    (cl-letf (((symbol-function 'lispm-kit-i18n-read-catalog)
               (lambda (_domain _language)
                 (let ((table (make-hash-table :test #'equal)))
                   (puthash "Step %d of %d" "Étape %1$d sur %2$d" table)
                   (puthash "%d item" '("%d élément" "%d éléments") table)
                   (puthash (lispm-kit-i18n-key "Open" "state") "Ouvert" table)
                   (puthash "Open" "Ouvrir" table)
                   (puthash (lispm-kit-i18n-key "Home" "web page") "Accueil" table)
                   (puthash "Home" "Départ" table)
                   (list :name "Français" :messages table)))))
      (should (equal (lispm-desktop-tr "Step %d of %d" 2 3) "Étape 2 sur 3"))
      (should (equal (lispm-desktop-tr "Not in the catalog") "Not in the catalog"))
      (should (equal (lispm-desktop-tr "%d%% done" 5) "5% done"))
      (should (equal (lispm-desktop-tr "Open") "Ouvrir"))
      (should (equal (lispm-desktop-tr-in "state" "Open") "Ouvert"))
      (should (equal (lispm-desktop-tr (lispm-desktop-tr-noop "Home" "web page")) "Accueil"))
      (should (equal (lispm-desktop-tr (lispm-desktop-tr-noop "Home")) "Départ"))
      (should (equal (mapcar (lambda (n) (lispm-desktop-tr-n "%d item" "%d items" n)) '(0 1 2))
                     '("0 élément" "1 élément" "2 éléments")))
      (should (equal (lispm-desktop-tr-n "%d page" "%d pages" 0) "0 pages"))
      (should (equal (lispm-desktop-tr-n "%s, %d item" "%s, %d items" 1 "LispM" 1) "LispM, 1 item"))
      (should (equal (lispm-desktop-language-name 'fr) "Français")))))

(ert-deftest lispm-desktop-test-i18n-system-language ()
  "The computer's language is the first of its preferred languages LispM
speaks: Chinese by script, else by region; English American in the
United States, else British; American English when none is spoken."
  (should (equal (mapcar #'lispm-desktop-i18n-language-of
                         '("zh-Hant-HK" "zh-Hans-HK" "zh-TW" "zh_HK.UTF-8" "zh-CN" "zh" "en" "en-US"
                           "en_US.UTF-8" "en-HK" "en-GB" "fr-CA" "de_CH" "ja-JP" "ko-KR" "C"))
                 '(zh-Hant zh-Hans zh-Hant zh-Hant zh-Hans zh-Hans en-US en-US
                   en-US en-GB en-GB fr de ja nil nil)))
  (let ((lispm-kit-i18n--system-languages '("yue-Hant-HK" "ja-HK" "en-US"))
        (lispm-kit-i18n--system-language '(unread)))
    (should (eq (lispm-desktop-system-language) 'ja)))
  (let ((lispm-kit-i18n--system-languages '("ko-KR"))
        (lispm-kit-i18n--system-language '(unread)))
    (should (eq (lispm-desktop-system-language) 'en-US)))
  (let ((lispm-kit-i18n--system-languages '("zh-Hant-TW"))
        (lispm-kit-i18n--system-language '(unread))
        (lispm-desktop-language nil))
    (should (eq (lispm-desktop-current-language) 'zh-Hant))))

(ert-deftest lispm-desktop-test-i18n-format-time ()
  "Times are said in the language spoken, its month names included."
  (let ((lispm-desktop-language 'en))
    (should (equal (lispm-desktop-format-time "%-d %B %Y" (encode-time '(0 0 12 18 10 2026 nil nil t)))
                   "18 October 2026"))))

(ert-deftest lispm-desktop-test-i18n-set-language ()
  "Choosing a language saves it and draws what shows words again, once,
and only when the language spoken changes."
  (let ((lispm-desktop-language 'en)
        (lispm-desktop-language-changed-hook nil)
        (drawn 0))
    (add-hook 'lispm-desktop-language-changed-hook (lambda () (setq drawn (1+ drawn))))
    (cl-letf (((symbol-function 'customize-save-variable)
               (lambda (variable value &rest _) (set-default variable value))))
      (lispm-desktop-set-language 'de)
      (should (eq lispm-desktop-language 'de))
      (should (= drawn 1))
      (lispm-desktop-set-language 'de)
      (should (= drawn 1))
      (should-error (lispm-desktop-set-language 'xx) :type 'user-error))))

(ert-deftest lispm-desktop-test-assistant-language ()
  "At the first start the language is asked first, in two columns of eight
smaller buttons chosen by digits; the language chosen speaks on the
next pages, and putting the questions off goes back to the computer's."
  (let* ((lispm-desktop-language nil)
         (questions (cons lispm-desktop-assistant-language-question lispm-desktop-assistant-questions))
         (page (lispm-desktop-assistant--page (car questions) 0 3))
         (layout (lispm-desktop-assistant--layout 1000 600 page))
         (cards (plist-get layout :cards)))
    (should (= (length cards) 8))
    (pcase-let ((`((,ax ,ay ,aw ,ah) (,bx ,by ,_ ,_) (,cx ,cy ,_ ,_)) cards))
      (should (= ay by))
      (should (< (+ ax aw) bx))
      (should (= ax cx))
      (should (> cy (+ ay ah))))
    (should (equal (mapcar #'car (plist-get page :choices)) '(nil en-US en-GB de fr ja zh-Hans zh-Hant)))
    (let ((languages nil))
      (cl-letf (((symbol-function 'lispm-desktop-tr)
                 (lambda (message &rest args)
                   (push lispm-desktop-language languages)
                   (if args (apply #'format message args) message))))
        (lispm-desktop-test--with-assistant '(?4 ?e ?m)
          (should (equal (lispm-desktop-assistant--ask-on-page questions)
                         '((lispm-desktop-language . de) (lispm-desktop-editing-style . emacs)
                           (lispm-desktop-theme . platinum))))
          (should (eq lispm-desktop-language 'de))
          (should (memq 'de languages))))
      (lispm-desktop-test--with-assistant '(?6 escape)
        (should-not (lispm-desktop-assistant--ask-on-page questions))
        (should-not lispm-desktop-language)))))

(ert-deftest lispm-desktop-test-settings-language ()
  "The Language panel offers the computer's language and each of LispM's,
named in itself, and choosing one speaks it."
  (let ((lispm-desktop-language 'en)
        (chosen nil))
    (cl-letf (((symbol-function 'lispm-desktop-set-language) (lambda (language) (setq chosen (list language)))))
      (with-temp-buffer
        (lispm-desktop-settings--language)
        (let ((text (buffer-string)))
          (should (string-search "The computer's language" text))
          (dolist (language (mapcar #'car lispm-desktop-languages))
            (should (string-search (lispm-desktop-language-name language) text))))
        (goto-char (point-min))
        (search-forward (lispm-desktop-language-name 'de))
        (push-button (1- (point)))
        (should (equal chosen '(de)))))))

;;;; Text terminals: the guide's last step and the Security panel

(ert-deftest lispm-desktop-test-settings-security-on-tty ()
  "In a text terminal the Security panel draws its groups, its status and
its buttons as text, including the group boxes, and says how the password
stands without asking for it."
  (lispm-desktop-setup-settings)
  (lispm-desktop-test--on-tty
    (let ((asked nil))
      (cl-letf (((symbol-function 'lispm-desktop-settings--security-p) #'always)
                ((symbol-function 'lispm-auth-store-exists-p) #'always)
                ((symbol-function 'lispm-auth-locked-p) #'ignore)
                ((symbol-function 'lispm-auth-app-requires-password-p)
                 (lambda (app) (push app asked) t))
                ((symbol-function 'lispm-auth-change-password) #'ignore)
                ((symbol-function 'lispm-auth-lock) #'ignore))
        (with-current-buffer (lispm-desktop-settings-select 'security)
          (let ((text (lispm-desktop-test--settings-text)))
            (should (string-search "Password" text))
            (should (string-search "Applications" text))
            (should (string-search "open for this session" text))
            (should (string-search "Ask for the password when the Desktop starts" text))
            (should (lispm-desktop-test--settings-button "Change Password…"))
            (should (lispm-desktop-test--settings-button "Lock Now")))
          ;; The groups are boxed in text, not drawn as images.
          (should (string-match-p "┌" (buffer-string)))
          ;; Reading how the password stands asks for it nowhere.
          (should (equal asked '(desktop))))))))

(ert-deftest lispm-desktop-test-settings-text-width-on-tty ()
  "On a text terminal a panel's group margins are counted in cells, as
the window's width is, so a paragraph wraps to the box it is in rather
than to a fraction of it."
  (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) (selected-window)))
            ((symbol-function 'window-body-width) (lambda (&rest _) 100)))
    (should (= (lispm-desktop-settings--text-width 3) 49))
    (lispm-desktop-test--on-tty
      (should (= (lispm-desktop-settings--text-width 3) 89)))))

(ert-deftest lispm-desktop-test-guide-security-on-tty ()
  "In a text terminal the guide's last step draws its title and what it
says as text, its Done and Back buttons too, with no image where the
graphical guide shows the password's icon."
  (lispm-desktop-test--on-tty
    (cl-letf (((symbol-function 'lispm-desktop-settings--security-p) #'always)
              ((symbol-function 'lispm-desktop-guide--frame) #'ignore)
              ((symbol-function 'lispm-desktop-platinum-set-coach-mark) #'ignore))
      (let ((lispm-desktop-guide--index (1- (length (lispm-desktop-guide--steps)))))
        (with-current-buffer (get-buffer-create lispm-desktop-guide-buffer-name)
          (lispm-desktop-guide--render)
          (let ((text (buffer-string))
                (labels (delq nil
                              (mapcar (lambda (position)
                                        (get-text-property position 'lispm-ui-label))
                                      (number-sequence (point-min) (1- (point-max)))))))
            (should (string-search "Your password" text))
            (should (string-search "Security control panel" text))
            (should (member "Back" labels))
            (should (member "Done" labels))
            ;; The icon is not drawn in a terminal.
            (should-not (seq-some
                         (lambda (position)
                           (eq (car-safe (get-text-property position 'display))
                               'image))
                         (number-sequence (point-min) (1- (point-max)))))))))))

(defun lispm-desktop-test-report-catalogs ()
  "Print, for each language, the messages its catalog lacks and those it
holds no longer.  Run with `make i18n'."
  (lispm-kit-i18n-report 'lispm-desktop (lispm-desktop-test--messages)))

(ert-deftest lispm-desktop-test-security-timeout-saves-choice ()
  (dolist (entry '(("5 minutes" . 5) ("Never" . nil)))
    (let (applied saved)
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (car entry)))
                ((symbol-function 'lispm-auth-set-auto-lock)
                 (lambda (value) (setq applied (list value))))
                ((symbol-function 'lispm-desktop-settings--save)
                 (lambda (variable value) (setq saved (list variable value)))))
        (lispm-desktop-settings--security-timeout)
        (should (equal applied (list (cdr entry))))
        (should (equal saved (list 'lispm-auth-auto-lock (cdr entry))))))))

(ert-deftest lispm-desktop-test-fast-install-concurrency ()
  "Verify cached response buffer, prefetched clone reuse, and parallel deferred compilation."
  ;; 1. Cached response buffer skips -readme.txt and MELPA .sig and serves local files.
  (let* ((tmp (make-temp-file "lispm-fast-install-" t))
         (lispm-desktop-deps--fast-install-active t)
         (lispm-desktop-deps--prefetch-dir tmp)
         (package-check-signature 'allow-unsigned)
         (called nil))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "demo-1.0.el" tmp)
            (insert ";;; demo.el\n"))
          (should-not (lispm-desktop-deps--cached-response-buffer
                       (lambda (&rest _) (setq called t))
                       "https://melpa.org/packages/" #'ignore
                       :file "demo-readme.txt" :noerror t))
          (should-not called)
          (should-not (lispm-desktop-deps--cached-response-buffer
                       (lambda (&rest _) (setq called t))
                       "https://melpa.org/packages/" #'ignore
                       :file "demo-1.0.el.sig" :noerror t))
          (should-not called)
          (lispm-desktop-deps--cached-response-buffer
           (lambda (url _fn &rest args)
             (setq called (list url (plist-get args :file))))
           "https://melpa.org/packages/" #'ignore
           :file "demo-1.0.el")
          (should (equal called (list (file-name-as-directory (expand-file-name tmp)) "demo-1.0.el"))))
      (ignore-errors (delete-directory tmp t))))
  ;; 2. Deferred compile queues package-desc and flushes in parallel batch workers.
  (let* ((tmp (make-temp-file "lispm-parallel-compile-" t))
         (pkg1 (expand-file-name "pkg1-1.0" tmp))
         (pkg2 (expand-file-name "pkg2-1.0" tmp))
         (desc1 (package-desc-create :name 'pkg1 :version '(1 0) :dir pkg1))
         (desc2 (package-desc-create :name 'pkg2 :version '(1 0) :dir pkg2))
         (lispm-desktop-deps--fast-install-active t)
         (lispm-desktop-deps--deferred-compile-queue nil)
         (lispm-desktop-deps-compile-jobs 2))
    (unwind-protect
        (progn
          (make-directory pkg1 t)
          (make-directory pkg2 t)
          (with-temp-file (expand-file-name "pkg1.el" pkg1)
            (insert ";;; -*- lexical-binding: t; -*-\n(defun pkg1-hello () 42)\n(provide 'pkg1)\n"))
          (with-temp-file (expand-file-name "pkg2.el" pkg2)
            (insert ";;; -*- lexical-binding: t; -*-\n(defun pkg2-hello () 99)\n(provide 'pkg2)\n"))
          (lispm-desktop-deps--defer-compile (lambda (_) (error "Should defer")) desc1)
          (lispm-desktop-deps--defer-compile (lambda (_) (error "Should defer")) desc2)
          (should (= (length lispm-desktop-deps--deferred-compile-queue) 2))
          (lispm-desktop-deps-flush-deferred-compiles t)
          (should (null lispm-desktop-deps--deferred-compile-queue))
          (should (file-regular-p (expand-file-name "pkg1.elc" pkg1)))
          (should (file-regular-p (expand-file-name "pkg2.elc" pkg2))))
      (ignore-errors (delete-directory tmp t)))))

(ert-deftest lispm-desktop-test-gui-console-and-prompt-routing ()
  "GUI-initiated actions route messages to the Console (suppressing the
echo area) and route prompts to LispM UI, whereas keyboard operations
behave natively."
  (let ((lispm-ui-intercept-in-tests t)
        (lispm-desktop-console-capture-messages nil)
        (lispm-desktop-console--events nil)
        (lispm-desktop-console--quiet nil))
    ;; 1. Native keyboard operation: returns nil (shown in echo area) and does not enter Console.
    (let ((lispm-ui-in-gui-action nil)
          (lispm-ui--command-from-mouse nil)
          (last-input-event ?a)
          (last-command-event ?a))
      (should-not (lispm-desktop-console--message "Keyboard echo"))
      (should-not lispm-desktop-console--events))
    ;; 2. GUI-initiated operation: returns t (suppressed from echo area) and enters Console.
    (let ((lispm-ui-in-gui-action t))
      (should (eq (lispm-desktop-console--message "GUI status log") t))
      (should (= (length lispm-desktop-console--events) 1))
      (let ((ev (car lispm-desktop-console--events)))
        (should (eq (lispm-desktop-console-event-severity ev) 'note))
        (should (equal (lispm-desktop-console-event-source ev) "LispM"))
        (should (equal (lispm-desktop-console-event-message ev) "GUI status log"))))
    ;; 3. App UI button/menu call binds `lispm-ui-in-gui-action' to t.
    (let ((seen-gui nil))
      (lispm-desktop-app-ui-call (selected-window)
                                 (lambda ()
                                   (setq seen-gui (lispm-ui-gui-action-p))))
      (should seen-gui))))

(provide 'lispm-desktop-test-language-and-tty-security)
;;; lispm-desktop-test-language-and-tty-security.el ends here
