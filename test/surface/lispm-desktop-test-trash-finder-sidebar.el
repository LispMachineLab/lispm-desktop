;;; lispm-desktop-test-trash-finder-sidebar.el --- Trash finder sidebar tests  -*- lexical-binding: t; -*-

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

(ert-deftest lispm-desktop-test-trash-full ()
  "The Trash is full when it holds anything but Finder's .DS_Store: counted
where it can be read, measured by its link count where it cannot."
  (cl-letf (((symbol-function 'directory-files)
             (lambda (&rest _) '(".DS_Store" "old.txt"))))
    (should (lispm-desktop-trash-full-p)))
  (cl-letf (((symbol-function 'directory-files) (lambda (&rest _) '(".DS_Store"))))
    (should-not (lispm-desktop-trash-full-p)))
  (dolist (case '((3 t nil) (4 t t) (2 nil nil) (3 nil t)))
    (pcase-let ((`(,links ,ds-store ,full) case))
      (cl-letf (((symbol-function 'directory-files)
                 (lambda (&rest _) (signal 'file-error '("Operation not permitted"))))
                ((symbol-function 'file-attributes)
                 (lambda (&rest _) (list t links 501 20 nil nil nil 64)))
                ((symbol-function 'file-exists-p) (lambda (_) ds-store)))
        (should (eq (and (lispm-desktop-trash-full-p) t) full))))))

(ert-deftest lispm-desktop-test-trash-looked-at-while-shown ()
  "The Trash is looked at every few seconds only while the desktop shows,
and then reads two names at most, however much it holds."
  (let ((looked 0) (shown nil) (count nil))
    (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) shown))
              ((symbol-function 'lispm-desktop-check-trash) (lambda () (cl-incf looked))))
      (lispm-desktop--trash-tick)
      (should (= looked 0))
      (setq shown 'window)
      (lispm-desktop--trash-tick)
      (should (= looked 1)))
    (cl-letf (((symbol-function 'directory-files)
               (lambda (&rest arguments) (setq count (nth 4 arguments)) '("old.txt"))))
      (should (lispm-desktop-trash-full-p))
      (should (eql count 2)))))

(ert-deftest lispm-desktop-test-closing-the-last-window-shows-the-desktop ()
  "The close box takes a window away while others remain in the main area;
the last one uncovers the desktop, as the desktop's setup has it."
  (save-window-excursion
    (delete-other-windows)
    (let ((lispm-desktop-platinum-last-window-function #'lispm-desktop-show)
          (first (generate-new-buffer " lispm-desktop-test-first"))
          (second (generate-new-buffer " lispm-desktop-test-second")))
      (set-window-buffer (selected-window) first)
      (let ((other (split-window-right)))
        (set-window-buffer other second)
        (lispm-desktop-platinum-close-window other)
        (should-not (window-live-p other))
        (should-not (buffer-live-p second))
        (lispm-desktop-platinum-close-window (selected-window))
        (should-not (buffer-live-p first))
        (should (lispm-desktop-p (selected-window)))))))

(ert-deftest lispm-desktop-test-editor-opens-on-the-startup-screen ()
  "In the editor, the last window closed shows Emacs's own startup screen."
  (save-window-excursion
    (delete-other-windows)
    (let ((lispm-desktop-empty-function #'lispm-desktop-editor--show-splash)
          (lispm-desktop-platinum-last-window-function #'lispm-desktop-show)
          (buffer (generate-new-buffer " lispm-desktop-test-last")))
      (set-window-buffer (selected-window) buffer)
      (lispm-desktop-platinum-close-window (selected-window))
      (should (equal (buffer-name (window-buffer)) lispm-desktop-editor-splash-buffer-name)))))

(ert-deftest lispm-desktop-test-editor-strip-never-scrolls ()
  "The title strip is never scrolled sideways: drawn, its point is before
the tabs and its window unscrolled, as a strip scrolled to the tabs' end
while it was narrower than they for a moment showed no tabs."
  (save-window-excursion
    (delete-other-windows)
    (let ((buffer (lispm-desktop-editor--strip-buffer)))
      (unwind-protect
          (cl-letf (((symbol-function 'lispm-desktop-editor-frame) #'selected-frame)
                    ((symbol-function 'lispm-desktop-sidebar-current-view) (lambda () 'files))
                    ((symbol-function 'lispm-desktop-platinum-tabs)
                     (lambda (_tabs width) (make-string (/ width (frame-char-width)) ?=))))
            (with-current-buffer buffer
              (should-not auto-hscroll-mode))
            (set-window-buffer (selected-window) buffer)
            (with-current-buffer buffer
              (let ((inhibit-read-only t))
                (insert (make-string 200 ?=))))
            (set-window-point (selected-window) (with-current-buffer buffer (point-max)))
            (set-window-hscroll (selected-window) 40)
            (lispm-desktop-editor--render-strip)
            (should (= (window-hscroll (selected-window)) 0))
            (should (= (window-point (selected-window)) 1))
            (should (= (with-current-buffer buffer (point)) 1)))
        (kill-buffer buffer)))))

(ert-deftest lispm-desktop-test-new-workspace-opens-on-the-desktop ()
  "A workspace opened onto *scratch* shows the desktop instead."
  (save-window-excursion
    (delete-other-windows)
    (set-window-buffer (selected-window) (get-buffer-create "*scratch*"))
    (lispm-desktop--on-new-workspace)
    (should (lispm-desktop-p))))

(defmacro lispm-desktop-test--with-folder (&rest body)
  "Run BODY with `folder' bound to a fresh folder of a few items."
  (declare (indent 0))
  `(let ((folder (make-temp-file "lispm-desktop-finder" t)))
     (unwind-protect
         (progn
           (make-directory (expand-file-name "zeta" folder))
           (make-directory (expand-file-name "Alpha/.git" folder) t)
           (dolist (name '("notes.org" "init.el" "beta.txt" ".hidden"))
             (write-region "" nil (expand-file-name name folder)))
           ,@body)
       (delete-directory folder t))))

(ert-deftest lispm-desktop-test-finder-reads-folders ()
  "A folder's items come by name, case aside, hidden ones left out, each
with its large icon."
  (lispm-desktop-test--with-folder
    (let ((items (lispm-desktop-finder--read folder)))
      (should (equal (mapcar #'car items) '("Alpha" "beta.txt" "init.el" "notes.org" "zeta")))
      (should (cdr (assoc "zeta" items)))
      (should-not (cdr (assoc "init.el" items)))
      (should (equal (lispm-desktop-finder--icon-name folder (assoc "Alpha" items)) "folder-git-32"))
      (should (equal (lispm-desktop-finder--icon-name folder (assoc "zeta" items)) "folder-32"))
      (should (equal (lispm-desktop-finder--icon-name folder (assoc "init.el" items)) "document-lisp-32"))
      (should (equal (lispm-desktop-finder--icon-name folder (assoc "notes.org" items)) "document-org-32"))
      (should (equal (lispm-desktop-finder--icon-name folder (assoc "beta.txt" items)) "document-32")))))

(ert-deftest lispm-desktop-test-finder-history ()
  "Opening a folder records the one left: back, forward and up move through
them, up selecting the folder it came from."
  (lispm-desktop-test--with-folder
    (let ((root (file-name-as-directory folder)))
      (with-current-buffer (lispm-desktop-finder--buffer)
        (setq lispm-desktop-finder--directory nil lispm-desktop-finder--back nil lispm-desktop-finder--forward nil))
      (lispm-desktop-finder--go folder)
      (lispm-desktop-finder--go (expand-file-name "zeta" folder) t)
      (lispm-desktop-finder--in
        (should (equal lispm-desktop-finder--back (list root)))
        (should (equal (lispm-desktop-finder--title lispm-desktop-finder--directory) "zeta")))
      (lispm-desktop-finder-back)
      (lispm-desktop-finder--in
        (should (equal lispm-desktop-finder--directory root))
        (should (equal lispm-desktop-finder--forward (list (file-name-as-directory
                                                            (expand-file-name "zeta" folder))))))
      (lispm-desktop-finder-forward)
      (lispm-desktop-finder-up)
      (lispm-desktop-finder--in
        (should (equal lispm-desktop-finder--directory root))
        (should (equal lispm-desktop-finder--selected "zeta"))
        (should (string-match-p "\\`5 items" (lispm-desktop-finder--info)))))
    (kill-buffer lispm-desktop-finder-buffer-name)))

(defun lispm-desktop-test--file-enabled-p (action)
  "Find ACTION in the File menu and return its enabled state."
  (let ((entry (seq-find (lambda (item)
                           (and (consp item) (eq (plist-get item :action) action)))
                         (lispm-desktop--file-items))))
    (should entry)
    (lispm-ui-menu--enabled-p entry)))

(ert-deftest lispm-desktop-test-finder-file-menu-selection ()
  "File opens one Finder item, trashes groups and respects desktop focus."
  (lispm-desktop-test--with-folder
    (with-temp-buffer
      (let ((lispm-finder-buffer-name (buffer-name))
            (lispm-desktop-finder--had-focus t))
        (lispm-finder-mode)
        (lispm-desktop-finder--go folder)
        ;; The menu bar can build the menu outside the Finder buffer.
        (with-temp-buffer
          (setq-local lispm-desktop--selected 'home)
          (cl-letf* ((desktop (current-buffer))
                     ((symbol-function 'lispm-desktop-buffer) (lambda () desktop))
                     ((symbol-function 'lispm-desktop-finder-shown-p) (lambda () t)))
            (should-not (lispm-desktop-test--file-enabled-p 'lispm-desktop-finder-open))
            (should-not (lispm-desktop-test--file-enabled-p 'lispm-desktop-finder-move-to-trash))
            (lispm-desktop-finder--select "beta.txt")
            (should (lispm-desktop-test--file-enabled-p 'lispm-desktop-finder-open))
            (should (lispm-desktop-test--file-enabled-p 'lispm-desktop-finder-move-to-trash))
            (lispm-finder-select-all)
            (should-not (lispm-desktop-test--file-enabled-p 'lispm-desktop-finder-open))
            (should (lispm-desktop-test--file-enabled-p 'lispm-desktop-finder-move-to-trash))
            (should (lispm-desktop-test--file-enabled-p 'lispm-desktop-finder-new-folder))
            (should-not (lispm-desktop-test--file-enabled-p 'lispm-desktop-finder-make-alias))
            (setq lispm-desktop-finder--had-focus nil)
            (should (lispm-desktop-test--file-enabled-p 'lispm-desktop-open))
            (setq lispm-desktop--selected nil)
            (should-not (lispm-desktop-test--file-enabled-p 'lispm-desktop-open))))))))

(ert-deftest lispm-desktop-test-finder-moves-to-trash ()
  "Command-Delete sends the selected item to the Trash and selects the next."
  (lispm-desktop-test--with-folder
    (let ((trashed nil))
      (cl-letf (((symbol-function 'move-file-to-trash)
                 (lambda (file) (push file trashed) (delete-file file))))
        (lispm-desktop-finder--go folder)
        (lispm-desktop-finder--select "beta.txt")
        (lispm-desktop-finder-move-to-trash)
        (should (equal trashed (list (expand-file-name "beta.txt" folder))))
        (lispm-desktop-finder--in
          (should-not (assoc "beta.txt" lispm-desktop-finder--items))
          (should (equal lispm-desktop-finder--selected "init.el")))))
    (kill-buffer lispm-desktop-finder-buffer-name)))

(ert-deftest lispm-desktop-test-finder-finds-an-item ()
  "An item is found where it is drawn by its name, a string: its icon, or
its name under it."
  (with-temp-buffer
    (insert "  " (propertize "I" 'lispm-desktop-finder-item (copy-sequence "notes.org"))
            " " (propertize "J" 'lispm-desktop-finder-item (copy-sequence "zeta"))
            "\n " (propertize " notes.org " 'lispm-desktop-finder-item (copy-sequence "notes.org")) "\n")
    (should (= (lispm-desktop-finder--item-position "notes.org") 3))
    (should (= (lispm-desktop-finder--item-position "zeta") 5))
    (should (= (lispm-desktop-finder--item-position "notes.org" t) 8))
    (should-not (lispm-desktop-finder--item-position "beta.txt"))))

(ert-deftest lispm-desktop-test-finder-drags-to-trash ()
  "An item dragged out of the window onto the desktop's Trash is thrown
away, the next one selected; one let go elsewhere stays."
  (lispm-desktop-test--with-folder
    (let ((trashed nil)
          (on-trash nil)
          (dragged nil))
      (cl-letf (((symbol-function 'move-file-to-trash)
                 (lambda (file) (push file trashed) (delete-file file)))
                ((symbol-function 'lispm-desktop-drag-to-trash)
                 (lambda (icon label) (push (cons icon label) dragged) on-trash)))
        (lispm-desktop-finder--go folder)
        (lispm-desktop-finder--select "beta.txt")
        (lispm-desktop-finder--drag "beta.txt")
        (should-not trashed)
        (should (equal (car dragged) '("document-32" . "beta.txt")))
        (setq on-trash t)
        (lispm-desktop-finder--drag "beta.txt")
        (should (equal trashed (list (expand-file-name "beta.txt" folder))))
        (lispm-desktop-finder--in
          (should-not (assoc "beta.txt" lispm-desktop-finder--items))
          (should (equal lispm-desktop-finder--selected "init.el")))))
    (kill-buffer lispm-desktop-finder-buffer-name)))

(ert-deftest lispm-desktop-test-finder-uninstalls-applications ()
  "In the Applications folder, an application installed is thrown away by
uninstalling it, the menu item reading Uninstall…, and the folder shows
what is installed then; the App Store cannot be thrown away."
  (lispm-desktop-test--with-store
    (setq lispm-desktop-store-installed
          '((calculator :kind app :name "Calculator" :command calc :installed "built-in")))
    (let ((lispm-desktop-finder-folders
           '((applications :title "Applications" :icon "applications"
                           :items lispm-desktop-store--folder-items :trash "Uninstall…")))
          (uninstalled nil))
      (cl-letf (((symbol-function 'lispm-desktop-store-uninstall)
                 (lambda (id)
                   (push id uninstalled)
                   (lispm-desktop-store--forget id)
                   ;; As the Installer's window, shown, leaves its buffer
                   ;; current.
                   (set-buffer (get-buffer-create " *lispm-test-other*"))
                   t))
                ((symbol-function 'lispm-ui-alert)
                 (lambda (_icon message &rest _) (error "Alert: %s" message))))
        (lispm-desktop-finder--go 'applications)
        (should (equal (lispm-desktop-finder-trash-label) "Uninstall…"))
        (lispm-desktop-finder--select "App Store")
        (should-not (lispm-desktop-finder-trash-p))
        (should-error (lispm-desktop-finder-move-to-trash) :type 'user-error)
        (lispm-desktop-finder--select "Calculator")
        (should (lispm-desktop-finder-trash-p))
        (lispm-desktop-finder-move-to-trash)
        (should (equal uninstalled '(calculator)))
        (lispm-desktop-finder--in
          (should-not (assoc "Calculator" lispm-desktop-finder--items))))
      (kill-buffer " *lispm-test-other*")
      (kill-buffer lispm-desktop-finder-buffer-name))))

(ert-deftest lispm-desktop-test-finder-makes-aliases ()
  "In the Applications folder, an application's menu makes its alias on
the desktop, with Command-M too, once; the App Store, which the desktop
has an icon of, has none made, nor has an item of another folder."
  (lispm-desktop-test--with-store
    (setq lispm-desktop-store-installed
          '((calculator :kind app :name "Calculator" :command calc :installed "built-in")))
    (lispm-desktop-store--register-installed)
    (let ((lispm-desktop-finder-folders
           '((applications :title "Applications" :icon "applications"
                           :items lispm-desktop-store--folder-items :trash "Uninstall…")))
          (lispm-desktop-aliases nil)
          (shown nil))
      (cl-letf (((symbol-function 'lispm-ui-menu) (lambda (items &rest _) (setq shown items))))
        (cl-flet ((item (label) (seq-find (lambda (item) (and (consp item) (equal (plist-get item :label) label)))
                                          shown)))
          (lispm-desktop-finder--go 'applications)
          (lispm-desktop-finder--select "App Store")
          (should-not (lispm-desktop-finder-alias-p))
          (lispm-desktop-finder--menu '(0 . 0))
          (should-not (plist-get (item "Make Alias on Desktop") :enabled))
          (lispm-desktop-finder--select "Calculator")
          (lispm-desktop-finder--menu '(0 . 0))
          (should (plist-get (item "Make Alias on Desktop") :enabled))
          (should (equal (plist-get (item "Make Alias on Desktop") :key) "M-m"))
          (should (eq (keymap-lookup lispm-desktop-finder-mode-map "M-m") 'lispm-desktop-finder-make-alias))
          (lispm-desktop-finder-make-alias)
          (should (equal lispm-desktop-aliases '(calculator)))
          (should-not (lispm-desktop-finder-alias-p))
          (should-error (lispm-desktop-finder-make-alias) :type 'user-error)
          (lispm-desktop-finder--go temporary-file-directory)
          (should-not (lispm-desktop-finder-alias-p))))
      (kill-buffer lispm-desktop-finder-buffer-name))))

(ert-deftest lispm-desktop-test-window-rolls-up-its-chrome ()
  "A floating window whose kind rolls its chrome, as the Finder window,
Control Panels and the App Store do, rolls up to its title bar, its header
and its bottom line put away, and down to its height again, its buffer
untouched."
  (save-window-excursion
    (delete-other-windows)
    (let ((frame (selected-frame))
          (window (selected-window))
          (lispm-desktop-app-window-kinds '((kind :roll chrome)))
          (heights nil))
      (with-temp-buffer
        (setq-local header-line-format "Header")
        (set-window-buffer window (current-buffer))
        (set-frame-parameter frame 'lispm-desktop-window-kind 'kind)
        (unwind-protect
            (cl-letf (((symbol-function 'set-frame-height)
                       (lambda (_frame height &optional _pretend _pixelwise) (push height heights))))
              (let ((height (frame-text-height frame)))
                (lispm-desktop-app-window-collapse-box window)
                (should (lispm-desktop-app-window-rolled-p frame))
                (should (eq (window-parameter window 'header-line-format) 'none))
                (should (eq (window-parameter window 'mode-line-format) 'none))
                (should (equal header-line-format "Header"))
                (lispm-desktop-app-window-collapse-box window)
                (should-not (lispm-desktop-app-window-rolled-p frame))
                (should (= (car heights) height))
                (should-not (window-parameter window 'header-line-format))
                (should-not (window-parameter window 'mode-line-format))))
          (set-frame-parameter frame 'lispm-desktop-window-kind nil)
          (set-frame-parameter frame 'lispm-desktop-platinum-rolled-up nil))))))

(ert-deftest lispm-desktop-test-sidebar-knows-no-view ()
  "The sidebar draws lists and shows one view at a time; the views add
themselves, so its file names no agent and no shell."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "lisp/lispm-desktop-sidebar.el" lispm-desktop-directory))
    (should-not (re-search-forward "lispm-desktop-\\(?:agent\\|shell\\)" nil t))))

(ert-deftest lispm-desktop-test-agent-navigation-keeps-visible-sidebar ()
  "Choosing a session keeps Agents open across new or restored workspaces,
preserving the list viewport and the newly selected session.  A hidden
sidebar stays hidden, and an already visible destination list is left alone."
  (dolist (case '((agents nil nil) (agents nil t) (agents files nil)
                  (agents agents nil) (nil nil nil) (files nil nil)
                  (nil agents nil)))
    (ert-info ((format "source/destination/new: %S" case))
      (let* ((source (nth 0 case)) (destination (nth 1 case)) (fresh (nth 2 case))
             (agents (generate-new-buffer " *sidebar navigation agents*"))
             (files (generate-new-buffer " *sidebar navigation files*"))
             (target (generate-new-buffer " *sidebar navigation target*"))
             (lispm-desktop-sidebar-views nil)
             (lispm-desktop-sidebar-prepare-function nil)
             (lispm-desktop-sidebar-change-hook nil)
             (renders 0) source-point source-start source-width
             destination-point destination-start destination-width
             (route nil))
        (save-window-excursion
          (delete-other-windows)
          (let ((main (selected-window)))
            (unwind-protect
                (cl-flet ((render ()
                            (cl-incf renders)
                            (let ((inhibit-read-only t))
                              (erase-buffer)
                              (dotimes (i 60) (insert (format "Session %d\n" i)))))
                          (show (buffer)
                            (set-window-buffer main buffer)
                            (select-window main)
                            buffer))
                  (lispm-desktop-sidebar-define-view
                   'agents :buffer (buffer-name agents) :mode #'special-mode :render #'render)
                  (lispm-desktop-sidebar-define-view
                   'files :buffer (buffer-name files) :mode #'special-mode :render #'render)
                  (when source
                    (lispm-desktop-sidebar-select source)
                    (let ((window (get-buffer-window (if (eq source 'agents) agents files))))
                      (window-resize window -8 t)
                      (set-window-point window 120)
                      (set-window-start window 60 t)
                      (setq source-point (window-point window)
                            source-start (window-start window)
                            source-width (window-total-width window))))
                  (cl-letf (((symbol-function 'lispm-desktop-agent--workspace-name)
                             (lambda (_) '("target" . "/tmp/")))
                            ((symbol-function 'lispm-desktop-workspace-enter)
                             (lambda (&rest _)
                               ;; Restoring another workspace replaces its side windows.
                               (dolist (buffer (list agents files))
                                 (when-let* ((window (get-buffer-window buffer)))
                                   (delete-window window)))
                               (when destination
                                 (lispm-desktop-sidebar-select destination)
                                 (let ((window (get-buffer-window
                                                (if (eq destination 'agents) agents files))))
                                   (set-window-point window 80)
                                   (set-window-start window 40 t)
                                   (setq destination-point (window-point window)
                                         destination-start (window-start window)
                                         destination-width (window-total-width window))))
                               fresh))
                            ((symbol-function 'lispm-desktop-workspace-show-alone)
                             (lambda (buffer) (setq route 'new) (show buffer)))
                            ((symbol-function 'lispm-desktop-sidebar-show-in-main)
                             (lambda (buffer) (setq route 'existing) (show buffer))))
                    (should (eq (lispm-desktop-agent--show target) target)))
                  (should (eq (selected-window) main))
                  (should (eq (window-buffer main) target))
                  (should (eq route (if fresh 'new 'existing)))
                  (if (or (eq source 'agents) (eq destination 'agents))
                      (let ((window (get-buffer-window agents)))
                        (should (window-live-p window))
                        (should-not (get-buffer-window files))
                        (should (= (window-point window)
                                   (if (eq destination 'agents) destination-point source-point)))
                        (should (= (window-start window)
                                   (if (eq destination 'agents) destination-start source-start)))
                        (should (= (window-total-width window)
                                   (if (eq destination 'agents) destination-width source-width)))
                        (when (and (eq source 'agents) (not (eq destination 'agents)))
                          ;; The public show command redraws after routing, using
                          ;; buffer point to retain the selected session's line.
                          (with-current-buffer agents
                            (should (= (point) source-point))
                            (let ((line (line-number-at-pos)))
                              (lispm-desktop-sidebar-refresh-list 'agents)
                              (should (= (line-number-at-pos) line))))))
                    (should-not (lispm-desktop-sidebar-current-view)))
                  ;; Existing destination Agents must not be toggled or redrawn.
                  (when (eq destination 'agents)
                    (should (= renders (+ (if source 1 0) 1)))))
              (mapc #'kill-buffer (list agents files target)))))))))

(ert-deftest lispm-desktop-test-sidebar-list-views ()
  "A list view gives only its buffer, mode and drawing: the sidebar shows it
drawn anew, draws it again with point on the same line, and hides it.  A
view defined again keeps its place."
  (let ((lispm-desktop-sidebar-views nil)
        (lispm-desktop-sidebar-prepare-function nil)
        (lispm-desktop-sidebar-change-hook nil)
        (name " *lispm-desktop-test list*")
        (renders 0))
    (cl-flet ((render ()
                (setq renders (1+ renders))
                (let ((inhibit-read-only t))
                  (erase-buffer)
                  (insert "first\nsecond\nthird\n"))))
      (lispm-desktop-sidebar-define-view 'one :title "One" :buffer name :mode #'special-mode :render #'ignore)
      (lispm-desktop-sidebar-define-view 'two :title "Two" :visible #'ignore :show #'ignore :hide #'ignore)
      (lispm-desktop-sidebar-define-view 'one :title "One" :buffer name :mode #'special-mode :render #'render)
      (should (equal (mapcar #'car lispm-desktop-sidebar-views) '(one two)))
      (save-window-excursion
        (delete-other-windows)
        (unwind-protect
            (progn
              (lispm-desktop-sidebar-select 'one)
              (should (eq (lispm-desktop-sidebar-current-view) 'one))
              (should (= renders 1))
              (with-current-buffer name
                (should (derived-mode-p 'special-mode))
                (goto-char (point-min))
                (forward-line 1))
              (lispm-desktop-sidebar-refresh-list 'one)
              (should (= renders 2))
              (with-current-buffer name
                (should (= (line-number-at-pos) 2)))
              (lispm-desktop-sidebar-select 'one)
              (should-not (lispm-desktop-sidebar-current-view)))
          (kill-buffer name))))))

(ert-deftest lispm-desktop-test-views-ask-the-editor-first ()
  "A view is asked for through the editor, which comes forward first."
  (let ((asked nil))
    (cl-letf (((symbol-function 'lispm-desktop-editor--prepare-view) (lambda () (setq asked t)))
              (lispm-desktop-sidebar-views '((test :visible ignore :show ignore :hide ignore)))
              (lispm-desktop-sidebar-prepare-function #'lispm-desktop-editor--prepare-view))
      (lispm-desktop-sidebar-select 'test)
      (should asked))))

(ert-deftest lispm-desktop-test-views-asked-for-elsewhere-show ()
  "A view asked for while the editor is out of sight is shown, though the
editor, coming forward, brings back the view it showed before; asked for
in the editor in front, it hides."
  (let* ((in-front nil)
         ;; The view the editor shows, seen or not: Agents, from startup.
         (shown 'agents)
         (define (lambda (view)
                   (list view
                         :visible (lambda () (and in-front (eq shown view)))
                         :show (lambda () (setq shown view))
                         :hide (lambda () (setq shown nil))))))
    (cl-letf (((symbol-function 'lispm-desktop-editor--prepare-view) (lambda () (setq in-front t)))
              (lispm-desktop-sidebar-views (list (funcall define 'files) (funcall define 'agents)))
              (lispm-desktop-sidebar-prepare-function #'lispm-desktop-editor--prepare-view)
              (lispm-desktop-sidebar-change-hook nil))
      (lispm-desktop-sidebar-select 'agents)
      (should (eq shown 'agents))
      (lispm-desktop-sidebar-select 'agents)
      (should-not shown)
      ;; Another view asked for from the desktop replaces the one brought back.
      (lispm-desktop-sidebar-select 'agents)
      (setq in-front nil)
      (lispm-desktop-sidebar-select 'files)
      (should (eq shown 'files)))))

(provide 'lispm-desktop-test-trash-finder-sidebar)
;;; lispm-desktop-test-trash-finder-sidebar.el ends here
