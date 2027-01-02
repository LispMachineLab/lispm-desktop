;;; lispm-desktop-panels-scenarios.el --- Exercise folders and control panels  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Mount application UI in the test frame.  Use the real navigation,
;; radio buttons and redraw paths without opening external apps or
;; persisting preferences.

;;; Code:

(require 'lispm-desktop-visual)
(require 'lispm-desktop-settings)
(require 'lispm-desktop-surface)
(require 'lispm-finder)

(ert-deftest lispm-desktop-visual-applications ()
  "Keep a virtual app selected by ID through a name change and removal."
  :tags '(lispm-visual)
  (lispm-desktop-visual-expect-coverage 'applications '(filter select relabel remove))
  (let* ((lispm-desktop-apps nil)
         (extension '(extra :kind extension :name "Extra"))
         (lispm-desktop-store-installed (list '(notes :kind app :name "Notes") extension))
         (lispm-finder-folders
          '((applications :title "Applications" :icon "applications"
                          :items lispm-desktop-store--folder-items))))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (lispm-finder-mode)
        (setq-local mode-line-format nil)
        (lispm-finder--go 'applications)
        (let* ((idle (lispm-desktop-visual-step "apps" :see "Notes"))
               (store (lispm-desktop-visual-glyph-region
                       (lispm-desktop-visual-wait-for-text "App Store"))))
          (should-not (lispm-desktop-automation-text-positions "Extra"))
          (should-not (lispm-finder-real-p))
          (lispm-desktop-visual-cover 'applications 'filter)
          (let ((selected (lispm-desktop-visual-step "selected" :click "Notes" :changed idle)))
            (should (eq (lispm-finder-selected-app) 'notes))
            (lispm-desktop-visual-compare idle selected :region store)
            (lispm-desktop-visual-cover 'applications 'select)
            ;; Change the label and sort position without changing the application ID.
            (setq lispm-desktop-store-installed (list '(notes :kind app :name "Agenda") extension))
            (let ((updated (lispm-desktop-visual-step
                            "relabelled" :key "M-r" :see "Agenda" :changed selected)))
              (should (eq (lispm-finder-selected-app) 'notes))
              (should (equal (lispm-finder-selected-item) "Agenda"))
              (should-not (lispm-desktop-automation-text-positions "Notes"))
              (lispm-desktop-visual-cover 'applications 'relabel)
              (setq lispm-desktop-store-installed (list extension))
              (lispm-desktop-visual-step "removed" :key "M-r" :changed updated)
              (should-not (lispm-finder-selected-item))
              (should-not (lispm-finder-selected-app))
              (should (equal (mapcar #'car lispm-finder--items) '("App Store")))
              (lispm-desktop-visual-cover 'applications 'remove))))))))

(ert-deftest lispm-desktop-visual-control-panels ()
  "Visit every available control panel by keyboard in the localized folder."
  :tags '(lispm-visual)
  (let ((lispm-finder-folders
         '((control-panels :title "Control Panels" :icon "control-panels"
                           :items lispm-desktop-settings--folder-items)))
        (ids (mapcar #'car (lispm-desktop-settings--categories))))
    (should-not (seq-difference '(settings-appearance settings-general settings-internet
                                 settings-system settings-apps settings-security) ids))
    (lispm-desktop-visual-expect-coverage 'panel ids)
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (lispm-finder-mode)
        (setq-local mode-line-format nil)
        (lispm-finder--go 'control-panels)
        (let ((idle (lispm-desktop-visual-capture "folder")))
          ;; Finder sorts translated names.  The app ID remains stable.
          (pcase-dolist (`(,label ,_ ,id) lispm-finder--items)
            (let ((region (lispm-desktop-visual-glyph-region
                           (posn-at-point (lispm-finder--item-position label t)))))
              (lispm-desktop-visual-step (symbol-name id) :key "TAB"
                                         :region region :changed idle)
              (should (eq (lispm-finder-selected-app) id))
              (should (equal (lispm-finder-selected-item) label))
              (lispm-desktop-visual-cover 'panel id)))
          (lispm-desktop-visual-step "deselect" :key "<escape>" :same idle)
          (should-not (lispm-finder-selected-app)))))))

(defun lispm-desktop-visual--with-panel (panel scenario)
  "Mount PANEL in the test window and run SCENARIO without a child frame."
  (let* ((category (lispm-desktop-settings-category panel))
         (lispm-desktop-settings--last-panel nil)
         (name (lispm-desktop-settings--buffer-name category)))
    (should-not (get-buffer name))
    (save-window-excursion
      (let ((buffer (lispm-desktop-settings--buffer category)))
        (unwind-protect
            (progn
              (switch-to-buffer buffer)
              (setq-local mode-line-format nil)
              (lispm-desktop-settings-select panel)
              (redisplay t)
              (funcall scenario))
          (kill-buffer buffer))))))

(defun lispm-desktop-visual--radio-region (label)
  "Return the displayed indicator region for the radio button named LABEL."
  ;; Descriptive notes can repeat a label, so inspect just the controls.
  (let ((button (next-button (point-min))))
    (while (and button (not (equal label (string-trim (button-label button)))))
      (setq button (next-button (button-end button))))
    (should button)
    (let ((position (posn-at-point (button-start button))))
      (should (posn-image position))
      (lispm-desktop-visual-glyph-region position))))

(defun lispm-desktop-visual--keyboard-options (keyboard)
  "Change the keyboard preference in memory and restore the KEYBOARD display."
  (let* ((vim (lispm-desktop-visual--radio-region (lispm-desktop-tr "Vim keys")))
         (emacs (lispm-desktop-visual--radio-region (lispm-desktop-tr "Emacs keys")))
         (focus (lispm-desktop-visual-step "focus" :key "TAB" :region vim :changed keyboard)))
    ;; At thumbnail resolution the focus ring bleeds into the adjacent
    ;; row.  Check that the other button's centre dot stays unchanged.
    (should (eq lispm-desktop-editing-style 'emacs))
    (pcase-let ((`(,x ,y ,w ,h) emacs))
      (lispm-desktop-visual-compare keyboard focus
                                    :region (list (+ x 4) (+ y (/ h 2))
                                                  (- w 8) (max 1 (/ h 4)))))
    (lispm-desktop-visual-cover 'general 'focus)
    ;; Let the control redraw from the dynamically bound preference.
    (cl-letf (((symbol-function 'customize-save-variable)
               (lambda (variable value)
                 (should (eq variable 'lispm-desktop-editing-style))
                 (setq lispm-desktop-editing-style value))))
      (let ((active (lispm-desktop-visual-step "vim" :key "SPC" :region vim :changed focus)))
        (should (eq lispm-desktop-editing-style 'vim))
        (lispm-desktop-visual-compare focus active :region emacs :min 1 :max nil)
        (lispm-desktop-visual-step "next" :key "TAB" :region emacs :changed active)
        (lispm-desktop-automation-key "RET")
        (should (eq lispm-desktop-editing-style 'emacs))
        (lispm-desktop-visual-step "restored" :key "<backtab>" :same focus)
        (lispm-desktop-visual-cover 'general 'radio)))))

(ert-deftest lispm-desktop-visual-general ()
  "Navigate the General tabs and switch the keyboard preferences twice."
  :tags '(lispm-visual)
  (lispm-desktop-visual-expect-coverage
   'general (append (mapcar #'car (lispm-desktop-settings--panels 'settings-general))
                    '(focus radio)))
  (let ((lispm-desktop-editing-style 'emacs))
    (cl-letf (((symbol-function 'lispm-desktop-system-language) (lambda () 'en-US))
              ((symbol-function 'lispm-desktop-startup-login-file) #'ignore))
      (lispm-desktop-visual--with-panel
       'language
       (lambda ()
         (let ((language (lispm-desktop-visual-step
                          "language" :see (lispm-desktop-tr "The computer's language"))))
           (should (eq lispm-desktop-settings--panel 'language))
           (lispm-desktop-visual-cover 'general 'language)
           (let ((keyboard (lispm-desktop-visual-step
                            "keyboard" :key "<right>" :see (lispm-desktop-tr "Vim keys")
                            :changed language)))
             (should (eq lispm-desktop-settings--panel 'keyboard))
             (lispm-desktop-visual-cover 'general 'keyboard)
             (lispm-desktop-visual--keyboard-options keyboard)
             (lispm-desktop-visual-step "startup" :key "<right>"
                                        :see (lispm-desktop-tr "Focus Mode") :changed keyboard)
             (should (eq lispm-desktop-settings--panel 'startup))
             (lispm-desktop-visual-cover 'general 'startup)
             (lispm-desktop-visual-step "wrap" :key "<right>" :same language))))))))

(ert-deftest lispm-desktop-visual-appearance ()
  "Walk all theme choices, move back to the desktop tab and return."
  :tags '(lispm-visual)
  (lispm-desktop-visual-expect-coverage 'theme (mapcar #'car lispm-desktop-themes))
  (let ((lispm-desktop-picture nil)
        ;; The release harness sets the look but does not run theme setup.
        (lispm-desktop-theme (if (assq lispm-desktop-look lispm-desktop-themes)
                                 lispm-desktop-look 'platinum)))
    (lispm-desktop-visual--with-panel
     'themes
     (lambda ()
       (let* ((initial (lispm-desktop-visual-capture "themes"))
              (previous initial))
         (dolist (entry lispm-desktop-themes)
           (let* ((theme (car entry))
                  (label (plist-get (cdr entry) :label))
                  (position (lispm-desktop-visual--radio-region label)))
             (setq previous (lispm-desktop-visual-step
                             (symbol-name theme) :key "TAB" :region position :changed previous))
             (should (string-search label (button-label (button-at (point)))))
             (lispm-desktop-visual-cover 'theme theme)))
         (lispm-desktop-visual-step "desktop" :key "<left>" :changed previous
                                    :see (lispm-desktop-tr "From the theme"))
         (should (eq lispm-desktop-settings--panel 'desktop))
         (lispm-desktop-visual-step "back" :key "<right>" :same initial)
         (should (eq lispm-desktop-settings--panel 'themes)))))))

(provide 'lispm-desktop-panels-scenarios)
;;; lispm-desktop-panels-scenarios.el ends here
