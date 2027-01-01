;;; lispm-desktop-test-themes-and-families.el --- Themes and families tests  -*- lexical-binding: t; -*-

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

;;;; Looks

(defun lispm-desktop-test--theme-palette (theme)
  "Return the palette THEME gives, one of the themes of themes/."
  (let ((custom-theme-load-path (cons (expand-file-name "themes/" lispm-desktop-directory)
                                      custom-theme-load-path)))
    (unwind-protect
        (progn
          (load-theme theme t)
          (lispm-ui-merge-palette
           (lispm-ui-derive-palette "#FFFFFF" "#000000" "#808080" "#000080")
           lispm-desktop-platinum-colors))
      (disable-theme theme))))

(ert-deftest lispm-desktop-test-sidebar-selection-contrast ()
  "Keep every foreground's full contrast, with an explicit selection edge.
Only a list without a distinct preserving background may replace text colours."
  (dolist (theme '(dracula platinum win3 os2 phosphor neon))
    (let* ((palette (pcase theme
                      ('dracula (lispm-desktop-test--dracula-palette))
                      ('platinum (lispm-desktop-test--platinum-palette))
                      (_ (lispm-desktop-test--theme-palette theme))))
           ;; Dracula is external to the checkout: its upstream face
           ;; colours are fixtures; bundled themes are loaded below.
           (foregrounds
            (if (eq theme 'dracula)
                '((default . "#f8f8f2") (shadow . "#6272a4")
                  (success . "#50fa7b") (warning . "#ffb86c") (error . "#ff5555")
                  (font-lock-function-name-face . "#50fa7b")
                  (font-lock-keyword-face . "#ff79c6")
                  (font-lock-type-face . "#8be9fd")
                  (font-lock-constant-face . "#bd93f9")
                  (font-lock-variable-name-face . "#f8f8f2")
                  (lispm-agents-claude-icon . "#D97757"))
              (let ((custom-theme-load-path
                     (cons (expand-file-name "themes/" lispm-desktop-directory)
                           custom-theme-load-path)))
                (unwind-protect
                    (progn
                      (load-theme theme t)
                      (mapcar (lambda (face) (cons face (face-foreground face nil t)))
                              (append '(default shadow success warning error lispm-agents-claude-icon)
                                      lispm-agents-label-faces)))
                  (disable-theme theme)))))
           (region (if (eq theme 'dracula) "#44475a"
                     (let ((custom-theme-load-path
                            (cons (expand-file-name "themes/" lispm-desktop-directory)
                                  custom-theme-load-path)))
                       (unwind-protect
                           (progn (load-theme theme t) (face-background 'region nil t))
                         (disable-theme theme))))))
    (dolist (lispm-desktop-look '(platinum win3 os2 phosphor neon))
      (let ((lispm-ui-current-palette palette)
            (faces (make-hash-table))
            (background (symbol-function 'face-background))
            (foreground (symbol-function 'face-foreground)))
        ;; Record face changes without changing the test runner's faces.
        (cl-letf (((symbol-function 'display-graphic-p) #'ignore)
                  ((symbol-function 'face-foreground)
                   (lambda (face &optional frame inherit)
                     (or (alist-get face foregrounds)
                         (funcall foreground face frame inherit))))
                  ((symbol-function 'set-face-attribute)
                   (lambda (face _frame &rest attributes)
                     (puthash face (append attributes (gethash face faces)) faces)))
                  ((symbol-function 'face-background)
                   (lambda (face &optional frame inherit)
                     (pcase face
                       ('lispm-desktop-platinum-list-body
                        (plist-get (gethash face faces) :background))
                       ('region region)
                       (_ (funcall background face frame inherit))))))
          (lispm-desktop-platinum-apply-faces)
          (let* ((body (plist-get (gethash 'lispm-desktop-platinum-list-body faces) :background))
                 (current (plist-get (gethash 'lispm-desktop-platinum-row-current faces) :background))
                 (selection (gethash 'lispm-desktop-platinum-row-selected faces))
                 (selected (plist-get selection :background)))
            (should (equal current (lispm-ui-blend body (plist-get palette :accent) 0.25)))
            (let ((own-text (plist-get selection :foreground)))
              (ert-info ((format "%s/%s on %s (body %s)"
                                 theme lispm-desktop-look selected body))
                (if (eq own-text 'unspecified)
                    (dolist (entry foregrounds)
                      (ert-info ((format "Preserve %s, including contrast above 4.5:1"
                                         (car entry)))
                        (should (>= (+ 1e-9 (lispm-desktop-platinum--text-contrast
                                            (cdr entry) selected))
                                    (lispm-desktop-platinum--text-contrast (cdr entry) body)))))
                  ;; These white-list combinations have no distinct fill
                  ;; preserving their mix of light and dark foregrounds.
                  (should (equal own-text "#ffffff"))
                  (should (equal (lispm-ui-rgb body) '(1.0 1.0 1.0)))
                  (should (memq theme '(platinum win3 os2 phosphor)))
                  (should (memq lispm-desktop-look '(win3 os2)))
                  (should (>= (lispm-desktop-platinum--text-contrast own-text selected) 4.5))
                  (when (>= (lispm-desktop-platinum--text-contrast region "#ffffff") 4.5)
                    (should (equal selected region))))))
            ;; A deliberate edge distinguishes selection from the current
            ;; session's fill even when preserving dim text needs a pale fill.
            (should (plist-get selection :underline))
            (should (>= (lispm-desktop-platinum--text-contrast
                         (plist-get (plist-get selection :underline) :color) selected)
                        3))
            (when (and (eq theme 'dracula) (eq lispm-desktop-look 'platinum))
              (should-not (equal selected region)))
            ;; No inherited region foreground can leak into either path.
            (should (eq (plist-get selection :inherit) 'unspecified))
            (should (eq (plist-get selection :extend) t)))
          ;; Even without blending, copy only region's background.
          (cl-letf (((symbol-function 'lispm-ui-blend) #'ignore))
            (lispm-desktop-platinum-apply-faces))
          (let ((selection (gethash 'lispm-desktop-platinum-row-selected faces)))
            (should (equal (plist-get selection :background) region))
            (should (eq (plist-get selection :inherit) 'unspecified))
            (should (eq (plist-get selection :foreground) 'unspecified))
            (should (eq (plist-get selection :underline) 'unspecified))))))))
  (with-temp-buffer
    (lispm-desktop-sidebar-setup-buffer)
    (should (memq 'lispm-desktop-platinum-row-selected
                  (cdr (assq 'hl-line face-remapping-alist))))))

(ert-deftest lispm-desktop-test-sidebar-selection-preserves-strong-and-narrow-contrast ()
  "Preserve strong contrast and an exact-luminance solution between two texts."
  (let* ((body "#eeeeee")
         (accent "#7777cc")
         (region "#ceceff")
         (selected (lispm-desktop-platinum--selection-background
                    body accent region '("#000000" "#777777") "#cbcbe6")))
    (should selected)
    (should-not (equal (lispm-ui-rgb body) (lispm-ui-rgb selected)))
    (dolist (foreground '("#000000" "#777777"))
      (should (>= (+ 1e-9 (lispm-desktop-platinum--text-contrast foreground selected))
                  (lispm-desktop-platinum--text-contrast foreground body))))
    ;; A purple palette must not wander into the yellow RGB-gamut sample
    ;; that looked weaker than the current-session mark in Platinum.
    (pcase-let ((`(,red ,green ,blue) (lispm-ui-rgb selected)))
      (should (>= blue red))
      (should (>= blue green))))
  ;; Black and white text together pin the luminance exactly to BODY.
  ;; A different hue at that luminance is valid, even though a sparse RGB
  ;; search almost certainly misses it.  If display colour quantization
  ;; prevents an exact tint, BODY with the focus edge still preserves text;
  ;; the solver must not report that white foregrounds are required.
  (let* ((body "#808080")
         (selected (lispm-desktop-platinum--selection-background
                    body "#0000ff" "#3333aa" '("#000000" "#ffffff") "#6060a0")))
    (should selected)
    (dolist (foreground '("#000000" "#ffffff"))
      (should (>= (+ 1e-9 (lispm-desktop-platinum--text-contrast foreground selected))
                  (lispm-desktop-platinum--text-contrast foreground body))))))

(ert-deftest lispm-desktop-test-sidebar-selection-keeps-valid-theme-and-detects-no-fill ()
  "Keep a usable theme highlight, distinguish impossibility from missing colours."
  (should (equal (lispm-desktop-platinum--selection-background
                  "#cccccc" "#7777cc" "#eeeeff" '("#000000") "#b7b7cc")
                 "#eeeeff"))
  ;; Black on white already has the maximum possible contrast.  Only
  ;; white itself preserves it, and that cannot distinguish the row.
  (should-not (lispm-desktop-platinum--selection-background
               "#ffffff" "#000080" "#000080" '("#000000" "#777777") "#bfbfdf"))
  (should-not (lispm-desktop-platinum--selection-background
               "#000000" "#00ff00" "#006600" '("#ffffff") "#004000"))
  ;; Unresolved terminal colours keep the theme's background; they are
  ;; not evidence that every foreground may be replaced with white.
  (cl-letf (((symbol-function 'lispm-ui-rgb) #'ignore))
    (should (equal (lispm-desktop-platinum--selection-background
                    "unspecified-bg" "blue" "navy" '("unspecified-fg") nil)
                   "navy"))))

(ert-deftest lispm-desktop-test-looks-defined ()
  "Mac OS 9, Windows 3.2, Symbolics Genera, OS/2 2.0, phosphor and neon are
looks, each with its own theme."
  (dolist (look '(platinum win3 genera os2 phosphor neon))
    (should (assq look lispm-ui-looks))
    (should (lispm-ui-look-title look))
    (let ((theme (lispm-ui-look-get :theme look)))
      (should (file-readable-p (expand-file-name (format "themes/%s-theme.el" theme)
                                                 lispm-desktop-directory)))))
  (should (equal (lispm-ui-look-title 'win3) "Windows 3.2"))
  (should (equal (lispm-ui-look-title 'genera) "Symbolics Genera"))
  (should (eq (default-value 'lispm-desktop-look) 'platinum)))

(ert-deftest lispm-desktop-test-look-themes-name-their-colours ()
  "The win3 and os2 themes name what their looks draw: captions, borders
and menus in their systems' own colours."
  (let ((win3 (lispm-desktop-test--theme-palette 'win3))
        (os2 (lispm-desktop-test--theme-palette 'os2)))
    (should (equal (plist-get win3 :title) "#000080"))
    (should (equal (plist-get win3 :title-inactive) "#FFFFFF"))
    (should (equal (plist-get win3 :menu) "#FFFFFF"))
    (should (equal (plist-get win3 :chrome) "#C0C0C0"))
    (should (equal (plist-get os2 :title) "#408080"))
    (should (equal (plist-get os2 :border) "#FFFF80"))
    (should (equal (plist-get os2 :menu) "#CCCCCC"))))

(ert-deftest lispm-desktop-test-look-palette-derives-the-new-parts ()
  "A theme naming no caption, border or menu colours still gives every
look its parts: captions in the highlight, borders in the chrome, menus
on the document's ground."
  (let ((palette (lispm-desktop-test--dracula-palette)))
    (should (equal (plist-get palette :title) (plist-get palette :highlight)))
    (should (equal (plist-get palette :border) (plist-get palette :chrome)))
    (should (equal (plist-get palette :menu) (plist-get palette :content)))
    (should (plist-get palette :title-text))))

(ert-deftest lispm-desktop-test-look-draws-its-own-forms ()
  "The drawing functions draw the look chosen: a window's frame, the grow
box and a push button differ from look to look, at the same size."
  (let ((palette (lispm-desktop-test--theme-palette 'win3))
        (frames nil))
    (dolist (look '(platinum win3 os2))
      (let* ((lispm-desktop-look look)
             (frame (lispm-desktop-platinum-draw-window-frame palette 120 80 :active t))
             (grow (lispm-desktop-platinum-draw-grow-box palette 22)))
        (should (equal (dom-attr frame 'width) 120))
        (should (equal (dom-attr frame 'height) 80))
        (should (equal (dom-attr grow 'width) 16))
        (push (format "%S" frame) frames)))
    (should (= (length (delete-dups frames)) 3))
    ;; Windows 3.2's sizing border: black outline, grey band, black line.
    (let* ((lispm-desktop-look 'win3)
           (frame (lispm-desktop-platinum-draw-window-frame palette 120 80 :active t)))
      (should (equal (lispm-desktop-test--pixel frame 0 40) "#000000"))
      (should (equal (lispm-desktop-test--pixel frame 2 40) "#C0C0C0"))
      (should (equal (lispm-desktop-test--pixel frame 5 40) "#000000")))))

(ert-deftest lispm-desktop-test-look-title-layout ()
  "Windows 3.2 and OS/2 2.0 put a title bar's boxes at its very ends: the
system menu at the left, minimize and maximize at the right, the title
centred between them."
  (dolist (look '(win3 os2))
    (let* ((lispm-desktop-look look)
           (layout (lispm-ui-title-layout 300 100 '(on on on) '(3 . 3)))
           (button (if (eq look 'win3) 19 18)))
      (should (= (plist-get layout :start) button))
      (should (= (plist-get layout :end) (- 300 button button)))
      (should (= (plist-get layout :label-x)
                 (+ button (/ (- 300 button button button 100) 2))))
      ;; Clear of the corners the window system resizes from.
      (should (= (plist-get (lispm-ui-title-layout 300 100 '(on on on) '(12 . 12)) :start)
                 (+ 12 button))))))

(ert-deftest lispm-desktop-test-look-title-bar-keeps-the-boxes ()
  "Windows 3.2's caption keeps the boxes' targets, so pressing the
control-menu box, minimize or maximize acts as Platinum's boxes do."
  (let* ((lispm-desktop-look 'win3)
         (lispm-ui-current-palette (lispm-desktop-test--theme-palette 'win3))
         (bar (lispm-desktop-platinum-draw-title-bar 300 t nil "Notes" nil '(on on on)))
         (targets (delete-dups (delq nil (mapcar (lambda (i) (get-text-property i 'lispm-desktop-platinum-target bar))
                                                 (number-sequence 0 (1- (length bar))))))))
    (should (equal targets '(close collapse zoom)))
    (should (seq-some (lambda (i) (eq (get-text-property i 'keymap bar) lispm-desktop-platinum-title-map))
                      (number-sequence 0 (1- (length bar)))))))

(ert-deftest lispm-desktop-test-look-theme-follows ()
  "Switching looks switches to the new look's theme while the theme in use
is the old look's own, and keeps any other theme."
  (let ((lispm-desktop-theme 'platinum))
    (should (eq (lispm-desktop-look-theme-to-follow 'platinum 'win3) 'win3)))
  (let ((lispm-desktop-theme 'win3))
    (should (eq (lispm-desktop-look-theme-to-follow 'win3 'os2) 'os2)))
  (let ((lispm-desktop-theme 'dracula))
    (should-not (lispm-desktop-look-theme-to-follow 'platinum 'win3)))
  (let ((lispm-desktop-theme nil))
    (should (eq (lispm-desktop-look-theme-to-follow 'platinum 'os2) 'os2))))

(ert-deftest lispm-desktop-test-look-set-saves-and-draws ()
  "`lispm-desktop-set-look' saves the look and draws it, its theme
following, without the watcher drawing it a second time."
  (let ((lispm-desktop-look 'platinum)
        (lispm-desktop-theme 'platinum)
        (lispm-desktop--set-up t)
        (saved nil) (themes nil) (redrawn 0))
    (cl-letf (((symbol-function 'customize-save-variable)
               (lambda (variable value) (push (cons variable value) saved) (set variable value)))
              ((symbol-function 'lispm-desktop-set-theme) (lambda (theme) (push theme themes)))
              ((symbol-function 'lispm-desktop-look-redraw) (lambda () (cl-incf redrawn)))
              ((symbol-function 'run-at-time) (lambda (&rest _) (error "Drawn twice"))))
      (lispm-desktop-set-look 'win3)
      (should (equal saved '((lispm-desktop-look . win3))))
      (should (equal themes '(win3)))
      (setq lispm-desktop-theme 'dracula)
      (lispm-desktop-set-look 'os2)
      (should (equal themes '(win3)))
      (should (= redrawn 1))
      (should-error (lispm-desktop-set-look 'beos) :type 'user-error))))

(ert-deftest lispm-desktop-test-look-icons ()
  "A look's own icons take the place of Mac OS 9's; those it draws none
of stay Mac OS 9's."
  (let ((lispm-desktop-look 'os2))
    (should (string-match-p "/icons/os2/trash-32\\.svg\\'" (lispm-ui-icon-file "trash-32")))
    (should (string-match-p "/icons/os9/netscape\\.svg\\'" (lispm-ui-icon-file "netscape"))))
  (let ((lispm-desktop-look 'platinum))
    (should (string-match-p "/icons/os9/trash-32\\.svg\\'" (lispm-ui-icon-file "trash-32"))))
  (dolist (look '(win3 os2))
    (dolist (file (directory-files (expand-file-name (format "icons/%s" look) lispm-desktop-directory) t "\\.svg\\'"))
      (let ((lispm-desktop-look 'platinum))
        ;; The editor falls back to the icon shipped with Emacs itself.
        (if (equal (file-name-base file) "emacs")
            (should (eq (lispm-desktop--item-icon (alist-get 'editor lispm-desktop-items)) 'emacs))
          (should (file-exists-p (expand-file-name (concat "icons/os9/" (file-name-nondirectory file))
                                                   lispm-desktop-directory))))))))

(ert-deftest lispm-desktop-test-look-scroll-bars ()
  "Windows 3.2 and OS/2 2.0 put a scroll bar's arrows at its two ends, the
thumb on the track between; Windows' thumb is a square."
  (dolist (look '(win3 os2))
    (let* ((lispm-desktop-look look)
           (layout (lispm-ui-scroll-layout 200)))
      (should (= (plist-get layout :up) 0))
      (should (= (plist-get layout :down) (- 200 (plist-get layout :arrow))))
      (should (= (+ (plist-get layout :track) (plist-get layout :track-length)) (plist-get layout :down)))
      (pcase-let ((`(,top . ,length) (lispm-ui-scroll-thumb 200 1 101 1 1001)))
        (should (= top (plist-get layout :track)))
        (when (eq look 'win3) (should (= length lispm-ui-scroll-width))))
      (pcase-let ((`(,top . ,length) (lispm-ui-scroll-thumb 200 901 1001 1 1001)))
        (should (= (+ top length) (plist-get layout :down))))
      (should-not (lispm-ui-scroll-thumb 200 1 1001 1 1001))))
  (let ((lispm-desktop-look 'platinum))
    (should (= (plist-get (lispm-ui-scroll-layout 200) :track) 0))))

(ert-deftest lispm-desktop-test-look-alert-layout ()
  "Windows 3.2's message box puts the default button first and Cancel last,
centred along its bottom, under a caption."
  (let* ((lispm-desktop-look 'win3)
         (layout (lispm-ui-alert-layout
                  "Save changes?" nil '(("Don’t Save" discard nil) ("Cancel" cancel cancel)
                                        ("Save" save default))))
         (buttons (plist-get layout :buttons))
         (x (lambda (value) (nth 3 (seq-find (lambda (b) (eq (nth 1 b) value)) buttons)))))
    (should (= (plist-get layout :width) lispm-desktop-look-alert-width))
    (should (< (funcall x 'save) (funcall x 'discard) (funcall x 'cancel)))
    (should (equal (mapcar #'cadr buttons) '(discard cancel save)))
    (let* ((last (seq-find (lambda (b) (eq (nth 1 b) 'cancel)) buttons))
           (right (- (plist-get layout :width) (+ (nth 3 last) (nth 5 last)))))
      (should (<= (abs (- right (funcall x 'save))) 1)))))

(ert-deftest lispm-desktop-test-look-menus-and-alerts-draw ()
  "Every look draws a menu and an alert at the size laid out for it."
  (dolist (look '(platinum win3 genera os2 phosphor neon))
    (let* ((lispm-desktop-look look)
           (palette (lispm-desktop-test--theme-palette (lispm-ui-look-get :theme look)))
           (items (list (list :label "Open" :action #'ignore) 'separator (list :label "Quit")))
           (menu (lispm-ui-draw-menu palette items 120 0))
           (layout (lispm-ui-alert-layout "Quit?" nil '(("Cancel" cancel cancel) ("Quit" quit default))))
           (alert (lispm-ui-draw-alert palette 'caution "Quit?" nil
                                       '(("Cancel" cancel cancel) ("Quit" quit default)) nil nil)))
      (should (equal (dom-attr menu 'height) (cdr (lispm-ui-menu--rows items))))
      (should (equal (dom-attr alert 'height) (plist-get layout :height)))
      (should (equal (dom-attr alert 'width) (or (plist-get layout :width) lispm-ui-alert-width))))))

;;;; Families of looks

(ert-deftest lispm-desktop-test-look-families ()
  "Windows 3.2 and OS/2 2.0 are the PC family, phosphor and neon the
glowing one, Platinum of none; each family draws its looks by their
metrics."
  (should (eq (lispm-ui-look-family 'win3) 'pc))
  (should (eq (lispm-ui-look-family 'os2) 'pc))
  (should (eq (lispm-ui-look-family 'phosphor) 'glow))
  (should (eq (lispm-ui-look-family 'neon) 'glow))
  (should-not (lispm-ui-look-family 'platinum))
  (should-not (lispm-ui-look-family 'genera))
  (should (= (lispm-ui-look-metric :box-width 'win3) (1+ lispm-desktop-win3-button-width)))
  (should (= (lispm-ui-look-metric :box-width 'os2) lispm-desktop-os2-button-width))
  (should (eq (lispm-ui-look-metric :title-style 'neon) 'gradient))
  (should-not (lispm-ui-look-metric :box-width 'platinum))
  (let ((lispm-desktop-look 'os2))
    (should (eq (lispm-ui-look-family) 'pc))
    (should (= (lispm-ui-look-metric :alert-gap) 8))))

(ert-deftest lispm-desktop-test-look-own-method-before-family ()
  "A look's own method comes before its family's, whichever was defined
first, and reaches it, then the default, with `cl-call-next-method'; a
look of no family gets the default."
  (let ((lispm-ui-looks (append '((test-a :family test) (test-b :family test) (test-c))
                                lispm-ui-looks)))
    (dolist (family-first '(t nil))
      (let* ((name (make-symbol "lispm-desktop-test--drawn"))
             (family `(cl-defmethod ,name (&context (lispm-desktop-look (lispm-ui-look-family test)))
                        (cons 'family (cl-call-next-method))))
             (own `(cl-defmethod ,name (&context (lispm-desktop-look (eql test-a)))
                     (cons 'test-a (cl-call-next-method)))))
        (eval `(cl-defgeneric ,name () '(default)) t)
        (mapc (lambda (form) (eval form t)) (if family-first (list family own) (list own family)))
        (let ((lispm-desktop-look 'test-a))
          (should (equal (funcall name) '(test-a family default))))
        (let ((lispm-desktop-look 'test-b))
          (should (equal (funcall name) '(family default))))
        (let ((lispm-desktop-look 'test-c))
          (should (equal (funcall name) '(default))))))))

(ert-deftest lispm-desktop-test-look-family-draws-by-metrics ()
  "The PC family lays a message box's buttons out by each look's metrics:
Windows 3.2's ten pixels apart, OS/2 2.0's eight."
  (let ((buttons '(("Cancel" cancel cancel) ("Save" save default))))
    (dolist (look '(win3 os2))
      (pcase-let* ((lispm-desktop-look look)
                   (`(,save ,cancel) (seq-sort-by (lambda (b) (nth 3 b)) #'<
                                                  (plist-get (lispm-ui-alert-layout "Save?" nil buttons)
                                                             :buttons))))
        (should (= (- (nth 3 cancel) (+ (nth 3 save) (nth 5 save)))
                   (lispm-ui-look-metric :alert-gap)))))))

(ert-deftest lispm-desktop-test-browser-buttons-follow-the-look ()
  "The browser's buttons are the look's bevel buttons, its images kept
apart look by look; on Mac OS 9 they are Netscape's own, lighter than
Platinum's."
  (let ((lispm-ui-current-palette (lispm-desktop-test--theme-palette 'win3))
        (bevels nil))
    (dolist (look '(platinum win3 os2 neon))
      (let ((lispm-desktop-look look))
        (push (lispm-desktop-browser--bevel 40 30 nil) bevels)
        (unless (eq look 'platinum)
          (let ((svg (svg-create 40 30)))
            (lispm-ui-svg-bevel-button svg 0 0 lispm-ui-current-palette 40 30)
            (should (equal (car bevels) (with-temp-buffer (svg-print svg) (buffer-string))))))))
    (should (= (length (delete-dups bevels)) 4))
    (should (string-prefix-p "<rect width='40' height='30'" (car (last bevels))))
    (cl-flet ((image (look)
                (let ((lispm-desktop-look look))
                  (lispm-desktop-browser--image
                   '(test) (lambda () (lispm-desktop-browser--svg 4 4 (lispm-desktop-browser--bevel 4 4 nil)))))))
      (should-not (equal (image 'win3) (image 'os2)))
      (should (eq (image 'win3) (image 'win3))))))

;;;; The glowing looks

(ert-deftest lispm-desktop-test-glow-looks ()
  "Phosphor and neon are made of glass and bring desktop pictures of their
own; their themes name the parts the glowing looks add, and neon names
no yellow."
  (should (= (lispm-ui-look-get :glass 'phosphor) 4.0))
  (should (= (lispm-ui-look-get :glass 'neon) 1.9))
  (should-not (lispm-ui-look-get :glass 'platinum))
  (dolist (look '(phosphor neon))
    (should (file-readable-p (expand-file-name (lispm-ui-look-get :picture look)
                                               lispm-desktop-directory)))
    (let ((palette (lispm-desktop-test--theme-palette look)))
      (dolist (key '(:glow :hot :title-end :bar :bar-text :bar-line :track :pressed :danger))
        (should (plist-get palette key)))))
  (let ((neon (lispm-desktop-test--theme-palette 'neon)))
    (should (equal (plist-get neon :glow) "#00F0FF"))
    (should (equal (plist-get neon :title) "#FF2A6D"))
    (should-not (seq-some (lambda (value) (equal value "#FCEE0A"))
                          (seq-filter #'stringp neon)))))

(ert-deftest lispm-desktop-test-glow-colours-fall-back ()
  "A theme naming none of the glowing looks' own colours still draws them:
lines in the accent, marks in the highlight, the menu bar on the desktop."
  (let ((palette (lispm-desktop-test--dracula-palette)))
    (should (equal (lispm-desktop-glow-color palette :glow) (plist-get palette :accent)))
    (should (equal (lispm-desktop-glow-color palette :hot) (plist-get palette :highlight)))
    (should (equal (lispm-desktop-glow-color palette :bar) (plist-get palette :desktop)))
    (should (equal (lispm-desktop-glow-color palette :danger) (plist-get palette :highlight)))))

(ert-deftest lispm-desktop-test-glow-title-layout ()
  "Phosphor centres a title between the close box and the zoom and collapse
boxes; neon puts it after the close box.  The boxes keep their targets."
  (let ((lispm-desktop-look 'phosphor)
        (b lispm-desktop-glow-box-width))
    (let ((layout (lispm-ui-title-layout 300 100 '(on on on) '(0 . 0))))
      (should (= (plist-get layout :start) b))
      (should (= (plist-get layout :end) (- 300 b b)))
      (should (= (plist-get layout :label-x) (+ b (/ (- 300 b b b 100) 2)))))
    (let ((lispm-desktop-look 'neon))
      (should (= (plist-get (lispm-ui-title-layout 300 100 '(on on on) '(0 . 0)) :label-x)
                 (+ b 6))))
    (dolist (look '(phosphor neon))
      (let* ((lispm-desktop-look look)
             (lispm-ui-current-palette (lispm-desktop-test--theme-palette look))
             (bar (lispm-desktop-platinum-draw-title-bar 300 t nil "Notes" nil '(on on on)))
             (targets (delete-dups (delq nil (mapcar (lambda (i) (get-text-property i 'lispm-desktop-platinum-target bar))
                                                     (number-sequence 0 (1- (length bar))))))))
        (should (equal targets '(close zoom collapse)))))))

(ert-deftest lispm-desktop-test-glow-frame-is-glass ()
  "A glowing window's frame is black, which glass makes clear, round the
line it draws about the window, at the size laid out for it."
  (dolist (look '(phosphor neon))
    (let* ((lispm-desktop-look look)
           (palette (lispm-desktop-test--theme-palette look))
           (frame (lispm-desktop-platinum-draw-window-frame palette 120 80 :active t))
           (grow (lispm-desktop-platinum-draw-grow-box palette 22)))
      (should (equal (lispm-desktop-test--size frame) '(120 . 80)))
      (should (equal (lispm-desktop-test--pixel frame 2 40) "#000000"))
      (should (equal (lispm-desktop-test--pixel frame 60 40) "#000000"))
      (should (equal (dom-attr grow 'width) 16)))))

(ert-deftest lispm-desktop-test-glow-scroll-bars ()
  "A glowing scroll bar puts its arrows at its two ends and sizes its thumb
by the part of the buffer shown, twenty pixels at least."
  (dolist (look '(phosphor neon))
    (let* ((lispm-desktop-look look)
           (layout (lispm-ui-scroll-layout 200)))
      (should (= (plist-get layout :up) 0))
      (should (= (plist-get layout :down) (- 200 (plist-get layout :arrow))))
      (pcase-let ((`(,top . ,length) (lispm-ui-scroll-thumb 200 1 501 1 1001)))
        (should (= top (plist-get layout :track)))
        (should (= length (/ (plist-get layout :track-length) 2))))
      (should (= (cdr (lispm-ui-scroll-thumb 200 1 2 1 100001)) 20))
      (should-not (lispm-ui-scroll-thumb 200 1 1001 1 1001)))))

(ert-deftest lispm-desktop-test-glass-chooses-frames ()
  "Glass covers frames floating over the desktop, never the screen nor an
outline; it follows the look and `lispm-desktop-glass'.  A frame's
record is found from the address Emacs prints."
  (let ((frame (selected-frame)))
    (should (natnump (lispm-desktop-glass-address frame)))
    (should (string-match-p (format "%x>\\'" (lispm-desktop-glass-address frame)) (format "%S" frame)))
    (should-not (lispm-desktop-glass-frame-p frame))
    (cl-letf (((symbol-function 'frame-parent) (lambda (&optional _) 'screen)))
      (should (lispm-desktop-glass-frame-p frame))
      (cl-letf* ((parameter (symbol-function 'frame-parameter))
                 ((symbol-function 'frame-parameter)
                  (lambda (f p) (if (eq p 'lispm-desktop-platinum-outline) t (funcall parameter f p)))))
        (should-not (lispm-desktop-glass-frame-p frame)))))
  (let ((lispm-desktop-look 'neon) (lispm-desktop-glass t))
    (should (= (lispm-desktop-glass-gain) 1.9))
    (let ((lispm-desktop-glass nil))
      (should-not (lispm-desktop-glass-gain))))
  (let ((lispm-desktop-look 'win3) (lispm-desktop-glass t))
    (should-not (lispm-desktop-glass-gain)))
  ;; Without macOS's module there is nothing to do, and nothing fails.
  (cl-letf (((symbol-function 'lispm-desktop-glass--module-p) #'ignore))
    (should-not (lispm-desktop-glass-update))))

(ert-deftest lispm-desktop-test-look-picture ()
  "A look's own picture fills the desktop while the user chose none; the
user's own, as they placed it, comes first."
  (let ((lispm-desktop-picture nil)
        (lispm-desktop-picture-position 'tile))
    (let ((lispm-desktop-look 'neon))
      (pcase-let ((`(,file . ,position) (lispm-desktop--picture-in-use)))
        (should (string-suffix-p "pictures/neon.jpg" file))
        (should (eq position 'fill))))
    (let ((lispm-desktop-look 'platinum))
      (should-not (lispm-desktop--picture-in-use)))
    (let ((lispm-desktop-look 'genera)
          (lispm-desktop-picture ""))
      (should-not (lispm-desktop--picture-in-use))
      (should (string-search "Dynamic Lisp Listener 1"
                             (lispm-desktop--background 1024 768 ""))))
    (let ((lispm-desktop-look 'neon)
          (lispm-desktop-picture (expand-file-name "pictures/phosphor.jpg" lispm-desktop-directory)))
      (should (equal (lispm-desktop--picture-in-use)
                     (cons (expand-file-name "pictures/phosphor.jpg" lispm-desktop-directory) 'tile))))))

(ert-deftest lispm-desktop-test-theme-syncs-look ()
  "Setting a theme switches the system look with it (`win3' for Windows 3.2,
`genera' for Symbolics Genera, `platinum' for Dracula and Platinum), and the
Appearance menu and panel list Dracula, Platinum, Windows 3.2 and Genera."
  (let ((lispm-desktop-look 'platinum)
        (lispm-desktop-theme 'platinum)
        (lispm-desktop--set-up t)
        (saved nil)
        (hooks 0))
    (cl-letf (((symbol-function 'customize-save-variable)
               (lambda (variable value) (push (cons variable value) saved) (set variable value)))
              ((symbol-function 'lispm-desktop-load-theme) #'ignore))
      (let ((lispm-desktop-look-changed-hook (list (lambda () (cl-incf hooks)))))
        (lispm-desktop-set-theme 'win3)
        (should (eq lispm-desktop-look 'win3))
        (should (eq lispm-desktop-theme 'win3))
        (should (= hooks 1))
        (lispm-desktop-set-theme 'genera)
        (should (eq lispm-desktop-look 'genera))
        (should (eq lispm-desktop-theme 'genera))
        (should (= hooks 2))
        (lispm-desktop-set-theme 'dracula)
        (should (eq lispm-desktop-look 'platinum))
        (should (eq lispm-desktop-theme 'dracula))
        (should (= hooks 3))
        (lispm-desktop-set-theme 'platinum)
        (should (eq lispm-desktop-look 'platinum))
        (should (eq lispm-desktop-theme 'platinum))
        (should (= hooks 3))))
    (let ((labels (delq nil (mapcar (lambda (item) (and (listp item) (plist-get item :label)))
                                    (lispm-desktop-strip--appearance-items)))))
      (should (equal labels '("Dracula" "Platinum" "Windows 3.2" "Genera" "Open Appearance…"))))))

(provide 'lispm-desktop-test-themes-and-families)
;;; lispm-desktop-test-themes-and-families.el ends here
