;;; lispm-desktop-editor-scenarios.el --- Editor and Console checks  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Run the real workspace, document preview and Console commands with
;; synthetic documents.  No installed applications or external renderers.

;;; Code:

(require 'ert)
(require 'lispm-desktop-visual)
(require 'lispm-desktop-automation-input)
(require 'lispm-desktop-console)
(require 'lispm-desktop-preview)
(require 'lispm-desktop-workspace)

(defun lispm-desktop-visual--pane (window)
  "Return WINDOW's inside rectangle in logical frame pixels."
  (pcase-let ((`(,left ,top ,right ,bottom) (window-inside-pixel-edges window)))
    (list left top (- right left) (- bottom top))))

(defun lispm-desktop-visual--document (name text)
  "Create an unsaved editor document with NAME and TEXT."
  (with-current-buffer (generate-new-buffer name)
    (setq-local mode-line-format nil cursor-type nil)
    (insert text)
    (goto-char (point-min))
    (current-buffer)))

(ert-deftest lispm-desktop-visual-workspaces ()
  "Restore a split editor and preserve the sidebar across workspace changes."
  :tags '(lispm-visual)
  (let ((lispm-desktop-workspace--registry nil)
        (lispm-desktop-workspace--active nil)
        (lispm-desktop-workspace--next-id 0)
        (lispm-desktop-workspace-after-switch-functions nil)
        (predicate (frame-parameter nil 'buffer-predicate))
        (source (lispm-desktop-visual--document "Geometry" "(defun area (w h)\n  (* w h))\n"))
        (tests (lispm-desktop-visual--document "Examples" "(area 6 7)\n;; 42\n"))
        (notes (lispm-desktop-visual--document "Notebook" "Review notes\n\nCheck units\n"))
        (files (lispm-desktop-visual--document " *Files*" "Geometry\nExamples\nNotebook\n")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (lispm-desktop-workspace-show-alone-in-main source)
          (let* ((home (lispm-desktop-workspace-current-name))
                 (side (display-buffer-in-side-window
                        files '((side . left) (window-width . 18) (dedicated . t))))
                 (sidebar (lispm-desktop-visual--pane side))
                 (one (lispm-desktop-visual-step "source" :see "defun area")))
            (lispm-desktop-automation-key "C-x 3")
            (lispm-desktop-automation-key "C-x o")
            (should-not (eq side (selected-window)))
            (switch-to-buffer tests)
            (let ((split (lispm-desktop-visual-step "split" :see "(area 6 7)" :changed one)))
              (should (= 2 (length (lispm-desktop-platinum-main-windows))))
              (select-window side)
              (should (lispm-desktop-workspace-activate "Notes"))
              (lispm-desktop-workspace-show-alone-in-main notes)
              (should-not (lispm-desktop-workspace-buffer-p source))
              (let ((other (lispm-desktop-visual-step "notes" :see "Review notes" :changed split)))
                (lispm-desktop-visual-compare split other :region sidebar)
                (lispm-desktop-automation-key "C-e")
                (lispm-desktop-visual-step "annotated" :type " (done)" :see "(done)" :changed other)
                (should-not (lispm-desktop-workspace-activate home))
                (should (get-buffer-window source))
                (should (get-buffer-window tests))
                (should (eq side (get-buffer-window files)))
                (lispm-desktop-visual-step "restored" :same split)
                (should-not (lispm-desktop-workspace-activate "Notes"))
                (lispm-desktop-visual-wait-for-text "Review notes (done)")
                (should (lispm-desktop-workspace-close))
                (should (equal (list home) (lispm-desktop-workspace-names)))
                (lispm-desktop-visual-step "closed" :same split)))))
      (set-frame-parameter nil 'buffer-predicate predicate)
      (mapc #'kill-buffer (list source tests notes files)))))

(defun lispm-desktop-visual--preview (file mode text kind edit)
  "Open FILE with MODE and TEXT, verify KIND, run EDIT and close the preview."
  (let ((create-lockfiles nil))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (funcall mode)
        (setq-local mode-line-format nil cursor-type nil)
        ;; Drop the synthetic file association even when an assertion fails.
        (let ((buffer-file-name (expand-file-name file "~/")))
          (insert text)
          (set-buffer-modified-p nil)
          (should (eq kind (lispm-desktop-preview-buffer-kind (current-buffer))))
          (let ((source (selected-window))
                (before (lispm-desktop-visual-capture "source")))
            (lispm-desktop-preview-toggle)
            (should (eq source (selected-window)))
            (let ((preview (get-buffer-window lispm-desktop-preview--preview-buffer)))
              (should (and preview (lispm-desktop-preview-window-p preview)))
              (with-current-buffer (window-buffer preview)
                (should (derived-mode-p 'lispm-desktop-preview-mode))
                (setq-local mode-line-format nil))
              (funcall edit preview (lispm-desktop-visual-step "split" :changed before))
              (select-window preview)
              (lispm-desktop-automation-key "q")
              (should-not (window-live-p preview))
              (should (eq source (selected-window)))
              (set-buffer (window-buffer source))
              (should lispm-desktop-preview--user-closed)
              (lispm-desktop-visual-step "closed" :changed before))))))))

(ert-deftest lispm-desktop-visual-markdown-preview ()
  "Render a heading, list and fenced code.  Edits must reach the right pane."
  :tags '(lispm-visual)
  (lispm-desktop-visual--preview
   "Plan.md" #'text-mode
   "# Travel plan\n\n- Outbound\n- Return\n\n```lisp\n(+ 3 4)\n```\n\nDay "
   'markdown
   (lambda (preview split)
     (with-current-buffer (window-buffer preview)
       (should (string-prefix-p "Travel plan" (buffer-string)))
       (should (string-search "[lisp]" (buffer-string)))
       (should (string-search "• Return" (buffer-string))))
     (lispm-desktop-automation-type "two")
     (lispm-desktop-preview-refresh)
     (should (memq preview (mapcar #'posn-window
                                   (lispm-desktop-automation-text-positions "Day two"))))
     (let ((updated (lispm-desktop-visual-step
                     "updated" :changed split :region (lispm-desktop-visual--pane preview))))
       (with-selected-window preview
         (lispm-desktop-visual-step "refresh" :key "g" :same updated))))))

(ert-deftest lispm-desktop-visual-svg-preview ()
  "Repaint a local SVG after editing its color without resizing its pane."
  :tags '(lispm-visual)
  (lispm-desktop-visual--preview
   "Shape.svg" #'sgml-mode
   (concat "<svg xmlns=\"http://www.w3.org/2000/svg\"\n width=\"160\" height=\"120\">\n"
           "<circle cx=\"80\" cy=\"60\" r=\"50\"\n fill=\"#126490\"/>\n</svg>\n")
   'svg-source
   (lambda (preview split)
     (let ((area (lispm-desktop-visual--pane preview)))
       (with-current-buffer (window-buffer preview)
         (should (eq 'image (car-safe (get-text-property (point-min) 'display)))))
       (goto-char (point-min))
       (search-forward "126490")
       (replace-match "bd451c")
       (lispm-desktop-preview-refresh)
       (should (equal area (lispm-desktop-visual--pane preview)))
       (lispm-desktop-visual-step "recolored" :changed split :region area :min 32)))))

(defun lispm-desktop-visual--event (id level text)
  "Make a Console event with fixed local time, ID, LEVEL and TEXT."
  (lispm-desktop-console--make-event
   :id id :time (encode-time id 0 9 3 4 2026)
   :source "Demo" :severity level :message text))

(ert-deftest lispm-desktop-visual-console ()
  "Filter real Console rows by severity, restore all rows and refresh."
  :tags '(lispm-visual)
  (let* ((events (list (lispm-desktop-visual--event 3 'error "Build failed")
                       (lispm-desktop-visual--event 2 'warning "Space low")
                       (lispm-desktop-visual--event 1 'note "File saved")))
         (lispm-desktop-console--events events)
         (lispm-desktop-console--dirty nil)
         (lispm-desktop-console--timer nil)
         (lispm-desktop-console-buffer-name " *Visual Console*")
         (old-events (lispm-ui-signal-get lispm-desktop-console-events-signal))
         (old-filter (lispm-ui-signal-get lispm-desktop-console-filter-signal))
         buffer)
    (unwind-protect
        (save-window-excursion
          (setq buffer (lispm-desktop-console--buffer))
          (switch-to-buffer buffer)
          (setq-local mode-line-format nil cursor-type nil)
          (should (= 3 (length tabulated-list-entries)))
          (let ((all (lispm-desktop-visual-capture "all")))
            (lispm-desktop-visual-expect-coverage 'severity '(error warning note))
            (cl-mapc
             (lambda (event key)
               (let ((level (lispm-desktop-console-event-severity event)))
                 (lispm-desktop-visual-step
                  (symbol-name level) :key key :changed all
                  :see (lispm-desktop-console-event-message event))
                 (should (equal (list event) (mapcar #'car tabulated-list-entries)))
                 (lispm-desktop-visual-cover 'severity level)))
             events '("e" "w" "n"))
            (lispm-desktop-visual-step "restored" :key "a" :same all)
            (lispm-desktop-visual-step "refresh" :key "g" :same all)))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (lispm-ui-signal-set lispm-desktop-console-events-signal old-events)
      (lispm-ui-signal-set lispm-desktop-console-filter-signal old-filter))))

(provide 'lispm-desktop-editor-scenarios)
;;; lispm-desktop-editor-scenarios.el ends here
