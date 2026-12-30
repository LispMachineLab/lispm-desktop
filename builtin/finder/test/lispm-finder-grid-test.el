;;; lispm-finder-grid-test.el --- Grid identity and context actions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Exercise the actual keymaps and renderer in a live window, isolating
;; the popup and filesystem effects from the user's profile.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'lispm-finder)

(declare-function lispm-finder-test--grid "lispm-finder-test" (tty check))
(declare-function lispm-finder-test--line "lispm-finder-test" (name &optional label))

(defun lispm-finder-grid-test--click (name &optional label button)
  "Return a click of BUTTON on NAME's icon or LABEL."
  (list (or button 'down-mouse-1)
        (list (selected-window) (lispm-finder--item-position name label) '(4 . 4) 0)))

(ert-deftest lispm-finder-grid-pointer-keeps-hit-and-scroll ()
  "Clicking an icon or label and deselecting must not move any item."
  (lispm-finder-test--grid
   nil
   (lambda (_resize)
     (let* ((start (lispm-finder-test--line "Note-057.txt"))
           (tick (buffer-chars-modified-tick))
           (lispm-finder-drag-function nil)
           (lispm-finder-drag-to-trash-function nil)
            (opened nil)
            (lispm-finder-open-file-function (lambda (path) (setq opened path))))
       (goto-char start)
       (set-window-start nil start)
       (dolist (label '(nil t))
         (let ((hit (lispm-finder-grid-test--click "Note-066.txt" label)))
           (lispm-finder-mouse-select hit)
           (should (equal (lispm-finder--item-at hit) "Note-066.txt"))
           (should (= (window-start) start))
           (should (= (point) start))
           (should (= (buffer-chars-modified-tick) tick))
           (lispm-finder-deselect)
           (should (= (window-start) start))
           (should (= (point) start))))
       (lispm-finder-mouse-select (lispm-finder-grid-test--click "Note-066.txt"))
       (lispm-finder-mouse-open
        (lispm-finder-grid-test--click "Note-066.txt" nil 'double-mouse-1))
       (should (equal (file-name-nondirectory opened) "Note-066.txt"))))))

(ert-deftest lispm-finder-grid-only-paints-the-selection-difference ()
  "Range changes repaint affected entries, leaving every other cell intact."
  (lispm-finder-test--grid
   nil
   (lambda (_resize)
     (let ((lispm-finder--pointer-selection-p t) painted)
       (cl-letf* ((paint (symbol-function 'lispm-finder--paint-cell))
                  ((symbol-function 'lispm-finder--paint-cell)
                   (lambda (name on)
                     (push (cons name on) painted)
                     (funcall paint name on))))
         (lispm-finder--select "Note-003.txt")
         (lispm-finder--extend-to "Note-005.txt")
         (lispm-finder--toggle "Note-004.txt")
         (should (equal (reverse painted)
                        '(("Note-003.txt" . t) ("Note-004.txt" . t)
                          ("Note-005.txt" . t) ("Note-004.txt"))))
         (should (equal (lispm-finder--selection-names)
                        '("Note-003.txt" "Note-005.txt")))
         (should (eq (get-text-property (lispm-finder--item-position "Note-005.txt" t)
                                        'face)
                     'lispm-finder-label-selected)))))))

(ert-deftest lispm-finder-grid-label-retains-identifying-tail ()
  "Keep a numeric suffix and extension within a measured width."
  (cl-letf (((symbol-function 'lispm-ui-text-width)
             (lambda (string &optional _face) (string-width string))))
    (dolist (name '("Very-long-document-for-review-001.txt" "超长的中文文件名-002.txt"))
      (let ((fit (lispm-finder--middle-fit name 12 'lispm-finder-label)))
        (should (<= (string-width fit) 12))
        (should (string-suffix-p (substring name -7) fit))
        (should (string-prefix-p (substring name 0 1) fit))))
    (should (equal (lispm-finder--middle-fit "Note-069.txt" 12 nil) "Note-069.txt"))))

(ert-deftest lispm-finder-grid-margin-leaves-a-gap ()
  "The icon's margin is clickable while the space to the next icon is blank."
  (lispm-finder-test--grid
   nil
   (lambda (_resize)
     (let* ((name "Note-002.txt")
            (icon (lispm-finder--item-position name)))
       (dolist (delta '(-1 1))
         (should (equal (get-text-property (+ icon delta) 'lispm-finder-nearby) name)))
       (should-not (get-text-property (+ 2 icon) 'lispm-finder-nearby))
       (should-not (get-text-property (+ 2 icon) 'lispm-finder-item))))))

(ert-deftest lispm-finder-grid-retarget-does-not-run-stale-action ()
  "A second right press in the grid dispatches only the new item."
  (lispm-finder-test--grid
   nil
   (lambda (_resize)
     (let ((first (lispm-finder-grid-test--click "Note-003.txt" nil 'down-mouse-3))
           (second (lispm-finder-grid-test--click "Note-006.txt" t 'down-mouse-3))
           (lispm-finder-menu-augment-function nil)
           (lispm-finder-frame-xy-function (lambda (_) '(12 . 12)))
           menus opened)
       (cl-letf (((symbol-function 'lispm-ui-popup-available-p) (lambda () t))
                 ((symbol-function 'lispm-ui-menu-choose)
                  (lambda (items &rest _)
                    (push lispm-finder--selected menus)
                    (if (cdr menus) (car items)
                      (funcall lispm-ui-menu-outside-context-function second)
                      nil)))
                 ((symbol-function 'lispm-finder--edit) (lambda (file) (push file opened))))
         (lispm-finder-context-menu first)
         (should (equal menus '("Note-006.txt" "Note-003.txt")))
         (should (equal (mapcar #'file-name-nondirectory opened) '("Note-006.txt"))))))))

(ert-deftest lispm-finder-grid-cancel-action-after-selection-change ()
  "Changing selection while the menu is open invalidates its action."
  (lispm-finder-test--grid
   nil
   (lambda (_resize)
     (lispm-finder--select "Note-002.txt")
     (cl-letf (((symbol-function 'lispm-ui-popup-available-p) (lambda () t))
               ((symbol-function 'lispm-ui-menu-choose)
                (lambda (items &rest _)
                  (lispm-finder--select "Note-003.txt")
                  (car items)))
               ((symbol-function 'lispm-ui-menu-run)
                (lambda (&rest _) (ert-fail "Stale menu invoked"))))
       (should-error (lispm-finder--menu '(0 . 0)) :type 'user-error)))))

(ert-deftest lispm-finder-grid-group-actions-and-literal-paths ()
  "Copy and Trash cover exactly the selected items, including literal tilde."
  (let* ((dir (file-name-as-directory (make-temp-file "finder-group-" t)))
         (kill-ring nil)
         (interprogram-cut-function nil)
         (select-enable-clipboard nil)
         (lispm-finder-trash-changed-function nil)
         (lispm-finder-render-function #'ignore)
         (lispm-finder-menu-augment-function nil)
         (names '("a" "~" "~nobody"))
         (paths (mapcar (lambda (name) (concat dir name)) names))
         trashed)
    (unwind-protect
        (with-temp-buffer
          (lispm-finder-mode)
          (dolist (path paths) (with-temp-file path (insert "test")))
          (lispm-finder--go dir)
          (lispm-finder--select "~")
          (lispm-finder--copy-paths)
          (should (equal (car kill-ring) (concat dir "~")))
          (lispm-finder--select-items "~" names)
          (should-error (lispm-finder-open) :type 'user-error)
          (should-error (lispm-finder-open-external) :type 'user-error)
          (let ((items (lispm-finder--menu-items names)))
            (dolist (command '(lispm-finder-open lispm-finder-open-external
                               lispm-finder-rename lispm-finder--copy-paths
                               lispm-finder-move-to-trash))
              (let ((item (seq-find (lambda (entry)
                                      (and (listp entry)
                                           (eq command (plist-get entry :action))))
                                    items)))
                (should item)
                (should (eq (plist-get item :enabled)
                            (and (memq command '(lispm-finder--copy-paths
                                                 lispm-finder-move-to-trash))
                                 t))))))
          (lispm-finder--copy-paths)
          (should (equal (car kill-ring) (string-join paths "\n")))
          (cl-letf (((symbol-function 'move-file-to-trash)
                     (lambda (file &rest _) (push file trashed))))
            (lispm-finder-move-to-trash))
          (should (equal (reverse trashed) paths)))
      (delete-directory dir t))))

(ert-deftest lispm-finder-grid-context-key-is-a-command ()
  "The application menu key and Shift-F10 both invoke the Finder menu."
  (dolist (key '("<menu>" "S-<f10>"))
    (let ((binding (keymap-lookup lispm-finder-mode-map key)))
      (should (eq binding #'lispm-finder--keyboard-menu))
      (should (commandp binding)))))

(ert-deftest lispm-finder-grid-fallback-rechecks-menu-target ()
  "The minibuffer menu must validate the original target before dispatch."
  (lispm-finder-test--grid
   t
   (lambda (_resize)
     (let ((lispm-finder-menu-augment-function nil)
           (lispm-finder-trash-changed-function nil) moved)
       (lispm-finder--select "Note-002.txt")
       (cl-letf (((symbol-function 'lispm-ui-popup-available-p) (lambda () nil))
                 ((symbol-function 'move-file-to-trash)
                  (lambda (path &rest _) (push (file-name-nondirectory path) moved)))
                 ((symbol-function 'completing-read)
                  (lambda (_prompt &rest _)
                    (lispm-finder--select "Note-003.txt")
                    (lispm-finder-trash-label))))
         (should-error (lispm-finder--menu '(0 . 0)) :type 'user-error)
         (should-not moved)
         (lispm-finder--menu '(0 . 0))
         (should (equal moved '("Note-003.txt"))))))))

(ert-deftest lispm-finder-grid-keyboard-reveals-unchanged-match ()
  "Keyboard input reveals the selected item even after scrolling away."
  (dolist (tty '(nil t))
    (lispm-finder-test--grid
     tty
     (lambda (_resize)
       (lispm-finder--select "Note-001.txt")
       (dolist (command '(lispm-finder-select-left lispm-finder-type-select))
         (let ((start (lispm-finder-test--line "Note-099.txt"))
               (last-command-event ?n))
           (set-window-point nil start)
           (set-window-start nil start)
           (funcall command)
           (should (equal lispm-finder--selected "Note-001.txt"))
           (should (= (window-point)
                      (lispm-finder--item-position "Note-001.txt")))))))))

(provide 'lispm-finder-grid-test)
;;; lispm-finder-grid-test.el ends here
