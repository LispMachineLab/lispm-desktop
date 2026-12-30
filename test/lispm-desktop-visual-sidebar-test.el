;;; lispm-desktop-visual-sidebar-test.el --- Caption and sidebar legibility  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Use measured title slots and synthetic font widths, without a display.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'lispm-desktop-agent-list)
(require 'lispm-desktop-term)
(require 'lispm-desktop-win3)
(require 'lispm-desktop-genera)

(defconst lispm-desktop-visual-sidebar-test--states
  '(("approval" :state blocked :kind permission)
    ("sign-in" :state blocked :kind auth)
    ("question" :state blocked :kind question)
    ("failed" :state error))
  "Expected compact labels paired with synthetic terminal records.")

(defun lispm-desktop-visual-sidebar-test--caption (width active modified status)
  "Return the caption at WIDTH given ACTIVE, MODIFIED and STATUS.
Intercept the final label before the SVG cache, checking the control bounds."
  (let (label)
    (cl-letf (((symbol-function 'string-pixel-width)
               (lambda (text) (* 7 (string-width text))))
              ((symbol-function 'lispm-desktop-platinum--box) #'ignore)
              ((symbol-function 'lispm-desktop-platinum--title-part)
               (lambda (room &rest opts)
                 (when-let* ((text (plist-get opts :label)))
                   (let ((x (plist-get opts :label-x)))
                     (should (<= 0 x (+ x (string-pixel-width text)) room))
                     (setq label text)))
                 " "))
              ((symbol-function 'lispm-ui-look-image)
               (lambda (_key draw) (funcall draw)))
              ((symbol-function 'lispm-desktop-pc-draw-caption-button) #'ignore)
              ((symbol-function 'lispm-desktop-pc-draw-system-box) #'ignore)
              ((symbol-function 'lispm-desktop-genera-draw-caption)
               (lambda (_palette room _active text x)
                 (should (<= 0 x (+ x (string-pixel-width text)) room))
                 (setq label text)))
              ((symbol-function 'lispm-desktop-pc-draw-caption)
               (lambda (_palette room _active text x)
                 (when text
                   (should (<= 0 x (+ x (string-pixel-width text)) room))
                   (setq label text)))))
      (lispm-desktop-platinum-draw-title-bar
       width active "λ" (make-string 80 ?名) modified '(on on on) nil status))
    label))

(ert-deftest lispm-desktop-visual-sidebar-caption-keeps-program-state ()
  "Long titles yield space to the terminal state before the boxes."
  (pcase-dolist (`(,word . ,record) lispm-desktop-visual-sidebar-test--states)
    (let* ((status (lispm-desktop-term-status-label record))
           (text (lispm-desktop-platinum-text-title-bar
                  40 t "λ" (make-string 80 ?名) nil '(on on on) nil status)))
      (should (= (string-width text) 40))
      (should (string-search word text))
      (should (string-search "[↕][─]" text))
      (dolist (lispm-desktop-look '(platinum win3 genera))
        (dolist (width '(280 335 480))
          (let ((label (lispm-desktop-visual-sidebar-test--caption width t nil status)))
            (should (string-search word label))
            (should (string-search "名" label))))))))

(ert-deftest lispm-desktop-visual-sidebar-modified-survives-focus-loss ()
  "A passive mark distinguishes inactive modified files, even with long names."
  (dolist (lispm-desktop-look '(platinum win3 genera))
    (let ((mark (if (eq lispm-desktop-look 'platinum) "•" "*")))
      (should (string-search mark (lispm-desktop-visual-sidebar-test--caption 280 nil t nil)))
      (should-not (string-search mark (lispm-desktop-visual-sidebar-test--caption 280 nil nil nil)))))
  (let* ((text (lispm-desktop-platinum-text-title-bar
                40 nil nil (make-string 80 ?x) t '(on on on)))
         (dot (string-search "•" text)))
    (should dot)
    (should-not (get-text-property dot 'lispm-desktop-platinum-target text))))

(ert-deftest lispm-desktop-visual-sidebar-tiny-label-never-crosses-controls ()
  "Even when there is no room for a status, the label respects its slot."
  (let ((status (lispm-desktop-term-status-label '(:state blocked :kind auth))))
    (dotimes (width 24)
      (let ((label (lispm-desktop-platinum-title-label "超长标题" " •" status width)))
        (should (<= (string-width label) width))))))

(defun lispm-desktop-visual-sidebar-test--pixels (text)
  "Measure TEXT in pixels with synthetic glyphs and real display spaces."
  (cl-loop for i below (length text)
           for spec = (get-text-property i 'display text)
           sum (pcase spec
                 (`(space :width (,width)) width)
                 (_ (pcase (aref text i)
                      (?▸ 18) (?■ 16) (?A 11) (_ (* 7 (char-width (aref text i)))))))))

(ert-deftest lispm-desktop-visual-sidebar-stable-text-columns ()
  "Keep three name columns aligned across widths, icons and disclosures."
  (dolist (width '(240 280 360))
    (with-temp-buffer
      (let (heading positions)
        (cl-letf (((symbol-function 'string-pixel-width)
                   #'lispm-desktop-visual-sidebar-test--pixels)
                  ((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () width))
                  ((symbol-function 'lispm-desktop-platinum-columns)
                   (lambda (_name _meta _width _right x) (setq heading x) "\n"))
                  ((symbol-function 'lispm-desktop-platinum-folder-icon) (lambda (_) "■"))
                  ((symbol-function 'lispm-ui-triangle) (lambda (_) "▸")))
          (lispm-desktop-sidebar-insert-columns
           "Name" "Modified" (lispm-desktop-agent-list--status-samples))
          (lispm-desktop-sidebar-insert-group t "Project" "3h" #'ignore "Fold")
          (lispm-desktop-sidebar-insert-entry "A" "Parent" "2h" #'ignore "Open" nil 1 "▸")
          (lispm-desktop-sidebar-insert-entry "B" "Child" "1h" #'ignore "Open" nil 2)
          (lispm-desktop-sidebar-insert-entry "B" "Leaf" "1h" #'ignore "Open" nil 1)
          (goto-char (point-min))
          (setq positions
                (mapcar (lambda (name)
                          (search-forward name)
                          (string-pixel-width (buffer-substring (line-beginning-position)
                                                               (match-beginning 0))))
                        '("Project" "Parent" "Child" "Leaf"))))
        (pcase-let ((`(,group ,parent ,child ,leaf) positions))
          (should (= heading group))
          (should (< group parent child))
          (should (= parent leaf)))))))

(ert-deftest lispm-desktop-visual-sidebar-status-column-and-help ()
  "Compact metadata keeps the action and exposes its full meaning on hover."
  (cl-letf (((symbol-function 'frame-char-width) (lambda (&optional _) 7))
            ((symbol-function 'string-pixel-width) (lambda (text) (* 7 (string-width text))))
            ((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () 240)))
    (pcase-dolist (`(,word . ,record) lispm-desktop-visual-sidebar-test--states)
      (with-temp-buffer
        (let ((status (lispm-desktop-term-status-label (cons :msg (cons "Detail" record)) t)))
          (lispm-desktop-sidebar-insert-columns
           "Name" "Modified" (lispm-desktop-agent-list--status-samples))
          (lispm-desktop-sidebar-insert-entry "A" "Build" status #'ignore "Resume")
          (goto-char (point-min))
          (should (search-forward word nil t))
          (let ((help (get-text-property (1- (point)) 'help-echo)))
            (should (string-search status help))
            (should (string-search "Detail" help))
            (should (string-search "Resume" help))))))))

(ert-deftest lispm-desktop-visual-sidebar-secondary-ink ()
  "Inactive headings, placards and sorted text contrast with their own ground."
  (let ((custom-theme-load-path
         (cons (expand-file-name "themes/" lispm-desktop-directory) custom-theme-load-path)))
    (dolist (theme '(platinum win3))
      (load-theme theme t t)
      (let* ((settings (get theme 'theme-settings))
             (setting (seq-find (lambda (s) (eq (cadr s) 'lispm-desktop-platinum-colors)) settings))
             (palette (cadr (nth 3 setting)))
             (chrome (plist-get palette :chrome))
             (dim (plist-get palette :dim))
             (placard (lispm-desktop-platinum-draw-window-placard palette "Notes"))
             (ink (dom-attr (car (dom-by-tag placard 'text)) 'fill)))
        (should (>= (lispm-desktop-platinum--text-contrast ink chrome) 4.5))
        (should (>= (lispm-desktop-platinum--text-contrast dim chrome) 4.5))
        (should-not (equal dim (plist-get palette :muted)))
        (when (eq theme 'platinum)
          (let* ((lispm-desktop-look 'platinum)
                 (lispm-ui-current-palette palette)
                 (label (lispm-desktop-visual-sidebar-test--caption 280 nil t nil))
                 (svg (lispm-ui-draw-title-part palette 280 :label label :label-x 0)))
            (should (equal (dom-attr (car (dom-by-tag svg 'text)) 'fill) dim))))))))

(ert-deftest lispm-desktop-visual-sidebar-localized-status-fits ()
  "The measured column fits localized short states and its own sort button."
  (cl-letf (((symbol-function 'string-pixel-width) (lambda (s) (* 7 (string-width s))))
            ((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () 240))
            ((symbol-function 'lispm-desktop-platinum-columns) (lambda (&rest _) "\n")))
    (dolist (lispm-desktop-language '(en zh-Hans zh-Hant fr de ja))
      (with-temp-buffer
        (let ((samples (lispm-desktop-agent-list--status-samples))
              (heading (lispm-desktop-tr "Modified")))
          (should (= 4 (length (delete-dups (copy-sequence samples)))))
          (lispm-desktop-sidebar-insert-columns "Name" heading samples)
          (should (>= (lispm-desktop-sidebar--column-pixels)
                      (+ 22 (string-pixel-width heading))))
          (dolist (label samples)
            (should (string-search label (lispm-desktop-sidebar--row "" "任务" label 240)))))))))

(provide 'lispm-desktop-visual-sidebar-test)
;;; lispm-desktop-visual-sidebar-test.el ends here
