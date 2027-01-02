;;; lispm-desktop-install-scenarios.el --- First installation checks  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Drive the early SVG installer and its text notices without fetching packages,
;; changing credentials or requesting focus from the host.

;;; Code:

(require 'ert)
(require 'dom)
(require 'xml)
(require 'lispm-desktop-deps)
(require 'lispm-desktop-installer-screen)
(require 'lispm-desktop-visual)
(require 'lispm-desktop-automation-input)

(defun lispm-desktop-visual--with-installer (body)
  "Run BODY in a private startup window, restoring installer state on exit."
  (should-not lispm-desktop-installer-screen--active)
  (should-not (get-buffer lispm-desktop-installer-screen--buffer))
  (let ((command-line-args (cons "--lispm-hidden" command-line-args))
        (lispm-desktop-installer-screen--completed 0)
        (lispm-desktop-installer-screen--stage-packages 0)
        (lispm-desktop-installer-screen--finished nil)
        (lispm-desktop-installer-screen--last nil)
        (lispm-desktop-installer-screen--stage nil)
        (lispm-desktop-installer-screen--status nil)
        (lispm-desktop-installer-screen--message nil)
        (inhibit-message t))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (setq-local mode-line-format nil cursor-type nil)
        (insert "Starting LispM")
        (goto-char (point-min))
        (redisplay t)
        (unwind-protect (funcall body)
          (lispm-desktop-installer-screen-stop))))))

(defun lispm-desktop-visual--installer-svg ()
  "Return the installation SVG, requiring that the image fits the active pane."
  (let ((image (with-current-buffer (window-buffer)
                 (get-text-property (point-min) 'display))))
    (should (eq 'svg (plist-get (cdr image) :type)))
    (pcase-let ((`(,width . ,height) (image-size image t)))
      (should (< 0 width (window-body-width nil t)))
      (should (<= 1 height (window-body-height nil t))))
    (with-temp-buffer
      (insert (plist-get (cdr image) :data))
      (car (xml-parse-region (point-min) (point-max))))))

(defun lispm-desktop-visual--installer-bar (status done total)
  "Check the displayed SVG for STATUS, DONE and TOTAL and return its bar region."
  (let* ((edges (window-inside-pixel-edges))
         (svg (lispm-desktop-visual--installer-svg))
         (labels (mapcar #'caddr (dom-by-tag svg 'text)))
         (rects (dom-by-tag svg 'rect))
         (bar (seq-find (lambda (r) (equal "#ffffff" (dom-attr r 'fill))) rects))
         (fill (seq-find (lambda (r) (equal "#306ba4" (dom-attr r 'fill))) rects)))
    (should (dom-by-tag svg 'image))
    (should (member (lispm-desktop-installer-screen--tr "LispM Installation") labels))
    (should (member (lispm-desktop-installer-screen--tr "Startup stages: %d / %d" done total)
                    labels))
    (should (member status labels))
    (should bar)
    (pcase-let ((`(,x ,y ,width ,height)
                 (mapcar (lambda (key) (string-to-number (dom-attr bar key)))
                         '(x y width height))))
      (should (= (round (* (- width 8) (/ (float done) total)))
                 (if fill (string-to-number (dom-attr fill 'width)) 0)))
      (list (+ (car edges) x) (+ (cadr edges) y) width height))))

(defconst lispm-desktop-visual--install-order '(lispm-ui lispm-browser lispm-auth lispm desktop)
  "Expected successful startup order, independent of the progress registry.")

(defun lispm-desktop-visual--replay-install (visit)
  "Run the production startup sequence and VISIT each new stage and count.
Stub the package operations before installing the real dependency advice.
Ignore repeated completions, such as UI after a successful prefetch."
  (let ((complete (symbol-function 'lispm-desktop-installer-screen-complete))
        seen)
    (cl-letf (((symbol-function 'lispm-desktop-deps-prefetch-projects) #'ignore)
              ((symbol-function 'lispm-desktop-deps-ensure) #'ignore)
              ((symbol-function 'lispm-desktop-deps-ensure-auth) #'ignore)
              ((symbol-function 'lispm-desktop-installer-screen-complete)
               (lambda (stage)
                 (let ((before (lispm-desktop-installer-screen--progress)))
                   (funcall complete stage)
                   (when (> (lispm-desktop-installer-screen--progress) before)
                     (funcall visit stage (1+ before))
                     (push stage seen))))))
      (unwind-protect
          (lispm-desktop-deps-bootstrap #'lispm-desktop-deps-ensure-startup)
        (advice-remove 'lispm-desktop-deps-ensure #'lispm-desktop-installer-screen--ensure)))
    (setq seen (nreverse seen))
    (unless (equal seen lispm-desktop-visual--install-order)
      (signal 'lispm-desktop-visual-error
              (list "Unexpected startup stages" seen lispm-desktop-visual--install-order)))))

(defun lispm-desktop-visual--reject-missing-auth ()
  "Suppress the Auth completion and require the replay to reject the gap."
  (let ((lispm-desktop-installer-screen--finished nil)
        (complete (symbol-function 'lispm-desktop-installer-screen-complete)))
    (cl-letf (((symbol-function 'lispm-desktop-installer-screen-report) #'ignore)
              ((symbol-function 'lispm-desktop-installer-screen-complete)
               (lambda (stage) (unless (eq stage 'lispm-auth) (funcall complete stage)))))
      (let ((failure (should-error (lispm-desktop-visual--replay-install #'ignore)
                                   :type 'lispm-desktop-visual-error)))
        (should (equal (nth 2 failure) '(lispm-ui lispm-browser lispm desktop)))))))

(ert-deftest lispm-desktop-visual-install-progress ()
  "Verify each completed stage advances the bar without moving the header."
  :tags '(lispm-visual)
  (lispm-desktop-visual--with-installer
   (lambda ()
     (lispm-desktop-installer-screen-start)
     (let* ((stages lispm-desktop-visual--install-order)
            (total (length stages))
            (bar (lispm-desktop-visual--installer-bar
                  (lispm-desktop-installer-screen--tr "Preparing installation...") 0 total))
            (start (lispm-desktop-visual-capture "preparing"))
            (previous start))
       (lispm-desktop-visual-expect-coverage 'stage stages)
       (lispm-desktop-visual--replay-install
        (lambda (stage done)
          (should (equal bar (lispm-desktop-visual--installer-bar
                              (lispm-desktop-installer-screen--tr "Completed: %s" stage)
                              done total)))
          (setq previous (lispm-desktop-visual-step
                          (symbol-name stage) :changed previous :region bar :min 16))
          (lispm-desktop-visual-cover 'stage stage)))
       (lispm-desktop-visual-compare start previous
                                     :region (list 0 0 (window-body-width nil t)
                                                   (- (cadr bar) 12)))
       (lispm-desktop-installer-screen-complete (car stages))
       (lispm-desktop-visual-step "repeated" :same previous)
       (lispm-desktop-visual--reject-missing-auth)))))

(ert-deftest lispm-desktop-visual-install-small-pane ()
  "Keep the progress card inside a small startup pane and its neighbour intact."
  :tags '(lispm-visual)
  (lispm-desktop-visual--with-installer
   (lambda ()
     (let ((peer (split-window-right 36))
           (previous (window-buffer)) before)
       (split-window-below 14)
       (redisplay t)
       (setq before (lispm-desktop-visual-capture "before"))
       (lispm-desktop-installer-screen-start)
       (let ((initial (lispm-desktop-visual-capture "initial")))
         (lispm-desktop-visual--installer-svg)
         (with-selected-window peer
           (lispm-desktop-installer-screen-report "Downloading (65%)…"))
         (let* ((svg (lispm-desktop-visual--installer-svg))
                (next (lispm-desktop-visual-step "downloading" :changed initial :min 4)))
           (should (member (lispm-desktop-installer-screen--tr "Downloading (%d%%)…" 65)
                           (mapcar #'caddr (dom-by-tag svg 'text))))
           (pcase-let ((`(,x ,y ,right ,bottom) (window-inside-pixel-edges peer)))
             (lispm-desktop-visual-compare initial next
                                           :region (list x y (- right x) (- bottom y))))
           ;; A callback from the peer must still use the installer's dimensions.
           (with-selected-window peer
             (lispm-desktop-installer-screen-fail "Preparing: lispm-ui"))
           (lispm-desktop-visual--small-recovery before previous next)))))))

(defun lispm-desktop-visual--installer-notice (&rest expected)
  "Require EXPECTED phrases and check each rendered line, including wrapped text."
  (let* ((text (with-current-buffer (window-buffer) (buffer-string)))
         (flat (replace-regexp-in-string "[ \n]+" "" text)))
    (dolist (phrase expected)
      (should (string-search (string-replace " " "" phrase) flat)))
    ;; Multiple wrapped instructions can end with an identical last line.
    (lispm-desktop-visual-require-visible text)))

(defun lispm-desktop-visual--small-recovery (before previous progress)
  "Exercise both notices after PROGRESS and restore BEFORE and PREVIOUS."
  (let ((failed (lispm-desktop-visual-step "failed" :changed progress :min 100))
        retried)
    (lispm-desktop-visual--installer-notice
     (lispm-desktop-installer-screen--tr "INSTALLATION STOPPED")
     "lispm-ui"
     (lispm-desktop-installer-screen--tr "Check network access and available disk space.")
     (lispm-desktop-installer-screen--tr "Press q to dismiss this page."))
    (lispm-desktop-visual-step "dismissed" :key "q" :same before)
    (should (eq previous (window-buffer)))
    (lispm-desktop-installer-screen-locked (lambda () (setq retried t)) #'ignore)
    (lispm-desktop-visual-step "locked" :changed failed :min 100)
    (lispm-desktop-visual--installer-notice
     (lispm-desktop-installer-screen--tr "LISPM IS LOCKED")
     (lispm-desktop-installer-screen--tr "Press Return or r to unlock and start LispM.")
     (lispm-desktop-installer-screen--tr "Press C-r to reset a forgotten password and start LispM.")
     (lispm-desktop-installer-screen--tr "Press q to quit."))
    (lispm-desktop-visual-step "retry" :key "r" :same before)
    (should retried)
    (should (eq previous (window-buffer)))
    (should-not lispm-desktop-installer-screen--active)))

(ert-deftest lispm-desktop-visual-install-notices ()
  "Show recovery instructions and return safely after both notices."
  :tags '(lispm-visual)
  (lispm-desktop-visual--with-installer
   (lambda ()
     (let ((before (lispm-desktop-visual-capture "before"))
           (previous (window-buffer))
           retried cancelled)
       (lispm-desktop-installer-screen-fail "Preparing: lispm-ui")
       (let ((failed (lispm-desktop-visual-step "failed" :changed before :min 100)))
         (lispm-desktop-visual--installer-notice
          (lispm-desktop-installer-screen--tr "INSTALLATION STOPPED")
          "lispm-ui"
          (lispm-desktop-installer-screen--tr "Check network access and available disk space.")
          (lispm-desktop-installer-screen--tr "Press q to dismiss this page."))
         (lispm-desktop-installer-screen-report "Refreshing software sources...")
         (lispm-desktop-visual-step "persistent" :same failed)
         (lispm-desktop-visual-step "dismissed" :key "q" :same before)
         (should (eq previous (window-buffer)))
         (lispm-desktop-installer-screen-locked
          (lambda () (setq retried t))
          (lambda () (setq cancelled t) 'cancelled))
         (lispm-desktop-visual--installer-notice
          (lispm-desktop-installer-screen--tr "LISPM IS LOCKED")
          (lispm-desktop-installer-screen--tr "Press Return or r to unlock and start LispM.")
          (lispm-desktop-installer-screen--tr "Press C-r to reset a forgotten password and start LispM.")
          (lispm-desktop-installer-screen--tr "Press q to quit."))
         (let ((locked (lispm-desktop-visual-step "locked" :changed failed :min 100)))
           (lispm-desktop-visual-step "cancelled" :key "C-r" :same locked)
           (should cancelled)
           (should-not retried)
           (lispm-desktop-visual-step "retry" :key "RET" :same before)
           (should retried)
           (should (eq previous (window-buffer)))
           (should-not lispm-desktop-installer-screen--active)))))))

(provide 'lispm-desktop-install-scenarios)
;;; lispm-desktop-install-scenarios.el ends here
