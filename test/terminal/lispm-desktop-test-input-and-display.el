;;; lispm-desktop-test-input-and-display.el --- Input and display tests  -*- lexical-binding: t; -*-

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

;;;; lispm-desktop-term

(ert-deftest lispm-desktop-test-term-loader-is-not-native-module ()
  "Loading the Lisp code alone must leave the native terminal unavailable."
  (require 'lispm-desktop-term)
  (should (featurep 'lispm-desktop-term-loader))
  (if (featurep 'lispm-desktop-term-module)
      (should (fboundp 'lispm-desktop-term-module-spawn))
    (cl-letf (((symbol-function 'lispm-desktop-term--module-file) #'ignore))
      (should-not (lispm-desktop-term-load))
      (should-not (lispm-desktop-term-ready-p)))))

(defmacro lispm-desktop-test--with-term (bindings &rest body)
  "Run BODY with BINDINGS of terminal buffers made by `lispm-desktop-term-make', each
(VAR NAME PROGRAM ARGS), killed afterwards; skipped where the module is
not built."
  (declare (indent 1))
  `(progn
     (skip-unless (lispm-desktop-term-ready-p))
     (let ,(mapcar (pcase-lambda (`(,var ,name ,program ,args))
                     `(,var (lispm-desktop-term-make ,name ,program ,args temporary-file-directory)))
                   bindings)
       (unwind-protect (progn ,@body)
         ,@(mapcar (lambda (b) `(let ((kill-buffer-query-functions nil)) (kill-buffer ,(car b))))
                   bindings)))))

(defun lispm-desktop-test--term-wait (buffer &optional seconds)
  "Wait until BUFFER's terminal program exited, at most SECONDS."
  (let ((deadline (+ (float-time) (or seconds 5))))
    (while (and (null (buffer-local-value 'lispm-desktop-term--exit-code buffer))
                (< (float-time) deadline))
      (accept-process-output nil 0.02)
      (lispm-desktop-frame--tick))))

(ert-deftest lispm-desktop-test-terminals-are-one-family ()
  "A terminal is a live buffer of Eat or of lispm-desktop-term; what is laid
out as one takes in agents' conversations too."
  (let ((buffers (mapcar (lambda (mode)
                           (with-current-buffer (generate-new-buffer " lispm-desktop-test terminal")
                             (setq major-mode mode)
                             (current-buffer)))
                         '(eat-mode lispm-desktop-term-mode fundamental-mode))))
    (unwind-protect
        (progn
          (should (equal (mapcar #'lispm-desktop-terminal-p buffers) '(t t nil)))
          (with-current-buffer (car buffers)
            (should (lispm-desktop-terminal-p)))
          (should (lispm-desktop-terminal-buffer-p (nth 1 buffers)))
          (with-current-buffer (nth 2 buffers)
            (setq lispm-desktop-conversation-buffer t))
          (should-not (lispm-desktop-terminal-p (nth 2 buffers)))
          (should (lispm-desktop-terminal-buffer-p (nth 2 buffers))))
      (mapc #'kill-buffer buffers))
    (should-not (lispm-desktop-terminal-p (car buffers)))))

(ert-deftest lispm-desktop-test-terminals-lay-out-alike ()
  "Eat's terminals and lispm-desktop-term's are laid out by one function:
lines unwrapped and left to right, no line highlight, output no edit, and
symbols too wide for a cell shown as look-alikes."
  (let ((emulation-mode-map-alists emulation-mode-map-alists))
    (dolist (setup (list #'lispm-desktop-terminal-display #'lispm-desktop-term-mode))
      (with-temp-buffer
        (visual-line-mode 1)
        (add-hook 'first-change-hook #'ignore nil t)
        (funcall setup)
        (should truncate-lines)
        (should-not visual-line-mode)
        (should-not bidi-display-reordering)
        (should (eq bidi-paragraph-direction 'left-to-right))
        (should bidi-inhibit-bpa)
        (should (local-variable-p 'global-hl-line-mode))
        (should-not first-change-hook)
        (should (equal (aref buffer-display-table ?⏺) [?●]))))))

(ert-deftest lispm-desktop-test-clipboard-keys-everywhere ()
  "Command-C and Command-V copy and paste wherever they are bound, M-x
stays Emacs's, and in a terminal M-w and C-y copy and paste too."
  (let ((map (make-sparse-keymap)))
    (lispm-desktop-bind-clipboard-keys map)
    (should (eq (keymap-lookup map "M-c") #'lispm-desktop-copy-region))
    (should (eq (keymap-lookup map "M-v") #'lispm-desktop-paste))
    (should (eq (keymap-lookup map "M-x") #'execute-extended-command))
    (should-not (keymap-lookup map "C-y")))
  (dolist (map (list lispm-desktop-eat-keys-mode-map lispm-desktop-term-keys-mode-map))
    (pcase-dolist (`(,key . ,command) '(("M-c" . lispm-desktop-copy-region)
                                        ("M-v" . lispm-desktop-paste)
                                        ("M-w" . lispm-desktop-copy-region)
                                        ("C-y" . lispm-desktop-paste)
                                        ("M-x" . execute-extended-command)))
      (should (eq (keymap-lookup map key) command)))))

(ert-deftest lispm-desktop-test-interface-sets-up-only-itself ()
  "The interface's setup leaves the browser and the languages to their own
setups."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "lisp/lispm-desktop-interface.el" lispm-desktop-directory))
    (should-not (re-search-forward "lispm-\\(?:desktop-\\)?browser\\|c-basic-offset\\|js-indent-level" nil t))))

(ert-deftest lispm-desktop-test-term-draws-colours-and-input ()
  "A terminal draws its program's text with the cells' colours, takes what
is typed, keeps its last screen when the program exits, and reports the
exit code."
  (lispm-desktop-test--with-term ((term "lispm-desktop-test-term" "/bin/sh"
                                        '("-c" "printf 'a\\033[1;32mgreen\\033[0mb\\n'; read line; echo \"got:$line\"; exit 3")))
    (with-current-buffer term
      (accept-process-output nil 0.2)
      (lispm-desktop-term-send-string "hello\r")
      (lispm-desktop-test--term-wait term)
      (goto-char (point-min))
      (should (search-forward "agreenb" nil t))
      (should (equal (get-text-property (+ (point-min) 1) 'face)
                     '(:foreground "#00ff00" :weight bold)))
      (should (search-forward "got:hello" nil t))
      (should (search-forward "[Process exited with code 3]" nil t))
      (should (eql lispm-desktop-term--exit-code 3))
      (should-not (lispm-desktop-term-live-p)))))

(ert-deftest lispm-desktop-test-term-environment-is-emacs-own ()
  "The program sees `process-environment', not the environment Emacs was
started with."
  (let ((process-environment (cons "LISPM_DESKTOP_TEST_VALUE=from-lisp"
                                   (seq-remove (lambda (e) (string-prefix-p "HOME=" e))
                                               process-environment))))
    (lispm-desktop-test--with-term ((term "lispm-desktop-test-env" "/bin/sh"
                                          '("-c" "echo \"[$LISPM_DESKTOP_TEST_VALUE][${HOME:-none}][$TERM]\"")))
      (lispm-desktop-test--term-wait term)
      (with-current-buffer term
        (goto-char (point-min))
        (should (search-forward "[from-lisp][none][xterm-256color]" nil t))))))

(ert-deftest lispm-desktop-test-term-hidden-terminal-does-not-wake-emacs ()
  "A terminal no window shows never wakes Emacs for its output, only for
its exit: its program's writing costs Emacs's thread nothing."
  (skip-unless (lispm-desktop-term-ready-p))
  (let ((woken nil))
    (cl-letf (((symbol-function 'lispm-desktop-term--schedule) #'ignore))
      (setq lispm-desktop-term--pending nil)
      (let ((term (lispm-desktop-term-make "lispm-desktop-test-hidden" "/bin/sh"
                                           '("-c" "for i in 1 2 3 4 5; do echo line $i; sleep 0.05; done; sleep 0.3")
                                           temporary-file-directory)))
        (unwind-protect
            (with-current-buffer term
              (let ((deadline (+ (float-time) 0.25)))
                (while (< (float-time) deadline)
                  (accept-process-output nil 0.02)))
              (setq woken (memq lispm-desktop-term--id lispm-desktop-term--pending))
              (should-not woken)
              (let ((deadline (+ (float-time) 3)))
                (while (and (not (memq lispm-desktop-term--id lispm-desktop-term--pending)) (< (float-time) deadline))
                  (accept-process-output nil 0.02)))
              (should (memq lispm-desktop-term--id lispm-desktop-term--pending))
              (should (string-match-p "line 5" (lispm-desktop-term-module-text lispm-desktop-term--terminal nil))))
          (let ((kill-buffer-query-functions nil)) (kill-buffer term)))))))

(ert-deftest lispm-desktop-test-term-resizes ()
  "Resizing a terminal tells its program the new size."
  (lispm-desktop-test--with-term ((term "lispm-desktop-test-size" "/bin/sh" '("-c" "sleep 0.3; stty size")))
    (with-current-buffer term
      (lispm-desktop-term-module-resize lispm-desktop-term--terminal 57 13)
      (lispm-desktop-test--term-wait term)
      (should (string-match-p "13 57" (lispm-desktop-term-module-text lispm-desktop-term--terminal nil))))))

(ert-deftest lispm-desktop-test-term-starts-at-selected-window-size ()
  "A terminal no window shows yet starts the size of the selected window,
so the program sees no resize when the terminal is shown there."
  (let ((size (lispm-desktop-term--window-size (selected-window))))
    (lispm-desktop-test--with-term ((term "lispm-desktop-test-start-size" "/bin/sh" '("-c" "stty size")))
      (lispm-desktop-test--term-wait term)
      (with-current-buffer term
        (should (equal lispm-desktop-term--size size))
        (should (string-match-p (format "%d %d" (cdr size) (car size))
                                (lispm-desktop-term-module-text lispm-desktop-term--terminal nil)))))))

(ert-deftest lispm-desktop-test-term-kill-running-program ()
  "Killing a terminal whose program still runs hangs the program up, and
Emacs keeps running when it exits.  Its exit once raised SIGPIPE, which
ends a batch Emacs such as the one running these tests."
  (lispm-desktop-test--with-term ((term "lispm-desktop-test-kill" "sleep" '("30")))
    (let ((pid (with-current-buffer term (lispm-desktop-term-module-pid lispm-desktop-term--terminal)))
          (deadline (+ (float-time) 5)))
      (accept-process-output nil 0.2)
      (should (zerop (signal-process pid 0)))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer term))
      ;; Once the program is reaped, the module hears of its exit.
      (while (and (zerop (signal-process pid 0)) (< (float-time) deadline))
        (accept-process-output nil 0.02)
        (lispm-desktop-frame--tick))
      (should-not (zerop (signal-process pid 0)))
      (dotimes (_ 10)
        (accept-process-output nil 0.02)
        (lispm-desktop-frame--tick)))))

(ert-deftest lispm-desktop-test-term-channel-closes-and-reopens ()
  "The module stops writing to its channel before Emacs exits and closes
it, as a write to a closed pipe raises SIGPIPE; a channel made after that
wakes Emacs instead."
  (skip-unless (lispm-desktop-term-ready-p))
  (should (memq #'lispm-desktop-term--close-channel kill-emacs-hook))
  (let ((old lispm-desktop-term--channel))
    (lispm-desktop-term--close-channel)
    (delete-process old)
    (lispm-desktop-test--with-term ((term "lispm-desktop-test-channel" "/bin/sh" '("-c" "exit 4")))
      (should-not (eq lispm-desktop-term--channel old))
      (lispm-desktop-test--term-wait term)
      (should (eql (buffer-local-value 'lispm-desktop-term--exit-code term) 4)))))

(ert-deftest lispm-desktop-test-term-draws-selected-first ()
  "The frame clock's client `terminals' draws the selected window's
terminal first, then the others woken; with a key waiting or its deadline
passed it draws one terminal and leaves the rest, due, to the next frame,
and the clients after it wait too."
  (lispm-desktop-test--with-frame-clock
    (let ((lispm-desktop-term--buffers (make-hash-table))
          (lispm-desktop-term--pending nil)
          (buffers (mapcar (lambda (_) (generate-new-buffer " *lispm-desktop-test-term*")) '(1 2 3)))
          (drawn nil)
          (later 0)
          (waiting nil))
      (unwind-protect
          (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) t))
                    ((symbol-function 'lispm-desktop-term--render)
                     (lambda (&rest _) (push lispm-desktop-term--id drawn)))
                    ((symbol-function 'lispm-desktop-term--happen) #'ignore)
                    ((symbol-function 'input-pending-p) (lambda (&rest _) waiting)))
            (cl-loop for buffer in buffers for id from 1
                     do (with-current-buffer buffer (setq lispm-desktop-term--id id))
                     (puthash id buffer lispm-desktop-term--buffers))
            (lispm-desktop-frame-add-client 'terminals #'lispm-desktop-term--draw 0)
            (lispm-desktop-frame-add-client 'later (lambda (_) (setq later (1+ later)) nil) 10)
            (save-window-excursion
              (set-window-buffer (selected-window) (nth 2 buffers))
              (lispm-desktop-term--wake nil "1\n2\n3\n")
              (lispm-desktop-frame-request 'later)
              (should (memq 'terminals lispm-desktop-frame--due))
              (lispm-desktop-frame--tick)
              (should (equal (reverse drawn) '(3 1 2)))
              (should (= later 1))
              (should-not lispm-desktop-frame--due)
              ;; A key waiting: the selected terminal only, the rest next frame.
              (setq drawn nil
                    waiting t)
              (lispm-desktop-term--wake nil "1\n2\n3\n")
              (lispm-desktop-frame-request 'later)
              (lispm-desktop-frame--tick)
              (should (equal drawn '(3)))
              (should (= later 1))
              (should (equal (sort (copy-sequence lispm-desktop-term--pending) #'<) '(1 2)))
              (should (equal (sort (copy-sequence lispm-desktop-frame--due) #'string<)
                             '(later terminals)))
              (setq waiting nil)
              (lispm-desktop-frame--tick)
              (should (equal (sort (copy-sequence drawn) #'<) '(1 2 3)))
              (should (= later 2))
              (should-not lispm-desktop-frame--due)
              ;; Its deadline passed: one terminal still.
              (setq drawn nil)
              (lispm-desktop-term--wake nil "1\n2\n")
              (should (lispm-desktop-term--draw (- (float-time) 1)))
              (should (= (length drawn) 1))
              (should (= (length lispm-desktop-term--pending) 1))))
        (mapc #'kill-buffer buffers)))))

(provide 'lispm-desktop-test-input-and-display)
;;; lispm-desktop-test-input-and-display.el ends here
