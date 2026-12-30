;;; lispm-desktop-term-keys.el --- Keys for Term  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-term.el.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-core)
(require 'lispm-ui-modal)

(defvar lispm-desktop-term--terminal)
(defvar lispm-desktop-term--id)
(defvar lispm-desktop-term--size)
(defvar lispm-desktop-term--exit-code)
(defvar lispm-desktop-term--history-pending)
(declare-function lispm-desktop-term-modes "lispm-desktop-term" (&optional buffer))
(declare-function lispm-desktop-term--render "lispm-desktop-term" (&optional full))
(defvar lispm-desktop-term--pending)
(declare-function lispm-desktop-term--schedule "lispm-desktop-term" ())
(declare-function lispm-desktop-term-module-input "lispm-desktop-term-module" (terminal string))
(declare-function lispm-desktop-term-module-scroll "lispm-desktop-term-module" (terminal lines))
(declare-function lispm-desktop-term-module-text "lispm-desktop-term-module" (terminal lines))

;;;; Keys

(defun lispm-desktop-term--send (string)
  "Send STRING to the current terminal, as typed."
  (when lispm-desktop-term--terminal
    (lispm-desktop-term-module-input lispm-desktop-term--terminal string)))

(defun lispm-desktop-term-send-char ()
  "Send the character typed."
  (interactive)
  (lispm-desktop-term--send (string last-command-event)))

(defun lispm-desktop-term--cursor-key (letter)
  "Return the bytes of the cursor key LETTER, in application mode or not."
  (concat (if (/= 0 (logand 1 (lispm-desktop-term-modes))) "\eO" "\e[") letter))

(defconst lispm-desktop-term-keys
  `(("RET" . "\r") ("TAB" . "\t") ("<backtab>" . "\e[Z")
    ("DEL" . "\d") ("<backspace>" . "\d") ("<escape>" . "\e")
    ("S-<return>" . "\e[13;2u") ("C-<return>" . "\e[13;5u")
    ("<delete>" . "\e[3~") ("<deletechar>" . "\e[3~") ("<insert>" . "\e[2~")
    ("<home>" . "\e[H") ("<end>" . "\e[F")
    ("<prior>" . "\e[5~") ("<next>" . "\e[6~")
    ("<f1>" . "\eOP") ("<f2>" . "\eOQ") ("<f3>" . "\eOR") ("<f4>" . "\eOS")
    ("<f5>" . "\e[15~") ("<f6>" . "\e[17~") ("<f7>" . "\e[18~") ("<f8>" . "\e[19~")
    ("<f9>" . "\e[20~") ("<f10>" . "\e[21~") ("<f11>" . "\e[23~") ("<f12>" . "\e[24~")
    ("S-<up>" . "\e[1;2A") ("S-<down>" . "\e[1;2B") ("S-<right>" . "\e[1;2C")
    ("S-<left>" . "\e[1;2D") ("C-<up>" . "\e[1;5A") ("C-<down>" . "\e[1;5B")
    ("C-<right>" . "\e[1;5C") ("C-<left>" . "\e[1;5D")
    ("C-c C-c" . "\C-c") ("C-c C-d" . "\C-d") ("C-c C-z" . "\C-z") ("C-c C-\\" . "\C-\\")
    ("C-c C-x" . "\C-x") ("C-c C-g" . "\C-g") ("C-c C-u" . "\C-u"))
  "Keys and the bytes they send, Emacs keys left aside: C-c is a prefix
whose keys send their control character, Escape alone reaches the program,
and Return with Shift or Control sends the CSI u form Claude Code and
Codex read as a new line.")

(defun lispm-desktop-term-send-key ()
  "Send the bytes of the key just typed, see `lispm-desktop-term-keys'."
  (interactive)
  (when-let* ((bytes (cdr (assoc (key-description (this-command-keys-vector)) lispm-desktop-term-keys))))
    (lispm-desktop-term--send bytes)))

(defun lispm-desktop-term-send-control ()
  "Send the control character of the Control key just typed."
  (interactive)
  (let ((event (event-basic-type last-command-event)))
    (when (characterp event)
      (lispm-desktop-term--send (string (logand event #x1f))))))

(defun lispm-desktop-term-send-meta ()
  "Send the Meta key just typed: Escape, then the key."
  (interactive)
  (let ((event (event-basic-type last-command-event))
        (modifiers (event-modifiers last-command-event)))
    (when (characterp event)
      (lispm-desktop-term--send (concat "\e" (string (if (memq 'control modifiers)
                                                          (logand event #x1f)
                                                         (if (memq 'shift modifiers) (upcase event) event))))))))

(defun lispm-desktop-term-up () "Send Up." (interactive) (lispm-desktop-term--send (lispm-desktop-term--cursor-key "A")))
(defun lispm-desktop-term-down () "Send Down." (interactive) (lispm-desktop-term--send (lispm-desktop-term--cursor-key "B")))
(defun lispm-desktop-term-right () "Send Right." (interactive) (lispm-desktop-term--send (lispm-desktop-term--cursor-key "C")))
(defun lispm-desktop-term-left () "Send Left." (interactive) (lispm-desktop-term--send (lispm-desktop-term--cursor-key "D")))

(defun lispm-desktop-term--scroll-history (lines &optional immediate)
  "Scroll history by LINES and draw next frame, or now when IMMEDIATE.
Apply each movement separately so reversing at a boundary is accurate.
The module marks the entire screen dirty when its viewport changes."
  (lispm-desktop-term-module-scroll lispm-desktop-term--terminal lines)
  (when lispm-desktop-term--exit-code
    (setq lispm-desktop-term--history-pending t))
  (if immediate
      (lispm-desktop-term--render)
    (when lispm-desktop-term--id
      (cl-pushnew lispm-desktop-term--id lispm-desktop-term--pending)
      (lispm-desktop-term--schedule))))

(defun lispm-desktop-term-scroll-back (&optional lines)
  "Scroll the terminal's view LINES into its history, back when negative."
  (interactive "p")
  (lispm-desktop-term--scroll-history (or lines 1) t))

(defun lispm-desktop-term-scroll-forward (&optional lines)
  "Scroll the terminal's view LINES forward toward the live screen."
  (interactive "p")
  (lispm-desktop-term-scroll-back (- (or lines 1))))

(defun lispm-desktop-term--mouse-cell (posn)
  "Return the terminal's cell at POSN, as (COLUMN . LINE) counted from 1.
It is measured in the terminal's font, which may not be the frame's."
  (pcase-let ((`(,x . ,y) (posn-x-y posn))
              (`(,columns . ,lines) (or lispm-desktop-term--size '(80 . 24))))
    (with-selected-window (posn-window posn)
      (cons (1+ (min (max (/ x (max 1 (default-font-width))) 0) (1- columns)))
            (1+ (min (max (/ y (max 1 (default-line-height))) 0) (1- lines)))))))

(defun lispm-desktop-term--mouse-report (button cell &optional modifiers release)
  "Return the report of mouse BUTTON at CELL, see `lispm-desktop-term--mouse-cell',
with the MODIFIERS of an event, pressed or else RELEASE'd, in the encoding
the program asked for: SGR's, else the original one, whose positions stop
at 95 so that the report stays ASCII and which tells no button released."
  (pcase-let ((`(,column . ,line) cell)
              (button (+ button
                         (if (memq 'shift modifiers) 4 0)
                         (if (memq 'meta modifiers) 8 0)
                         (if (memq 'control modifiers) 16 0))))
    (if (/= 0 (logand 16 (lispm-desktop-term-modes)))
        (format "\e[<%d;%d;%d%c" button column line (if release ?m ?M))
      (string ?\e ?\[ ?M (+ 32 (if release (logior 3 (logand button -4)) button))
              (+ 32 (min column 95)) (+ 32 (min line 95))))))

(defun lispm-desktop-term--wheel-lines (event fallback)
  "Return signed lines for wheel EVENT, using FALLBACK for plain clicks.
FALLBACK also gives the direction.  Emacs reports one line for both
an explicit single line and a click with no count, so check whether
the event actually carries a count before using `event-line-count'."
  (if (integerp (nth 3 event))
      (* (cl-signum fallback) (max 1 (event-line-count event)))
    fallback))

(defun lispm-desktop-term--wheel (event fallback)
  "Scroll for wheel EVENT, using FALLBACK lines for a plain click.
A program that requested mouse reports receives wheel reports.  A program
holding the whole screen gets cursor keys.  Otherwise history scrolls.
With Shift the history always scrolls."
  (when-let* ((window (posn-window (event-start event))) ((window-live-p window)))
    (with-current-buffer (window-buffer window)
      (let ((modes (if lispm-desktop-term--exit-code 0 (lispm-desktop-term-modes)))
            (lines (lispm-desktop-term--wheel-lines event fallback))
            (shift (memq 'shift (event-modifiers event))))
        (cond
         ((and (/= 0 (logand 8 modes)) (not shift))
          (let ((report (lispm-desktop-term--mouse-report
                         (if (> lines 0) 64 65)
                         (lispm-desktop-term--mouse-cell (event-start event))
                         (event-modifiers event))))
            (lispm-desktop-term--send
             (apply #'concat (make-list (max 1 (event-line-count event)) report)))))
         ((and (/= 0 (logand 4 modes)) (not shift))
          (lispm-desktop-term--send
           (apply #'concat (make-list (abs lines) (if (> lines 0) "\eOA" "\eOB")))))
         (t (lispm-desktop-term--scroll-history lines)))))))

(defun lispm-desktop-term-wheel-up (event)
  "Scroll back for mouse wheel EVENT."
  (interactive "e")
  (lispm-desktop-term--wheel event 3))

(defun lispm-desktop-term-wheel-down (event)
  "Scroll forward for mouse wheel EVENT."
  (interactive "e")
  (lispm-desktop-term--wheel event -3))

(defun lispm-desktop-term--mouse-button (event)
  "Return the number mouse EVENT's button has in mouse reports."
  (pcase (event-basic-type event) ('mouse-1 0) ('mouse-2 1) ('mouse-3 2) (_ 0)))

(defun lispm-desktop-term-mouse-press (event)
  "Tell the program of the button pressed by mouse EVENT, of the mouse's
moves while it is held when the program asked for them, and of its
release.  The press selects the terminal's window, as a click does."
  (interactive "e")
  (let* ((window (posn-window (event-start event)))
         (button (lispm-desktop-term--mouse-button event))
         (done nil))
    (when (window-live-p window)
      (select-window window)
      (with-current-buffer (window-buffer window)
        (let ((cell (lispm-desktop-term--mouse-cell (event-start event)))
              (moves (/= 0 (logand (logior 128 256) (lispm-desktop-term-modes)))))
          (lispm-desktop-term--send (lispm-desktop-term--mouse-report button cell))
          (track-mouse
            (while (not done)
              (let ((next (lispm-ui-modal-read-event)))
                (cond
                 ((mouse-movement-p next)
                  (let ((posn (event-start next)))
                    (when (and moves (eq (posn-window posn) window) (posn-x-y posn))
                      (let ((moved (lispm-desktop-term--mouse-cell posn)))
                        (unless (equal moved cell)
                          (setq cell moved)
                          (lispm-desktop-term--send (lispm-desktop-term--mouse-report (+ button 32) cell)))))))
                 ;; The release: a click, a drag, a double or triple click.
                 ((and (consp next) (memq (event-basic-type next) '(mouse-1 mouse-2 mouse-3))
                       (not (memq 'down (event-modifiers next))))
                  (let ((posn (event-end next)))
                    (when (and (eq (posn-window posn) window) (posn-x-y posn))
                      (setq cell (lispm-desktop-term--mouse-cell posn))))
                  (setq done t))
                 ;; Keyboard input ends the press; it is read again.
                 ((lispm-desktop-typed-event-p next)
                  (push next unread-command-events)
                  (setq done t)))))
            (lispm-desktop-term--send (lispm-desktop-term--mouse-report button cell nil t))))))))

(defun lispm-desktop-term--mouse-taken (command)
  "Return COMMAND while the current terminal's program takes the mouse."
  (and (/= 0 (logand 8 (lispm-desktop-term-modes))) command))

(defvar lispm-desktop-term-keys-mode)

(defun lispm-desktop-term-mouse-emacs (event)
  "Do what the mouse EVENT, which Shift was held for, does outside a
terminal: with Shift the mouse stays Emacs's, to select text, when the
program takes it."
  (interactive "e")
  (let* ((name (symbol-name (car event)))
         (plain (string-remove-prefix "S-" name))
         (command (with-current-buffer (window-buffer (posn-window (event-start event)))
                    (let ((lispm-desktop-term-keys-mode nil))
                      (seq-some (lambda (name)
                                  (key-binding (vector (intern name)) t nil (event-start event)))
                                (list name plain
                                      (replace-regexp-in-string
                                       "\\`\\(?:double\\|triple\\)-" "" plain)))))))
    (when (commandp command)
      (setq this-command command)
      (call-interactively command nil (vector event)))))

(defun lispm-desktop-term-history ()
  "Show the terminal's history and screen in a buffer of their own, to read,
search and copy."
  (interactive)
  (let ((text (lispm-desktop-term-module-text lispm-desktop-term--terminal nil))
        (name (format "*%s history*" (string-trim (buffer-name) "\\*" "\\*"))))
    (with-current-buffer (get-buffer-create name)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text))
      (special-mode)
      (goto-char (point-max)))
    (pop-to-buffer name)))

(defvar lispm-desktop-term-keys-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [remap self-insert-command] #'lispm-desktop-term-send-char)
    (dolist (key lispm-desktop-term-keys)
      (define-key map (kbd (car key)) #'lispm-desktop-term-send-key))
    (dolist (letter (string-to-list "abdefhijklnopqrstuvwyz"))
      (define-key map (kbd (format "C-%c" letter)) #'lispm-desktop-term-send-control))
    (dolist (key '("C-SPC" "C-]" "C-_" "C-@"))
      (define-key map (kbd key) #'lispm-desktop-term-send-control))
    (dolist (letter (string-to-list "abdefghijklnopqrstuyz0123456789.,/<>?;'[]-=`"))
      (define-key map (kbd (format "M-%c" letter)) #'lispm-desktop-term-send-meta))
    (define-key map (kbd "<up>") #'lispm-desktop-term-up)
    (define-key map (kbd "<down>") #'lispm-desktop-term-down)
    (define-key map (kbd "<right>") #'lispm-desktop-term-right)
    (define-key map (kbd "<left>") #'lispm-desktop-term-left)
    (lispm-desktop-bind-clipboard-keys map t)
    (define-key map (kbd "C-c C-h") #'lispm-desktop-term-history)
    (define-key map (kbd "C-c C-p") #'lispm-desktop-term-scroll-back)
    (define-key map (kbd "C-c C-n") #'lispm-desktop-term-scroll-forward)
    (define-key map (kbd "S-<prior>") #'lispm-desktop-term-scroll-back)
    (define-key map (kbd "S-<next>") #'lispm-desktop-term-scroll-forward)
    (define-key map (kbd "<wheel-up>") #'lispm-desktop-term-wheel-up)
    (define-key map (kbd "<wheel-down>") #'lispm-desktop-term-wheel-down)
    (define-key map (kbd "S-<wheel-up>") #'lispm-desktop-term-wheel-up)
    (define-key map (kbd "S-<wheel-down>") #'lispm-desktop-term-wheel-down)
    ;; Clicks go to a program that takes the mouse; with Shift, and when it
    ;; does not, they are Emacs's.
    (dolist (button '(1 2 3))
      (dolist (count '("" "double-" "triple-"))
        (define-key map (vector (intern (format "%sdown-mouse-%d" count button)))
                    `(menu-item "" lispm-desktop-term-mouse-press :filter lispm-desktop-term--mouse-taken))
        (dolist (kind '("" "drag-"))
          (define-key map (vector (intern (format "%s%smouse-%d" count kind button)))
                      `(menu-item "" ignore :filter lispm-desktop-term--mouse-taken)))
        (dolist (kind '("down-" "" "drag-"))
          (define-key map (vector (intern (format "S-%s%smouse-%d" count kind button)))
                      #'lispm-desktop-term-mouse-emacs))))
    (define-key map (kbd "<mouse-4>") #'lispm-desktop-term-wheel-up)
    (define-key map (kbd "<mouse-5>") #'lispm-desktop-term-wheel-down)
    map)
  "Keys of a terminal.  Printable keys, Control and Meta keys and the
special keys reach the program; C-x, M-x, C-g, the copy and paste keys
and the C-c prefix stay Emacs's: C-c C-c sends C-c, C-c C-h shows the
history.  The keymap outranks Evil's, see `lispm-desktop-term-keys-mode'.")

(define-minor-mode lispm-desktop-term-keys-mode
  "Give a terminal its keys, over every other keymap."
  :init-value nil
  :lighter nil
  :keymap lispm-desktop-term-keys-mode-map)

(defvar lispm-desktop-term-keys-mode-map-alist
  `((lispm-desktop-term-keys-mode . ,lispm-desktop-term-keys-mode-map)))

(defun lispm-desktop-term--keys-first ()
  "Put the terminal keymap first among the emulation keymaps, over Evil's."
  (setq emulation-mode-map-alists
        (cons 'lispm-desktop-term-keys-mode-map-alist
              (delq 'lispm-desktop-term-keys-mode-map-alist emulation-mode-map-alists))))

(provide 'lispm-desktop-term-keys)
;;; lispm-desktop-term-keys.el ends here
