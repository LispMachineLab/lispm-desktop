;;; lispm-desktop-term.el --- Terminals emulated off Emacs's thread  -*- lexical-binding: t; -*-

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

;; Emacs runs Lisp, process output and redisplay on one thread, one thing
;; at a time.  A terminal emulated in Lisp, as Eat's is, decodes every byte
;; its program writes on that thread, shown or not: agents resuming long
;; sessions all at once froze Emacs while their history was decoded.
;;
;; Here a terminal is emulated in a dynamic module written in Rust
;; (native/lispm-desktop-term), each on a thread of its own, off Emacs's thread.
;; Emacs is woken only for the terminals it shows, and draws only the
;; lines that changed, so its work depends on the windows shown, never on
;; how many terminals run or how much they write:
;;
;;   program --PTY--> module thread: decode, keep the screen
;;              shown and changed? --channel--> `lispm-desktop-term--wake'
;;   frame clock, client `terminals', `lispm-desktop-term--draw': the selected
;;              terminal first, each frame within `lispm-desktop-frame-budget',
;;              giving way to the keyboard, see lispm-desktop-frame.el
;;   buffer: the screen's lines, faces from the cells' colours
;;
;; The buffer holds the screen only; the history stays in the module,
;; scrolled with the mouse wheel or `lispm-desktop-term-scroll-back', and copied into
;; a buffer of its own by `lispm-desktop-term-history'.  Nobody has to build
;; the module: the library the repository's workflow built for this computer
;; from the same sources is downloaded at the first start
;; (`lispm-desktop-term-download'), and kept and loaded only when its
;; SHA-256 is the one lispm-desktop-term-sums.eld pins for them, a file of
;; this repository's signed history rather than of the release.  Cargo
;; builds it only when asked to, `lispm-desktop-term-module-source' being
;; `build' (`lispm-desktop-term-build'), and again at a start that finds the
;; sources newer.  Until a module is there, terminals run in Eat as before.
;;
;; Programs may say what they are doing, working, blocked on the user,
;; done, with the Program Status Protocol (OSC 7501).  The module keeps
;; their records; a terminal's buffer holds them in
;; `lispm-desktop-term-status-records', `lispm-desktop-term-status' picks the
;; one that matters most, and `lispm-desktop-term-waiting-buffers' finds the
;; terminals waiting for the user.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'ansi-color)
(require 'lispm-desktop-core)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-frame)

(declare-function lispm-desktop-deps-ensure "lispm-desktop-deps" (feature))

;; LispM UI, whose modal kit reads the mouse a terminal is dragged with,
;; is loadable once the desktop runs; this file also loads on its own,
;; as install.sh fetches the terminals' module with it, and then makes
;; it loadable itself.
(unless (locate-library "lispm-ui-modal")
  (require 'lispm-desktop-deps)
  (lispm-desktop-deps-ensure 'lispm-ui))
(require 'lispm-ui-modal)
(require 'lispm-ui-tokens)

(declare-function lispm-desktop-term-module-init-channel "lispm-desktop-term-module" (process))
(declare-function lispm-desktop-term-module-close-channel "lispm-desktop-term-module" ())
(declare-function lispm-desktop-term-module-spawn "lispm-desktop-term-module"
                  (program args directory environment columns lines))
(declare-function lispm-desktop-term-module-id "lispm-desktop-term-module" (terminal))
(declare-function lispm-desktop-term-module-pid "lispm-desktop-term-module" (terminal))
(declare-function lispm-desktop-term-module-alive-p "lispm-desktop-term-module" (terminal))
(declare-function lispm-desktop-term-module-input "lispm-desktop-term-module" (terminal string))
(declare-function lispm-desktop-term-module-resize "lispm-desktop-term-module" (terminal columns lines))
(declare-function lispm-desktop-term-module-set-visible "lispm-desktop-term-module" (terminal visible))
(declare-function lispm-desktop-term-module-set-colors "lispm-desktop-term-module" (terminal colors))
(declare-function lispm-desktop-term-module-scroll "lispm-desktop-term-module" (terminal lines))
(declare-function lispm-desktop-term-module-modes "lispm-desktop-term-module" (terminal))
(declare-function lispm-desktop-term-module-happenings "lispm-desktop-term-module" (terminal))
(declare-function lispm-desktop-term-module-render "lispm-desktop-term-module" (terminal full))
(declare-function lispm-desktop-term-module-text "lispm-desktop-term-module" (terminal lines))
(declare-function lispm-desktop-term-module-kill "lispm-desktop-term-module" (terminal))

(defgroup lispm-desktop-term nil
  "Terminals emulated off Emacs's thread."
  :group 'lispm-desktop)

(defcustom lispm-desktop-term-enabled t
  "Non-nil runs agents and shells in lispm-desktop-term once its module is built.
nil keeps them in Eat."
  :type 'boolean
  :group 'lispm-desktop-term)

(defcustom lispm-desktop-term-module-source 'download
  "Where the terminals' module comes from.
`download', the default, downloads the library the repository's workflow
built for this computer from the same sources, and keeps and loads it
only when its SHA-256 is the one lispm-desktop-term-sums.eld pins for
them.  `build' builds it with Rust's Cargo instead, at the first start
and again at a start that finds a source newer than the library Cargo
built; nothing is downloaded then."
  :type '(choice (const :tag "Download it, checked" download)
                 (const :tag "Build it with Cargo" build))
  :group 'lispm-desktop-term)

(defcustom lispm-desktop-term-download-enabled t
  "nil builds the module with Cargo instead of downloading it.
Set `lispm-desktop-term-module-source' to `build' instead."
  :type 'boolean
  :group 'lispm-desktop-term)
(make-obsolete-variable 'lispm-desktop-term-download-enabled 'lispm-desktop-term-module-source "0.9.0")

(defcustom lispm-desktop-term-prebuilt-url
  "https://github.com/LispMachineLab/lispm-desktop/releases/download"
  "Where the prebuilt modules are.
The modules of the sources whose version is VERSION, see
`lispm-desktop-term-source-version', are under term-module-VERSION there:
liblispm_desktop_term-TARGET.dylib or .so for each Rust TARGET.  Whatever
the URL, a library is kept only when its SHA-256 is the one
lispm-desktop-term-sums.eld pins."
  :type 'string
  :group 'lispm-desktop-term)

(defconst lispm-desktop-term-source-directory
  (expand-file-name "native/lispm-desktop-term" (file-name-directory
                                                 (directory-file-name
                                                  (file-name-directory
                                                   (or load-file-name buffer-file-name)))))
  "Directory of the module's Rust sources.")

(defconst lispm-desktop-term-sums-file
  (expand-file-name "lispm-desktop-term-sums.eld" (file-name-directory (or load-file-name buffer-file-name)))
  "The file pinning the SHA-256 of the modules downloaded.
It holds a plist: :version, the version of the sources it pins, see
`lispm-desktop-term-source-version', and :modules, an alist of the SHA-256
of the library published for each Rust target.  scripts/pin-term-module.py
writes it once the workflow has published the release.")

(require 'lispm-desktop-term-loader "term/lispm-desktop-term-loader")

;;;; Terminals and their buffers

(defvar-local lispm-desktop-term--terminal nil
  "The module's terminal shown in this buffer.")

(defvar-local lispm-desktop-term--id nil
  "The id of this buffer's terminal, as the channel names it.")

(defvar-local lispm-desktop-term--size nil
  "The terminal's size as last set: (COLUMNS . LINES).")

(defvar-local lispm-desktop-term--exit-code nil
  "The exit code of the terminal's program, once it exited.")

(defvar-local lispm-desktop-term--history-pending nil
  "Non-nil if a history scroll still needs painting after program exit.")

(defvar-local lispm-desktop-term-title nil
  "The title the terminal's program last set, or nil.")

(defvar lispm-desktop-term--buffers (make-hash-table)
  "The buffer of each terminal, by id.")

(defvar lispm-desktop-term-exit-functions nil
  "Functions called with a terminal's buffer and exit code when its program
exits, as `eat-exit-hook' is for Eat.")

(defvar lispm-desktop-term-title-functions nil
  "Functions called with a terminal's buffer when its program sets a title.")

(defvar-local lispm-desktop-term-status-records nil
  "What the terminal's programs say they are doing (OSC 7501).
A list of plists (:id ID :state STATE :kind KIND :progress PROGRESS :app
APP :title TITLE :msg MSG), the program's own record, whose ID is nil,
first.  STATE is `idle', `working', `done', `blocked' or `error'; KIND,
why it is blocked, `permission', `question' or `auth'; PROGRESS a
percentage; the rest strings.  A value not reported is nil.  The texts
come from the program: show them, never interpret them.")

(defvar lispm-desktop-term-status-functions nil
  "Functions called with a terminal's buffer when its program status changes.")

(defun lispm-desktop-term-buffer-p (&optional buffer)
  "Return non-nil when BUFFER, by default the current one, is a terminal.
That is a terminal of lispm-desktop-term, not of Eat."
  (and (buffer-live-p (or buffer (current-buffer)))
       (buffer-local-value 'lispm-desktop-term--terminal (or buffer (current-buffer)))
       t))

(defun lispm-desktop-term-live-p (&optional buffer)
  "Return non-nil while BUFFER's terminal program runs."
  (when-let* ((terminal (and (lispm-desktop-term-buffer-p buffer)
                             (buffer-local-value 'lispm-desktop-term--terminal (or buffer (current-buffer))))))
    (lispm-desktop-term-module-alive-p terminal)))

(defun lispm-desktop-term-running-buffers ()
  "Return the buffers of the terminals whose programs run.
Their programs are not Emacs's processes: `process-list' leaves them out."
  (seq-filter #'lispm-desktop-term-live-p (hash-table-values lispm-desktop-term--buffers)))

(defun lispm-desktop-term-pid (&optional buffer)
  "Return the process id of BUFFER's terminal program, or nil."
  (when-let* ((terminal (and (lispm-desktop-term-buffer-p buffer)
                             (buffer-local-value 'lispm-desktop-term--terminal (or buffer (current-buffer))))))
    (lispm-desktop-term-module-pid terminal)))

(defun lispm-desktop-term-modes (&optional buffer)
  "Return the modes of BUFFER's terminal, see `lispm-desktop-term-module-modes'."
  (with-current-buffer (or buffer (current-buffer))
    (if lispm-desktop-term--terminal (lispm-desktop-term-module-modes lispm-desktop-term--terminal) 0)))

(defun lispm-desktop-term-send-string (string &optional buffer paste)
  "Send STRING to BUFFER's terminal program; PASTE sends it as pasted, in
brackets when the program asked for them."
  (with-current-buffer (or buffer (current-buffer))
    (when lispm-desktop-term--terminal
      (lispm-desktop-term-module-input
       lispm-desktop-term--terminal
       (if (and paste (/= 0 (logand 2 (lispm-desktop-term-modes))))
           (concat "\e[200~" string "\e[201~")
         string)))))

(defun lispm-desktop-term--kill-buffer ()
  "Stop the terminal's program as its buffer is killed."
  (when lispm-desktop-term--terminal
    (lispm-desktop-term-module-kill lispm-desktop-term--terminal)
    (remhash lispm-desktop-term--id lispm-desktop-term--buffers)))

;;;; Program status

(defconst lispm-desktop-term--status-order '(blocked error working done idle)
  "Program states, the one that matters most to the user first.")

(defun lispm-desktop-term-status (&optional buffer)
  "Return the program status record of BUFFER's terminal that matters most.
That is the first one blocked on the user, else failed, working, done or
idle, see `lispm-desktop-term-status-records'; nil when none was reported."
  (let ((records (and (buffer-live-p (or buffer (current-buffer)))
                      (buffer-local-value 'lispm-desktop-term-status-records
                                          (or buffer (current-buffer))))))
    (seq-some (lambda (state)
                (seq-find (lambda (record) (eq (plist-get record :state) state)) records))
              lispm-desktop-term--status-order)))

(defun lispm-desktop-term-status-label (record &optional brief)
  "Return a short label of program status RECORD, coloured by its state.
BRIEF leaves the progress out, so the label changes only with the state.
The record's message, if any, is the label's `help-echo'.  Narrow
views can use its status mark and compact wording instead."
  (let ((state (plist-get record :state))
        (progress (plist-get record :progress)))
    (propertize
     (pcase state
       ('blocked (pcase (plist-get record :kind)
                   ('permission (lispm-desktop-tr "needs approval"))
                   ('question (lispm-desktop-tr "has a question"))
                   ('auth (lispm-desktop-tr "needs sign-in"))
                   (_ (lispm-desktop-tr "blocked"))))
       ('error (lispm-desktop-tr "failed"))
       ('working (if (and progress (not brief))
                     (lispm-desktop-tr "working %d%%" progress)
                   (lispm-desktop-tr "working")))
       ('done (lispm-desktop-tr "done"))
       ('idle (lispm-desktop-tr "idle"))
       (_ (symbol-name state)))
     'face (pcase state
             ('blocked 'warning)
             ('error 'error)
             ('done '(:inherit success :weight bold))
             ('working 'success)
             (_ 'shadow))
     'lispm-desktop-status-mark (pcase state
                                  ('blocked "!")
                                  ('error "×")
                                  ((or 'working 'done) "•"))
     'lispm-desktop-status-short
     (pcase state
       ('blocked (pcase (plist-get record :kind)
                   ('permission (lispm-desktop-tr "approval"))
                   ('question (lispm-desktop-tr "question"))
                   ('auth (lispm-desktop-tr "sign-in"))))
       ('error (when (> (string-width (lispm-desktop-tr "failed")) 8)
                 (lispm-desktop-tr "Error"))))
     'help-echo (plist-get record :msg))))

;; Lists of the agents' sessions ask what a terminal's program does.
(add-hook 'lispm-agents-status-functions #'lispm-desktop-term-status)

(defun lispm-desktop-term-waiting-buffers ()
  "Return the terminals whose programs wait for the user, most urgent first:
blocked on an answer, then failed, then done.  Terminals of a state are in
`buffer-list' order."
  (let ((buffers (seq-filter #'lispm-desktop-term-buffer-p (buffer-list))))
    (seq-mapcat (lambda (state)
                  (seq-filter (lambda (buffer)
                                (eq (plist-get (lispm-desktop-term-status buffer) :state) state))
                              buffers))
                '(blocked error done))))

;;;; Colours

(defvar lispm-desktop-term--faces (make-hash-table :test #'equal)
  "Faces by cell colours and flags: (FOREGROUND BACKGROUND FLAGS).")

(defvar lispm-desktop-term--palette nil
  "The 16 colours of the theme's terminal palette, as #RRGGBB strings.")

(defun lispm-desktop-term--palette ()
  "Return the theme's 16 terminal colours, from `ansi-color'."
  (or lispm-desktop-term--palette
      (setq lispm-desktop-term--palette
            (vconcat
             (mapcar (lambda (face)
                       (let ((color (face-foreground face nil 'default)))
                         (if (and color (color-defined-p color))
                             (apply #'format "#%02x%02x%02x"
                                    (mapcar (lambda (c) (round (* 255 c)))
                                            (color-name-to-rgb color)))
                           "#808080")))
                     (append ansi-color-normal-colors-vector
                             ansi-color-bright-colors-vector nil))))))

(defun lispm-desktop-term--theme-changed (&rest _)
  "Forget the colours, so terminals take the new theme's."
  (setq lispm-desktop-term--palette nil)
  (clrhash lispm-desktop-term--faces)
  (maphash (lambda (_id buffer)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (lispm-desktop-term--tell-colors)
                 (lispm-desktop-term--render t))))
           lispm-desktop-term--buffers))

(defun lispm-desktop-term--color (code)
  "Return the colour of face CODE, see the module's `color_code', or nil."
  (cond ((< code 0) nil)
        ((< code 16) (aref (lispm-desktop-term--palette) code))
        ((< code 232)
         (let* ((i (- code 16))
                (level (lambda (v) (if (= v 0) 0 (+ 55 (* v 40))))))
           (format "#%02x%02x%02x" (funcall level (/ i 36)) (funcall level (% (/ i 6) 6))
                   (funcall level (% i 6)))))
        ((< code 256) (let ((v (+ 8 (* (- code 232) 10)))) (format "#%02x%02x%02x" v v v)))
        (t (format "#%06x" (logand code #xffffff)))))

(defun lispm-desktop-term--face (fg bg flags)
  "Return the face of a cell coloured FG on BG with FLAGS."
  (let ((key (list fg bg flags)))
    (or (gethash key lispm-desktop-term--faces)
        (puthash
         key
         (let* ((foreground (lispm-desktop-term--color fg))
                (background (lispm-desktop-term--color bg))
                (inverse (/= 0 (logand flags 8)))
                ;; Only the theme's ANSI slots collapse to monochrome.
                ;; Keep application-specified indexed and RGB pairs intact.
                (genera (and (< fg 16) (< bg 16) (or foreground background)
                             (eq (or (car custom-enabled-themes)
                                     (lispm-desktop-theme-emacs-theme))
                                 'genera))))
           (when inverse
             (setq foreground (prog1 (or background (face-background 'default nil t))
                                (setq background (or foreground (face-foreground 'default nil t))))))
           (when genera
             (let ((ink (or foreground (face-foreground
                                        (if (/= 0 (logand flags 16)) 'shadow 'default) nil t)))
                   (paper (or background (face-background 'default nil t))))
               ;; Repair the original ink, now the ground in inverse video.
               ;; The two states must remain visibly different.
               (when (< (lispm-ui-contrast-ratio ink paper) 4.5)
                 (if inverse
                     (setq background (lispm-ui-wcag-legible ink "#000000" "#ffffff"))
                   (setq foreground (lispm-ui-wcag-legible paper "#000000" "#ffffff"))))))
           `(,@(when foreground (list :foreground foreground))
             ,@(when background (list :background background))
             ,@(when (or (/= 0 (logand flags 1)) (and genera (or (= fg 1) (>= fg 8))))
                 '(:weight bold))
             ,@(when (/= 0 (logand flags 2)) '(:slant italic))
             ,@(when (or (/= 0 (logand flags 4))
                         (and genera (memq fg '(3 11)) (zerop (logand flags 64))))
                 '(:underline t))
             ,@(when (/= 0 (logand flags 64)) '(:underline (:style wave)))
             ,@(when (/= 0 (logand flags 32)) '(:strike-through t))
             ,@(when (and (/= 0 (logand flags 16)) (not foreground)) '(:inherit shadow))))
         lispm-desktop-term--faces))))

(defun lispm-desktop-term--tell-colors ()
  "Tell the terminal the colours it answers programs asking: the palette,
then the default foreground and background, by which Claude Code and
Codex choose a light or a dark look.  A program that asked to hear of it
\(DEC mode 2031) is told when the background turns from dark to light or
back, as it does with the theme; Claude Code then looks again."
  (when lispm-desktop-term--terminal
    (let ((hex (lambda (color fallback)
                 (if (and color (color-defined-p color))
                     (apply #'format "#%02x%02x%02x"
                            (mapcar (lambda (c) (round (* 255 c))) (color-name-to-rgb color)))
                   fallback))))
      (lispm-desktop-term-module-set-colors
       lispm-desktop-term--terminal
       (vconcat (lispm-desktop-term--palette)
                (list (funcall hex (face-foreground 'default nil t) "#ffffff")
                      (funcall hex (face-background 'default nil t) "#000000")))))))

;;;; Drawing

(defun lispm-desktop-term--propertize (text runs)
  "Return TEXT with the faces of RUNS, see the module's `render'."
  (let ((i 0) (n (length runs)))
    (while (< i n)
      (let ((start (aref runs i)) (end (aref runs (1+ i))))
        (when (<= end (length text))
          (put-text-property start end 'face
                             (lispm-desktop-term--face (aref runs (+ i 2)) (aref runs (+ i 3))
                                                       (aref runs (+ i 4)))
                             text)))
      (setq i (+ i 5)))
    text))

(defvar-local lispm-desktop-term--lines nil
  "How many lines the buffer holds, the screen's height when last drawn.")

(defun lispm-desktop-term--insert-exit-notice (code)
  "Append the notice for exit CODE below the terminal screen."
  (let ((inhibit-read-only t)
        (notice (if (= code 0)
                    (lispm-desktop-tr "[Process exited]")
                  (lispm-desktop-tr "[Process exited with code %d]" code))))
    (save-excursion
      (goto-char (point-max))
      (insert (propertize (concat "\n" notice) 'face 'shadow)))))

(defun lispm-desktop-term--ensure-lines (lines)
  "Make the buffer hold LINES lines, blank when it held another number.
Only the terminal writes the buffer, so the count is kept rather than
counted."
  (unless (eql lispm-desktop-term--lines lines)
    (erase-buffer)
    (insert (make-string (max 0 (1- lines)) ?\n))
    (when lispm-desktop-term--exit-code
      (lispm-desktop-term--insert-exit-notice lispm-desktop-term--exit-code))
    (setq lispm-desktop-term--lines lines)))

(defun lispm-desktop-term--render (&optional full)
  "Draw changed terminal lines, all lines when FULL, and place the cursor.
After exit keep the last screen and its notice until the user scrolls."
  (when (and lispm-desktop-term--terminal
             (or (not lispm-desktop-term--exit-code) lispm-desktop-term--history-pending))
    (pcase-let* ((`[,lines ,cursor-line ,cursor-column ,shape ,changed]
                  (lispm-desktop-term-module-render lispm-desktop-term--terminal full))
                 (inhibit-read-only t)
                 (inhibit-modification-hooks t)
                 (buffer-undo-list t))
      (save-restriction
        (widen)
        (lispm-desktop-term--ensure-lines lines)
        (let ((line 0))
          (goto-char (point-min))
          (seq-doseq (entry changed)
            (pcase-let ((`[,index ,text ,runs] entry))
              (forward-line (- index line))
              (setq line index)
              (delete-region (point) (line-end-position))
              (insert (lispm-desktop-term--propertize text runs))
              (forward-line 0))))
        (goto-char (point-min))
        ;; A cursor below the viewport includes the history offset.  Keep
        ;; point on screen so redisplay cannot scroll to or pad the notice.
        (when (< cursor-line lines)
          (forward-line cursor-line)
          (move-to-column cursor-column t))
        (setq cursor-type (pcase shape (1 'box) (2 'hbar) (3 '(bar . 2)) (4 'hollow) (_ nil))))
      (let ((point (point)))
        (dolist (window (get-buffer-window-list (current-buffer) nil t))
          (set-window-start window (point-min) t)
          (set-window-point window point)))
      (setq lispm-desktop-term--history-pending nil)
      (restore-buffer-modified-p nil))))

(defun lispm-desktop-term--happen (buffer)
  "Take in what happened in BUFFER's terminal: titles, program status,
exits, clipboard."
  (with-current-buffer buffer
    (seq-doseq (happening (lispm-desktop-term-module-happenings lispm-desktop-term--terminal))
      (pcase happening
        (`(title . ,title)
         (setq lispm-desktop-term-title title)
         (run-hook-with-args 'lispm-desktop-term-title-functions buffer)
         (force-mode-line-update))
        (`(reset-title . ,_) (setq lispm-desktop-term-title nil))
        (`(status . ,records)
         (setq lispm-desktop-term-status-records (append records nil))
         (run-hook-with-args 'lispm-desktop-term-status-functions buffer)
         (force-mode-line-update))
        (`(clipboard . ,text) (kill-new text))
        (`(exit . ,code)
         ;; Its last screen is drawn once, shown or not, and kept.
         (lispm-desktop-term--render t)
         (setq lispm-desktop-term--exit-code code)
         (lispm-desktop-term--insert-exit-notice code)
         (run-hook-with-args 'lispm-desktop-term-exit-functions buffer code))))))

;;;; The scheduler
;;
;; The module wakes Emacs through a pipe with the ids of terminals that
;; have something new: output for the shown ones, happenings for any.
;; Waking only marks them and asks the frame clock for a frame, see
;; lispm-desktop-frame.el; the frame then draws them, the selected
;; window's terminal first, until the frame's budget is spent or a key is
;; waiting, and leaves the rest to the next frame.  Terminals are the
;; clock's client `terminals', at depth 0.

(defvar lispm-desktop-term--channel nil
  "The pipe process the module wakes Emacs through.")

(defvar lispm-desktop-term--pending nil
  "Ids of terminals woken and not yet drawn.")

(defun lispm-desktop-term--channel ()
  "Return the pipe the module wakes Emacs through, made when missing."
  (or (and (process-live-p lispm-desktop-term--channel) lispm-desktop-term--channel)
      (when (featurep 'lispm-desktop-term-module)
        (let ((process (make-pipe-process :name "lispm-desktop-term" :noquery t
                                          :coding 'binary :filter #'lispm-desktop-term--wake)))
          (lispm-desktop-term-module-init-channel process)
          (add-hook 'kill-emacs-hook #'lispm-desktop-term--close-channel)
          (setq lispm-desktop-term--channel process)))))

(defun lispm-desktop-term--close-channel ()
  "Stop the module waking Emacs before Emacs exits and closes the pipe.
Writing to a closed pipe raises SIGPIPE, which ends a batch Emacs.
A module built before it could close its channel is left as it is."
  (when (fboundp 'lispm-desktop-term-module-close-channel)
    (lispm-desktop-term-module-close-channel)))

(defun lispm-desktop-term--wake (_process string)
  "Mark the terminals named in STRING, lines of ids, and schedule a frame."
  (dolist (id (split-string string "\n" t))
    (cl-pushnew (string-to-number id) lispm-desktop-term--pending))
  (lispm-desktop-term--schedule))

(defun lispm-desktop-term--schedule ()
  "Ask the frame clock for a frame drawing the woken terminals.
It comes no sooner than `lispm-desktop-frame-interval' after the last."
  (lispm-desktop-frame-request 'terminals))

(defun lispm-desktop-term--order (ids)
  "Return IDS in the order they are drawn: the selected window's first."
  (let ((selected (buffer-local-value 'lispm-desktop-term--id (window-buffer (selected-window)))))
    (if (memq selected ids) (cons selected (delq selected ids)) ids)))

(defun lispm-desktop-term--draw (deadline)
  "Draw the woken terminals until DEADLINE, a `float-time', giving way as
soon as a key is waiting; return non-nil when some are left for the next
frame.  The selected window's terminal comes first, and one terminal
shown is drawn whatever is waiting.  This is the frame clock's client
`terminals', see `lispm-desktop-frame-add-client'."
  (let ((ids (lispm-desktop-term--order (reverse lispm-desktop-term--pending)))
        (drawn 0))
    (setq lispm-desktop-term--pending nil)
    (while ids
      (if (and (> drawn 0)
               (or (> (float-time) deadline) (input-pending-p)))
          (setq lispm-desktop-term--pending (append ids lispm-desktop-term--pending)
                ids nil)
        (let ((buffer (gethash (pop ids) lispm-desktop-term--buffers)))
          (when (buffer-live-p buffer)
            ;; The last output is drawn before an exit is taken in.
            (when (get-buffer-window buffer 'visible)
              (with-current-buffer buffer
                (lispm-desktop-term--render))
              (setq drawn (1+ drawn)))
            (lispm-desktop-term--happen buffer)))))
    (and lispm-desktop-term--pending t)))

(lispm-desktop-frame-add-client 'terminals #'lispm-desktop-term--draw 0)

;;;; Showing and sizing

(defun lispm-desktop-term--window-size (window)
  "Return the terminal size WINDOW fits: (COLUMNS . LINES)."
  (with-selected-window window
    (cons (max 1 (window-max-chars-per-line window))
          (max 1 (floor (window-body-height window t) (default-line-height))))))

(defun lispm-desktop-term--follow-windows (&rest _)
  "Tell each terminal whether it is shown, and size it to its window.
A terminal shown in several windows takes the selected one's size, or
else the first's.  This runs as windows change."
  (maphash
   (lambda (_id buffer)
     (when (buffer-live-p buffer)
       (with-current-buffer buffer
         (let* ((windows (get-buffer-window-list buffer nil 'visible))
                (window (if (memq (selected-window) windows) (selected-window) (car windows))))
           (lispm-desktop-term-module-set-visible lispm-desktop-term--terminal (and window t))
           (when window
             (let ((size (lispm-desktop-term--window-size window)))
               (unless (equal size lispm-desktop-term--size)
                 (setq lispm-desktop-term--size size)
                 (lispm-desktop-term-module-resize lispm-desktop-term--terminal (car size) (cdr size)))))))))
   lispm-desktop-term--buffers))

(require 'lispm-desktop-term-keys "term/lispm-desktop-term-keys")

;;;; The mode


(define-derived-mode lispm-desktop-term-mode fundamental-mode "Term"
  "Major mode of a terminal emulated off Emacs's thread, see lispm-desktop-term.el.
\\{lispm-desktop-term-keys-mode-map}"
  (lispm-desktop-terminal-display)
  (setq-local buffer-read-only t
              scroll-margin 0
              hscroll-margin 0
              auto-hscroll-mode nil
              scroll-conservatively 101
              show-trailing-whitespace nil
              ;; Programs draw with no-break spaces; they are plain blanks.
              nobreak-char-display nil
              indicate-empty-lines nil
              cursor-in-non-selected-windows 'hollow
              indent-tabs-mode nil
              lispm-desktop-paste-function (lambda (text) (lispm-desktop-term-send-string text nil t))
              left-fringe-width 0)
  (when (fboundp 'display-line-numbers-mode)
    (display-line-numbers-mode -1))
  (add-hook 'kill-buffer-hook #'lispm-desktop-term--kill-buffer nil t)
  (lispm-desktop-term--keys-first)
  (lispm-desktop-term-keys-mode 1))

(defun lispm-desktop-term-make (name program &optional args directory)
  "Run PROGRAM with ARGS in a terminal buffer named *NAME*, in DIRECTORY or
`default-directory', with `process-environment'; return the buffer.
A buffer of that name still running is returned as it is."
  (let ((buffer (get-buffer-create (format "*%s*" name))))
    (unless (lispm-desktop-term-live-p buffer)
      (unless (lispm-desktop-term-ready-p)
        (error (lispm-desktop-tr "lispm-desktop-term is neither built nor downloaded; see `lispm-desktop-term-download'")))
      (with-current-buffer buffer
        (lispm-desktop-term-mode)
        (let* ((directory (expand-file-name (or directory default-directory)))
               (environment (append '("TERM=xterm-256color" "COLORTERM=truecolor")
                                    (seq-remove (lambda (entry)
                                                  (string-match-p "\\`\\(TERM\\|COLORTERM\\|INSIDE_EMACS\\)=" entry))
                                                process-environment)
                                    (list (format "INSIDE_EMACS=%s,lispm-desktop-term" emacs-version))))
               ;; A terminal not shown yet starts the size of the selected
               ;; window, where it most likely shows: a resize just after
               ;; starting catches some programs mid-setup.
               (window (or (get-buffer-window buffer 'visible)
                           (unless (window-minibuffer-p) (selected-window))))
               (size (if window (lispm-desktop-term--window-size window) '(80 . 24)))
               ;; Backspace sends DEL, as the terminal's erase character.
               (command (if (eq system-type 'windows-nt)
                            (cons program args)
                          (list "/bin/sh" "-c"
                                (format "stty erase '^?' 2>/dev/null; exec %s"
                                        (mapconcat #'shell-quote-argument (cons program args) " "))))))
          (setq default-directory (file-name-as-directory directory)
                lispm-desktop-term--size size
                lispm-desktop-term--exit-code nil
                lispm-desktop-term--terminal (lispm-desktop-term-module-spawn (car command) (vconcat (cdr command))
                                                                              directory (vconcat environment)
                                                                              (car size) (cdr size))
                lispm-desktop-term--id (lispm-desktop-term-module-id lispm-desktop-term--terminal))
          (puthash lispm-desktop-term--id buffer lispm-desktop-term--buffers)
          (lispm-desktop-term--tell-colors)
          (let ((inhibit-read-only t))
            (setq lispm-desktop-term--lines nil)
            (lispm-desktop-term--ensure-lines (cdr size))))))
    (lispm-desktop-term--follow-windows)
    buffer))

(defun lispm-desktop-term-kill (&optional buffer)
  "Stop BUFFER's terminal program."
  (with-current-buffer (or buffer (current-buffer))
    (when lispm-desktop-term--terminal
      (lispm-desktop-term-module-kill lispm-desktop-term--terminal))))

(declare-function eat-make "eat" (name program &optional startfile &rest switches))
(declare-function eat-term-send-string-as-yank "eat" (terminal args))
(declare-function eat-term-send-string "eat" (terminal string))
(defvar eat-terminal)

(defun lispm-desktop-terminal-make (name program &rest args)
  "Run PROGRAM with ARGS in a terminal named *NAME*; return its buffer.
It is a lispm-desktop-term once the module is built, else an Eat terminal."
  (if (lispm-desktop-term-ready-p)
      (lispm-desktop-term-make name program args)
    (require 'eat)
    (apply #'eat-make name program nil args)))

(defun lispm-desktop-terminal-live-p (buffer)
  "Return non-nil while the program of terminal BUFFER runs."
  (if (lispm-desktop-term-buffer-p buffer)
      (lispm-desktop-term-live-p buffer)
    (when-let* ((process (and (buffer-live-p buffer) (get-buffer-process buffer))))
      (process-live-p process))))

(defun lispm-desktop-terminal-paste (buffer text)
  "Paste TEXT into the program of terminal BUFFER, as pasted."
  (if (lispm-desktop-term-buffer-p buffer)
      (lispm-desktop-term-send-string text buffer t)
    (with-current-buffer buffer
      (eat-term-send-string-as-yank eat-terminal (list text)))))

(defun lispm-desktop-terminal-send (buffer text)
  "Send TEXT to the program of terminal BUFFER, as typed."
  (if (lispm-desktop-term-buffer-p buffer)
      (lispm-desktop-term-send-string text buffer)
    (with-current-buffer buffer
      (eat-term-send-string eat-terminal text))))

(defun lispm-desktop-term--title-status (buffer)
  "Return what the program of terminal BUFFER says it is doing, or nil.
This is one of `lispm-desktop-platinum-buffer-status-functions'."
  (when-let* ((record (lispm-desktop-term-status buffer)))
    (lispm-desktop-term-status-label record)))

(defun lispm-desktop-setup-term ()
  "Draw terminals as their windows change and the theme does.  The module
built for this computer from the sources there are is downloaded in the
background and checked, or built with Cargo when that is asked for, see
`lispm-desktop-term--plan'; when none is pinned for the sources and none
is there to load, it says so, terminals running in Eat."
  (add-hook 'window-buffer-change-functions #'lispm-desktop-term--follow-windows)
  (add-hook 'window-size-change-functions #'lispm-desktop-term--follow-windows)
  (add-hook 'window-selection-change-functions #'lispm-desktop-term--follow-windows)
  (add-hook 'enable-theme-functions #'lispm-desktop-term--theme-changed 90)
  ;; A terminal's title bar says what its program does, and quitting asks
  ;; before it stops the programs running.
  (add-hook 'lispm-desktop-platinum-buffer-status-functions #'lispm-desktop-term--title-status)
  (add-hook 'lispm-desktop-platinum-running-buffers-functions #'lispm-desktop-term-running-buffers)
  (when (and lispm-desktop-term-enabled (not noninteractive) (not (featurep 'lispm-desktop-term-module)))
    (pcase (lispm-desktop-term--plan)
      ('build (lispm-desktop-term-build))
      ('download (lispm-desktop-term-download))
      (_ (when (lispm-desktop-term--unpinned-p)
           (message (lispm-desktop-tr "No lispm-desktop-term is pinned for these sources (version %s), so terminals run in Eat")
                    (lispm-desktop-term-source-version)))))))

(provide 'lispm-desktop-term)
;;; lispm-desktop-term.el ends here
