;;; lispm-desktop-genera-welcome.el --- Welcome for Genera  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-genera.el.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-ui-base)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-welcome)
(require 'lispm-desktop-genera-agent "genera/lispm-desktop-genera-agent")

(defvar lispm-desktop-genera--doc-height)
(defvar lispm-desktop-genera--footer-height)
(defvar lispm-desktop-genera--listener-transcript nil
  "Recent (COMMAND . OUTPUT) entries shown in the scrollable root Listener.")
(defconst lispm-desktop-genera--transcript-limit 50
  "Maximum number of completed exchanges kept in the root Listener transcript.")
(defvar lispm-desktop-platinum-coach-mark)
(declare-function lispm-desktop-genera--look-p "lispm-desktop-genera" (&optional look))
(declare-function lispm-desktop--picture-in-use "lispm-desktop-surface" ())
(declare-function lispm-system-agent "lispm-bar" ())
(declare-function lispm-agent-working-p "lispm-core" (agent))
(declare-function lispm-desktop-agent-enabled-p "lispm-desktop" ())

(defun lispm-desktop-genera--native-root-p (&optional _window)
  "Return non-nil when the root desktop uses Genera's scrollable native buffer.
Falls back to the SVG surface when a wallpaper picture or coach mark is active."
  (and (fboundp 'lispm-desktop-genera--look-p)
       (lispm-desktop-genera--look-p)
       (not (and (fboundp 'lispm-desktop--picture-in-use)
                 (lispm-desktop--picture-in-use)))
       (not (bound-and-true-p lispm-desktop-platinum-coach-mark))))

(defun lispm-desktop-genera--output-tail (suffix width rows)
  "Fit a bounded SUFFIX of streaming output into WIDTH by ROWS.
For a one-row preview use the last logical line.  In a larger preview
only the first line can have lost its start when slicing.  Align an
unbroken fragment to its end, leaving word wrapping to the renderer."
  (let* ((lines (split-string suffix "\n"))
         (single (= rows 1))
         (fragment (if single (car (last lines)) (car lines)))
         (rest (unless single (cdr lines))))
    (if (and (not single) (string-match-p "[ \t]" fragment))
        (concat "…" suffix)
      ;; Scan the bounded suffix once.  Commit a cut only on the base
      ;; character, keeping all its trailing zero-column marks with it.
      (let ((end (length fragment)))
        (dotimes (_ (max 0 (- rows (length rest))))
          (when (> end 0)
            (let ((pos end) (start end) (left width))
              (while (and (> pos 0) (> left 0))
                (cl-decf pos)
                (let ((cols (char-width (aref fragment pos))))
                  (cl-decf left cols)
                  (when (and (> cols 0) (>= left 0))
                    (setq start pos))))
              (if (= start end)
                  ;; A single glyph may be wider than a narrow split.
                  (progn
                    (push "…" rest)
                    (setq end pos))
                (push (substring fragment start end) rest)
                (setq end start)))))
        (string-join (if single rest (cons "…" rest)) "\n")))))

(defun lispm-desktop-genera--output-slice (text width rows tail)
  "Bound TEXT for wrapping to WIDTH by ROWS, keeping the end if TAIL.
Allow extra characters for combining marks and a partial line."
  (let ((limit (* 2 (1+ rows) (1+ width))))
    (cond ((and tail (or (= rows 1) (> (length text) limit)))
           (lispm-desktop-genera--output-tail
            (substring text (max 0 (- (length text) limit))) width rows))
          ((<= (length text) limit) text)
          (t (concat (substring text 0 limit) "…")))))

(defun lispm-desktop-genera--wrap-lines (text max-cols)
  "Wrap TEXT into visual lines each at most MAX-COLS display columns wide."
  (let ((max-cols (max 1 max-cols))
        (result nil))
    (dolist (raw-line (split-string (or text "") "\n"))
      (if (<= (string-width raw-line) max-cols)
          (push raw-line result)
        (let ((rem raw-line))
          (while (> (string-width rem) max-cols)
            (let* ((chunk (truncate-string-to-width rem max-cols))
                   (len (length chunk))
                   (space-pos (let ((half (/ len 2))
                                    (pos nil)
                                    (i (1- len)))
                                (while (and (>= i half) (null pos))
                                  (when (memq (aref chunk i) '(?\s ?\t))
                                    (setq pos i))
                                  (setq i (1- i)))
                                pos))
                   ;; A single wide character may exceed a narrow pane.
                   (cut (if space-pos (1+ space-pos) (max 1 len))))
              ;; A column boundary can lie between a base and its marks.
              (while (and (< cut (length rem)) (zerop (char-width (aref rem cut))))
                (cl-incf cut))
              (push (if (zerop len) "…" (string-trim-right (substring rem 0 cut))) result)
              (setq rem (string-trim-left (substring rem cut)))))
          (when (> (length rem) 0)
            (push rem result)))))
    (or (nreverse result) '(""))))

(defun lispm-desktop-genera--lambda-uri ()
  "Return the `data:image/png;base64,...' URI of LispM's rainbow lambda logo."
  (or lispm-desktop-genera--lambda-data-uri
      (let ((file (or (and (fboundp 'lispm-ui-icon-file)
                           (ignore-errors (lispm-ui-icon-file 'lambda)))
                      (expand-file-name "icons/lispm-lambda.png" lispm-desktop-directory))))
        (when (and (stringp file) (file-readable-p file))
          (setq lispm-desktop-genera--lambda-data-uri
                (concat "data:image/png;base64,"
                        (base64-encode-string
                         (with-temp-buffer
                           (set-buffer-multibyte nil)
                           (insert-file-contents-literally file)
                           (buffer-string))
                         t)))))))

(defun lispm-desktop-genera--lambda-svg (cx y size)
  "Return SVG placing LispM's rainbow lambda logo centered at CX, Y with SIZE."
  (let ((x (- cx (/ size 2))))
    (if-let* ((uri (lispm-desktop-genera--lambda-uri)))
        (format "<image href=\"%s\" xlink:href=\"%s\" x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\" preserveAspectRatio=\"xMidYMid meet\"/>"
                uri uri x y size size)
      (lispm-desktop--nest "lispm-32" nil x y size))))

(defun lispm-desktop-genera--welcome-colors ()
  "Return (BG FG DIM CHROME) hex colors for the unified welcome page."
  (if (plist-get lispm-ui-current-palette :genera)
      (let ((bg (or (plist-get lispm-ui-current-palette :content) "#FFFFFF"))
            (fg (or (plist-get lispm-ui-current-palette :outline) "#000000")))
        (list bg fg fg bg))
    (let* ((bg (or (lispm-desktop--hex-color (plist-get lispm-ui-current-palette :content))
                   (lispm-desktop--hex-color (face-background 'default nil t))
                   "#FFFFFF"))
           (fg (or (lispm-desktop--hex-color (plist-get lispm-ui-current-palette :text))
                   (lispm-desktop--hex-color (plist-get lispm-ui-current-palette :outline))
                   (lispm-desktop--hex-color (face-foreground 'default nil t))
                   "#000000"))
           (dim (or (lispm-desktop--hex-color (plist-get lispm-ui-current-palette :dim))
                    (lispm-desktop--hex-color (plist-get lispm-ui-current-palette :muted))
                    fg))
           (chrome (or (lispm-desktop--hex-color (plist-get lispm-ui-current-palette :chrome))
                       bg)))
      (list bg fg dim chrome))))

(declare-function lispm-desktop-agent-lispm-new "lispm-desktop-lispm" (&optional role))
(declare-function lispm-desktop-eat-new "lispm-desktop-shells" ())
(declare-function lispm-desktop-guide "lispm-desktop-guide" ())
(declare-function lispm-terminal-quit "lispm-terminal" ())

(defun lispm-desktop-genera--welcome-agent-command ()
  "Return the command for the welcome page New Agent button, or nil if none."
  (if (or (not (fboundp 'lispm-desktop-agent-enabled-p))
          (lispm-desktop-agent-enabled-p))
      'lispm-desktop-agent-lispm-new
    (when-let* ((available (and (fboundp 'lispm-agents-available)
                                (lispm-agents-available)))
                (entry (seq-find (lambda (item) (not (eq (car item) 'lispm))) available)))
      (plist-get (cdr entry) :command))))

(defun lispm-desktop-genera-welcome-actions ()
  "Return the quick-action button specifications for the unified welcome page:
\((KEY LABEL COMMAND SHORTCUT) ...)."
  (let ((in-focus (bound-and-true-p lispm-terminal-mode))
        (has-focus (or (bound-and-true-p lispm-terminal-mode)
                       (and (fboundp 'lispm-desktop-lispm-terminal-available-p)
                            (lispm-desktop-lispm-terminal-available-p))))
        (agent-cmd (lispm-desktop-genera--welcome-agent-command)))
    `((file ,(lispm-desktop-tr "New File…") find-file "C-x C-f")
      (project ,(lispm-desktop-tr "Open Project…") project-switch-project "C-x p p")
      ,@(when agent-cmd
          `((agent ,(lispm-desktop-tr "New Agent") ,agent-cmd
                   ,(if (eq agent-cmd 'lispm-desktop-agent-lispm-new)
                        "C-c a l"
                      (when-let* ((keys (where-is-internal agent-cmd nil t)))
                        (key-description keys))))))
      (terminal ,(lispm-desktop-tr "New Terminal") lispm-desktop-eat-new "C-c t")
      ,@(when has-focus
          `((focus ,(if in-focus
                        (lispm-desktop-tr "Leave Focus Mode")
                      (lispm-desktop-tr "Focus Mode"))
                   ,(if in-focus 'lispm-terminal-quit 'lispm-desktop-apps-focus-mode)
                   ,(if in-focus "C-c C-q" "C-c T"))))
      (guide ,(lispm-desktop-tr "LispM Guide") lispm-desktop-guide "C-c ?"))))

(defun lispm-desktop-genera--svg-buttons (cx y col-w actions focused bg fg chrome)
  "Return (SVG . HEIGHT) for ACTIONS in a centered grid at CX, Y within COL-W.
Also populates buffer-local `lispm-desktop-genera--welcome-hits'."
  (setq lispm-desktop-genera--welcome-hits nil)
  (let* ((cols (cond ((>= col-w 440) 3) ((>= col-w 300) 2) (t 1)))
         (gap-x 10)
         (gap-y 8)
         (btn-h 24)
         (grid-w (min col-w (if (= cols 3) 500 360)))
         (btn-w (/ (- grid-w (* (1- cols) gap-x)) cols))
         (actual-w (+ (* cols btn-w) (* (1- cols) gap-x)))
         (start-x (- cx (/ actual-w 2)))
         (rows (/ (+ (length actions) (1- cols)) cols))
         (idx 0)
         (parts nil))
    (pcase-dolist (`(,key ,label ,_cmd ,shortcut) actions)
      (let* ((r (/ idx cols))
             (c (% idx cols))
             (bx (+ start-x (* c (+ btn-w gap-x))))
             (by (+ y (* r (+ btn-h gap-y))))
             (caption (if shortcut (format "%s (%s)" label shortcut) label))
             (text (if (> (* 6 (string-width caption)) (- btn-w 8))
                       (truncate-string-to-width label (max 1 (/ (- btn-w 8) 6)) nil nil "…")
                     caption))
             (is-focused (eq key focused)))
        (push (list key bx by btn-w btn-h) lispm-desktop-genera--welcome-hits)
        (push (concat
               (format "<rect x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\" rx=\"3\" fill=\"%s\" stroke=\"%s\" stroke-width=\"1\"/>"
                       (1+ bx) (1+ by) btn-w btn-h fg fg)
               (format "<rect x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\" rx=\"3\" fill=\"%s\" stroke=\"%s\" stroke-width=\"%d\"/>"
                       bx by btn-w btn-h (if is-focused fg chrome) fg (if is-focused 2 1))
               (format "<text x=\"%d\" y=\"%d\" text-anchor=\"middle\" font-family=\"Helvetica, Geneva, sans-serif\" font-size=\"10\" font-weight=\"bold\" fill=\"%s\">%s</text>"
                       (+ bx (/ btn-w 2)) (+ by 16) (if is-focused bg fg)
                       (lispm-desktop-genera--xml-escape text)))
              parts)
        (setq idx (1+ idx))))
    (setq lispm-desktop-genera--welcome-hits (nreverse lispm-desktop-genera--welcome-hits))
    (cons (apply #'concat (nreverse parts))
          (if (> rows 0) (+ (* rows btn-h) (* (1- rows) gap-y)) 0))))

(defvar-local lispm-desktop-genera--welcome-output-truncated-p t
  "Non-nil unless the last Listener SVG could show the entire result.")

(defun lispm-desktop-genera--welcome-prompt-svg (width height col-x col-w cur-y max-y max-chars output fg root)
  "Return (TOP . SVG) for the Listener output and `Command: █' at CUR-Y.
On the ROOT screen shift TOP up when more rows fit above the prompt."
  (let* ((line-h 17)
         ;; The first glyph starts 11 pixels above its baseline.  Leave
         ;; the same 16-pixel top inset as the logo when space permits.
         (first-y (if root (min cur-y 27) cur-y))
         (bottom (+ max-y 4))
         (avail (max 1 (min 12 (/ (- bottom first-y) line-h))))
         (streaming (and (not (lispm-desktop-genera--approval-token))
                         lispm-desktop-genera--listener-ai-active
                         (fboundp 'lispm-system-agent)
                         (fboundp 'lispm-agent-working-p)
                         (ignore-errors (lispm-agent-working-p (lispm-system-agent)))))
         (wrapped-out (lispm-desktop-genera--wrap-listener-output
                       output max-chars avail streaming))
         (vis-lines
          (cond
           ((<= (length wrapped-out) avail) wrapped-out)
           ((= avail 1)
            (list (concat (truncate-string-to-width (car wrapped-out) (1- max-chars)) "…")))
           (streaming
            (cons "…" (last wrapped-out (1- avail))))
           (t
            (append (seq-take wrapped-out (1- avail))
                    (list (concat (truncate-string-to-width
                                   (nth (1- avail) wrapped-out)
                                   (max 0 (- max-chars 2)))
                                  "…"))))))
         (n-lines (max 1 (length vis-lines)))
         (cur-y (max first-y (min cur-y (- bottom (* n-lines line-h)))))
         (prompt-y (+ cur-y 8 (* n-lines line-h)))
         (in-raw (or lispm-desktop-genera--listener-input ""))
         (work-raw (or lispm-desktop-genera--listener-working-text ""))
         (in-max (max 1 (- max-chars 10)))
         (work-str (if (> (string-width work-raw) in-max)
                       (truncate-string-to-width work-raw (max 1 (1- in-max)) nil nil "…")
                     work-raw))
         (rem-max (max 0 (- in-max (string-width work-str))))
         (in-str (cond
                  ((<= (string-width in-raw) rem-max) in-raw)
                  ((<= rem-max 1) "")
                  (t
                   (let ((rev (reverse (string-to-list in-raw)))
                         (acc nil)
                         (w 0))
                     (while (and rev (<= (+ w (char-width (car rev))) (1- rem-max)))
                       (setq w (+ w (char-width (car rev))))
                       (push (pop rev) acc))
                     (concat "…" (concat acc))))))
         (idx 0)
         (out-svgs nil))
    (when (or (< width 160) (> (+ cur-y (* n-lines line-h)) bottom))
      (setq lispm-desktop-genera--welcome-output-truncated-p t))
    (dolist (ol vis-lines)
      (push (format "<text x=\"%d\" y=\"%d\" font-family=\"Menlo, Monaco, monospace\" font-size=\"12\" fill=\"%s\">%s</text>"
                    col-x (+ cur-y 2 (* idx line-h)) fg
                    (lispm-desktop-genera--xml-escape ol))
            out-svgs)
      (setq idx (1+ idx)))
    (setq lispm-desktop-genera--welcome-hits
          (append lispm-desktop-genera--welcome-hits
                  (list (list 'command col-x (- cur-y 10) col-w (+ (* n-lines line-h) 24)))))
    ;; The SVG prompt and its preceding result have fixed baselines.
    ;; Grow a tall native input row downward, keeping that result intact.
    (let* ((cur-px (min (max 1 (+ col-x (* 6 (+ 9 (string-width in-str)))))
                        (max 1 (- width 16))))
           (cur-py (min (max 1 (- prompt-y 15))
                        (max 1 (- height 2)))))
      (setq lispm-desktop-genera--welcome-cursor-xy (cons cur-px cur-py)))
    (cons cur-y
          (concat
           (apply #'concat (nreverse out-svgs))
           (format "<text x=\"%d\" y=\"%d\" font-family=\"Menlo, Monaco, monospace\" font-size=\"10\" fill=\"%s\">Command: %s%s█</text>"
                   col-x prompt-y fg
                   (lispm-desktop-genera--xml-escape in-str)
                   (if (string-empty-p work-str)
                       ""
                     (format "<tspan text-decoration=\"underline\">%s</tspan>"
                             (lispm-desktop-genera--xml-escape work-str))))))))

(defun lispm-desktop-genera--welcome-chrome-svg (width height doc-y pane-b bar-y label-y genera-chrome bg fg dim)
  "Render the background, hatch pattern, outer frame, and hatched scroll bars."
  (concat
   "<defs><pattern id=\"genera-hatch\" width=\"4\" height=\"4\" patternUnits=\"userSpaceOnUse\">"
   (format "<rect width=\"4\" height=\"4\" fill=\"%s\"/>" bg)
   (format "<path d=\"M-1,1 l2,-2 M0,4 l4,-4 M3,5 l2,-2\" stroke=\"%s\" stroke-width=\"1\"/>" fg)
   "</pattern></defs>"
   (format "<rect width=\"%d\" height=\"%d\" fill=\"%s\"/>" width height bg)
   (if genera-chrome
       (concat
        ;; Double-rule outer Dynamic Windows screen frame (3px + 2px gap + 1px).
        (format "<rect x=\"1.5\" y=\"1.5\" width=\"%d\" height=\"%d\" fill=\"none\" stroke=\"%s\" stroke-width=\"3\"/>"
                (max 0 (- width 3)) (max 0 (- doc-y 3)) fg)
        (format "<rect x=\"5.5\" y=\"5.5\" width=\"%d\" height=\"%d\" fill=\"none\" stroke=\"%s\" stroke-width=\"1\"/>"
                (max 0 (- width 11)) (max 0 (- pane-b 6)) fg)
        ;; Left 1-bit vertical scroll bar with empty square end-boxes and 45-degree diagonal hatch.
        (when (> pane-b 80)
          (concat
           (format "<rect x=\"18.5\" y=\"20.5\" width=\"7\" height=\"%d\" fill=\"url(#genera-hatch)\" stroke=\"%s\" stroke-width=\"1\"/>"
                   (- pane-b 48) fg)
           (format "<rect x=\"18.5\" y=\"20.5\" width=\"7\" height=\"7\" fill=\"%s\" stroke=\"%s\" stroke-width=\"1\"/>"
                   bg fg)
           (format "<rect x=\"18.5\" y=\"%d.5\" width=\"7\" height=\"7\" fill=\"%s\" stroke=\"%s\" stroke-width=\"1\"/>"
                   (- pane-b 35) bg fg)))
        ;; Bottom italic "Dynamic Lisp Listener 1" label and horizontal 45-degree diagonal-hatched scroll bar beside it.
        (when (and (> width 300) (> pane-b 100))
          (concat
           (format "<text x=\"34\" y=\"%d\" font-family=\"Helvetica, Geneva, sans-serif\" font-size=\"12\" font-style=\"italic\" fill=\"%s\">Dynamic Lisp Listener 1</text>"
                   label-y fg)
           (when (> width 360)
             (concat
              (format "<rect x=\"188.5\" y=\"%d.5\" width=\"%d\" height=\"7\" fill=\"url(#genera-hatch)\" stroke=\"%s\" stroke-width=\"1\"/>"
                      bar-y (- width 214) fg)
              (format "<rect x=\"188.5\" y=\"%d.5\" width=\"7\" height=\"7\" fill=\"%s\" stroke=\"%s\" stroke-width=\"1\"/>"
                      bar-y bg fg)
              (format "<rect x=\"%d.5\" y=\"%d.5\" width=\"7\" height=\"7\" fill=\"%s\" stroke=\"%s\" stroke-width=\"1\"/>"
                      (- width 33) bar-y bg fg))))))
     (format "<rect x=\"8.5\" y=\"8.5\" width=\"%d\" height=\"%d\" rx=\"4\" fill=\"none\" stroke=\"%s\" stroke-width=\"1\" stroke-opacity=\"0.35\"/>"
             (max 0 (- width 17)) (max 0 (- height 17)) dim))))

(defun lispm-desktop-genera--welcome-herald-svg (cx logo-y size top-y fg pane-label)
  "Center the title at CX, TOP-Y in FG and an optional SIZE logo at LOGO-Y.
Omit the subtitle when the screen already carries a PANE-LABEL."
  (concat
   (when logo-y (lispm-desktop-genera--lambda-svg cx logo-y size))
   (format "<text x=\"%d\" y=\"%d\" text-anchor=\"middle\" font-family=\"Helvetica, Geneva, sans-serif\" font-size=\"20\" font-weight=\"bold\" font-style=\"italic\" fill=\"%s\">LispM Desktop™</text>"
           cx top-y fg)
   (unless pane-label
     (format "<text x=\"%d\" y=\"%d\" text-anchor=\"middle\" font-family=\"Helvetica, Geneva, sans-serif\" font-size=\"13\" fill=\"%s\">Dynamic Lisp Listener 1</text>"
             cx (+ top-y 23) fg))))

(defun lispm-desktop-genera--desktop-footer (window)
  "Return the height reserved below floating apps on desktop WINDOW.
When the native scrollable Listener is active, the bottom chrome already lives
in `mode-line-format' outside `window-inside-pixel-edges', so no extra pixels
are subtracted.  For the legacy SVG canvas, reserve the footer above Who-Line."
  (let ((buffer (window-buffer window)))
    (when (eq buffer (get-buffer lispm-desktop-buffer-name))
      (cond
       ((and (> (buffer-size buffer) 0)
             (with-current-buffer buffer
               (get-text-property (point-min) 'lispm-desktop-native-root)))
        0)
       ((buffer-local-value 'lispm-desktop-genera--welcome-cursor-xy buffer)
        (1+ lispm-desktop-genera--footer-height))
       (t 0)))))

(defun lispm-desktop-genera--header-chrome ()
  "Return the fixed top double-rule frame SVG for Genera's root `header-line'."
  (when (and (display-images-p) (lispm-desktop-genera--native-root-p))
    (pcase-let* ((`(,bg ,fg . ,_) (lispm-desktop-genera--welcome-colors))
                 (width (max 32 (window-pixel-width)))
                 (svg (concat
                       (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"6\" viewBox=\"0 0 %d 6\">"
                               width width)
                       (format "<rect width=\"%d\" height=\"6\" fill=\"%s\"/>" width bg)
                       (format "<rect x=\"0\" y=\"0\" width=\"%d\" height=\"3\" fill=\"%s\"/>" width fg)
                       (format "<rect x=\"0\" y=\"0\" width=\"2\" height=\"6\" fill=\"%s\"/>" fg)
                       (format "<rect x=\"%d\" y=\"0\" width=\"2\" height=\"6\" fill=\"%s\"/>"
                               (- width 2) fg)
                       (format "<rect x=\"4\" y=\"5\" width=\"%d\" height=\"1\" fill=\"%s\"/>"
                               (max 0 (- width 8)) fg)
                       "</svg>")))
      (propertize " " 'display (create-image svg 'svg t :scale 1 :ascent 'center)))))

(defun lispm-desktop-genera--bottom-chrome-svg (width who-text)
  "Return the fixed bottom Genera chrome SVG of WIDTH pixels with WHO-TEXT.
Stacks the `Dynamic Lisp Listener 1' pane bar, the 2-line inverse-video
Mouse Documentation Line, and the white-ground Who-Line in one non-scrolling
mode-line image."
  (pcase-let* ((`(,bg ,fg . ,_) (lispm-desktop-genera--welcome-colors))
               (width (max 64 width))
               (pane-h 26)
               (doc-h lispm-desktop-genera--doc-height)
               (who-h 22)
               (total-h (+ pane-h doc-h who-h))
               (who-y (+ pane-h doc-h))
               (bar-y 11)
               (label-y 18))
    (concat
     (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"%d\" viewBox=\"0 0 %d %d\">"
             width total-h width total-h)
     "<defs><pattern id=\"genera-hatch\" width=\"4\" height=\"4\" patternUnits=\"userSpaceOnUse\">"
     (format "<rect width=\"4\" height=\"4\" fill=\"%s\"/>" bg)
     (format "<path d=\"M-1,1 l2,-2 M0,4 l4,-4 M3,5 l2,-2\" stroke=\"%s\" stroke-width=\"1\"/>" fg)
     "</pattern></defs>"
     (format "<rect width=\"%d\" height=\"%d\" fill=\"%s\"/>" width total-h bg)
     (format "<rect x=\"0\" y=\"0\" width=\"2\" height=\"%d\" fill=\"%s\"/>" pane-h fg)
     (format "<rect x=\"%d\" y=\"0\" width=\"2\" height=\"%d\" fill=\"%s\"/>"
             (- width 2) pane-h fg)
     (format "<rect x=\"4\" y=\"0\" width=\"%d\" height=\"1\" fill=\"%s\"/>"
             (max 0 (- width 8)) fg)
     (when (> width 300)
       (concat
        (format "<text x=\"24\" y=\"%d\" font-family=\"Helvetica, Geneva, sans-serif\" font-size=\"12\" font-style=\"italic\" fill=\"%s\">Dynamic Lisp Listener 1</text>"
                label-y fg)
        (when (> width 360)
          (concat
           (format "<rect x=\"178.5\" y=\"%d.5\" width=\"%d\" height=\"7\" fill=\"url(#genera-hatch)\" stroke=\"%s\" stroke-width=\"1\"/>"
                   bar-y (- width 204) fg)
           (format "<rect x=\"178.5\" y=\"%d.5\" width=\"7\" height=\"7\" fill=\"%s\" stroke=\"%s\" stroke-width=\"1\"/>"
                   bar-y bg fg)
           (format "<rect x=\"%d.5\" y=\"%d.5\" width=\"7\" height=\"7\" fill=\"%s\" stroke=\"%s\" stroke-width=\"1\"/>"
                   (- width 33) bar-y bg fg)))))
     (format "<rect x=\"0\" y=\"%d\" width=\"%d\" height=\"3\" fill=\"%s\"/>"
             (- pane-h 3) width fg)
     (lispm-desktop-genera--welcome-doc-line-svg width pane-h doc-h bg fg)
     (format "<rect x=\"0\" y=\"%d\" width=\"%d\" height=\"%d\" fill=\"%s\"/>"
             who-y width who-h bg)
     (format "<rect x=\"0\" y=\"%d\" width=\"%d\" height=\"1\" fill=\"%s\"/>"
             who-y width fg)
     (format "<text x=\"8\" y=\"%d\" xml:space=\"preserve\" font-family=\"Menlo, Monaco, monospace\" font-size=\"11\" fill=\"%s\">%s</text>"
             (+ who-y 15) fg (lispm-desktop-genera--xml-escape who-text))
     "</svg>")))

(defun lispm-desktop-genera--doc-hints (columns &rest hints)
  "Fit complete HINTS in COLUMNS, keeping the most important first."
  (let ((line ""))
    (dolist (hint hints)
      (let ((next (if (string-empty-p line) hint (concat line "   " hint))))
        (when (<= (string-width next) columns)
          (setq line next))))
    line))

(defun lispm-desktop-genera--welcome-doc-line-svg (width doc-y doc-h bg fg)
  "Render the bottom 2-line inverse-video Mouse Documentation Line."
  (let* ((columns (/ (max 0 (- width 20)) 8))
         (mouse (lispm-desktop-genera--doc-hints
                 columns (concat "Mouse-R: " (lispm-desktop-tr "LispM System Menu"))
                 (concat "Mouse-L: " (lispm-desktop-tr "Command Processor"))))
         (keys (lispm-desktop-genera--doc-hints
                columns (concat "RET " (lispm-desktop-tr "Run command"))
                (concat "C-c T " (lispm-desktop-tr "Focus Mode"))
                (concat "C-c ? " (lispm-desktop-tr "LispM Guide"))))
         (row "<text x=\"10\" y=\"%d\" xml:space=\"preserve\" font-family=\"Menlo, Monaco, monospace\" font-size=\"11\" font-weight=\"bold\" fill=\"%s\">%s</text>"))
    (concat
     (format "<rect x=\"0\" y=\"%d\" width=\"%d\" height=\"%d\" fill=\"%s\"/>"
             doc-y width doc-h fg)
     (format row (+ doc-y 14) bg (lispm-desktop-genera--xml-escape mouse))
     (format row (+ doc-y 30) bg (lispm-desktop-genera--xml-escape keys)))))

(defun lispm-desktop-genera--display-output (raw)
  "Replace the initial RAW status with a localized hint."
  (cond
   ((not (equal raw "Ready.")) raw)
   ((lispm-desktop-genera-agent-ready-p)
    (lispm-desktop-tr "Type a command, a Lisp form or a question and press Return."))
   (t (lispm-desktop-tr "Type a command or Lisp form and press Return."))))

(defun lispm-desktop-genera--wrap-listener-output (output width rows streaming)
  "Wrap OUTPUT for WIDTH by ROWS, keeping the tail when STREAMING."
  ;; The first newline can lie beyond the part worth wrapping.
  (let* ((wrap (or lispm-desktop-genera--listener-ai-active (string-search "\n" output)))
         (slice (lispm-desktop-genera--output-slice output width rows streaming))
         (lines (if wrap (lispm-desktop-genera--wrap-lines slice width)
                  (list (truncate-string-to-width slice width nil nil "…")))))
    (setq lispm-desktop-genera--welcome-output-truncated-p
          (or (not (equal output slice)) (> (length lines) rows)
              (and (not wrap) (not (equal slice (car lines))))))
    lines))

(defun lispm-desktop-genera-welcome-svg (width height &optional standalone focused)
  "Return the unified LispM × GNU Emacs welcome screen SVG for WIDTH by HEIGHT.
When STANDALONE is non-nil, return a
complete `<svg>...</svg>' document with interactive quick-action buttons;
when nil (as in `lispm-desktop--background' on Genera), return the inner SVG
elements including the bottom 2-line Mouse Documentation Line."
  (pcase-let* ((`(,bg ,fg ,dim ,chrome) (lispm-desktop-genera--welcome-colors))
               (genera-chrome (or (not standalone)
                                  (plist-get lispm-ui-current-palette :genera)))
               (cx (/ width 2))
               (doc-h (if standalone 0 lispm-desktop-genera--doc-height))
               (doc-y (max 0 (- height doc-h)))
               (pane-b (max 20 (- doc-y (if genera-chrome 4 12))))
               (bar-y (max 20 (- pane-b 18)))
               (label-y (max 20 (- pane-b 11)))
               (col-w (min 560 (max 1 (- width (if genera-chrome 68 36)))))
               (col-x (- cx (/ col-w 2)))
               ;; Budget the native row before wrapping the result.  Otherwise
               ;; a new line can change the prompt back into a tiny SVG.
               (max-y (if standalone (- height 18)
                        (- height lispm-desktop-genera--footer-height
                           (max 20 (frame-char-height)))))
               (logo-size (cond ((> pane-b 620) 42)
                                ((> pane-b 420) 34)
                                (t 28)))
               (compact (and standalone (or (< col-w 300) (< max-y 210))))
               ;; On the root screen the Listener owns the first third.
               ;; The title and logo use the remaining space above it.
               (output-y (min (/ (+ max-y 80) 3) (+ 132 (/ max-y 6))))
               (title-y (+ 18 logo-size 26))
               (cur-y (cond (compact 24) (standalone (+ title-y 46)) (t output-y)))
               (buttons-svg nil))
    (setq lispm-desktop-genera--welcome-hits nil
          lispm-desktop-genera--welcome-cursor-xy nil)
    ;; Reserve room for the prompt below the standalone action grid.
    (when (and standalone (<= (+ cur-y 56) max-y))
      (let ((res (lispm-desktop-genera--svg-buttons
                  cx cur-y col-w (lispm-desktop-genera-welcome-actions)
                  focused bg fg chrome)))
        (if (<= (+ cur-y (cdr res) 42) max-y)
            (setq buttons-svg (car res)
                  cur-y (+ cur-y (cdr res) 18))
          (setq lispm-desktop-genera--welcome-hits nil))))
    ;; The input must remain on screen even when the reply is long.
    (pcase-let* ((max-chars (max 2 (/ (- col-w 12) 7)))
                 (out-raw (or lispm-desktop-genera--listener-output "Ready."))
                 (output (lispm-desktop-genera--display-output out-raw))
                 (`(,actual-y . ,prompt-svg)
                  (lispm-desktop-genera--welcome-prompt-svg
                   width height col-x col-w (max 12 (min cur-y (- max-y 26)))
                   max-y max-chars output fg (not standalone)))
                 (top-y (if standalone title-y (- actual-y 34)))
                 (logo-y (- top-y logo-size 26))
                 (body
                  (concat
                   (lispm-desktop-genera--welcome-chrome-svg
                    width height doc-y pane-b bar-y label-y genera-chrome bg fg dim)
                   (when (and (not compact) (>= col-w 200) (>= top-y 36))
                     (lispm-desktop-genera--welcome-herald-svg
                      cx (and (>= logo-y 16) logo-y) logo-size top-y fg genera-chrome))
                   buttons-svg prompt-svg
                   (unless standalone
                     (lispm-desktop-genera--welcome-doc-line-svg width doc-y doc-h bg fg)))))
      (if standalone
          (concat
           (format "<svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" width=\"%d\" height=\"%d\" viewBox=\"0 0 %d %d\">"
                   width height width height)
           body "</svg>")
        body))))

(defun lispm-desktop-genera--lambda-text-lines (large bg)
  "Return LispM's Futura-style rainbow lambda logo as block-character lines on BG.
Uses 8x16 when LARGE is non-nil, else 4x8."
  (if large
      (mapcar (pcase-lambda (`(,line ,color))
                (propertize line 'face `(:foreground ,color :background ,bg :weight bold)))
              '(("   █████▄       " "#48c22e")
                ("    ▀█████▄     " "#fdb813")
                ("      ▀█████▄   " "#f58220")
                ("      ▄███████  " "#ee312f")
                ("     ▄███▀ ████ " "#ee312f")
                ("    ▄███▀   ████" "#92278f")
                ("   ▄███▀     ███" "#92278f")
                ("  ████▀      ▐██" "#00aeef")))
    (mapcar (pcase-lambda (`(,line ,color))
              (propertize line 'face `(:foreground ,color :background ,bg :weight bold)))
            '((" ▀██▄   " "#48c22e")
              ("   ███▄ " "#f58220")
              ("  ▄█▀██▄" "#ee312f")
              (" ██▀  ██" "#00aeef")))))

(defun lispm-desktop-genera--action-caption (label shortcut width)
  "Fit LABEL in WIDTH columns, showing SHORTCUT at right if it fits."
  (let* ((pad (if (>= width 12) 2 0))
         (inside (- width (* 2 pad)))
         (name (truncate-string-to-width label inside nil nil "…"))
         (room (- inside (string-width name)))
         (hint (if (and shortcut (<= (+ 2 (string-width shortcut)) room))
                   shortcut ""))
         (edge (make-string pad ?\s)))
    (concat edge name (make-string (max 0 (- room (string-width hint))) ?\s)
            (propertize hint 'face '(:weight normal)) edge)))

(defun lispm-desktop-genera-run-action (key)
  "Run the current action for KEY, respecting file prompt preferences."
  (when-let* ((spec (assq key (lispm-desktop-genera-welcome-actions)))
              (command (nth 2 spec)))
    (let ((run (lambda ()
                 (if (commandp command) (call-interactively command)
                   (funcall command)))))
      (if (eq key 'file)
          (lispm-ui-without-gui-action (funcall run))
        (let ((lispm-ui-in-gui-action t)) (funcall run))))))

(defun lispm-desktop-genera--text-button (action width focused colors)
  "Draw ACTION in WIDTH columns with COLORS and the FOCUSED key highlighted."
  (pcase-let* ((`(,key ,label ,_ ,shortcut) action)
               (`(,bg ,fg ,_ ,chrome) colors)
               (active `(:foreground ,bg :background ,fg :weight bold))
               (normal `(:foreground ,fg :background ,chrome :weight bold
                         :box (:line-width (-1 . -1) :color ,fg)))
               (caption (lispm-desktop-genera--action-caption label shortcut width)))
    (unless (derived-mode-p 'lispm-desktop-editor-splash-mode)
      (let ((map (make-sparse-keymap))
            (run (lambda () (interactive) (lispm-desktop-genera-run-action key))))
        (keymap-set map "<down-mouse-1>" #'ignore)
        (keymap-set map "<mouse-1>" run)
        (keymap-set map "RET" run)
        (put-text-property 0 (length caption) 'keymap map caption)))
    (add-face-text-property 0 (length caption) (if (eq key focused) active normal) t caption)
    (propertize caption
                'mouse-face active 'pointer 'hand
                'lispm-ui-label label
                'lispm-desktop-welcome-action key
                'help-echo (if shortcut (format "%s (%s)" label shortcut) label))))

(defun lispm-desktop-genera--welcome-button-rows (actions width height focused colors)
  "Arrange ACTIONS in WIDTH by HEIGHT with FOCUSED and COLORS applied."
  (let* ((cols (if (>= width 54) 2 1))
         (cell (/ (- width (* 2 (1- cols))) cols))
         (groups (seq-partition actions cols))
         (gap (>= height (+ 10 (* 2 (length groups)))))
         rows)
    (dolist (group groups)
      (when (and gap rows) (push "" rows))
      (push (mapconcat (lambda (action)
                         (lispm-desktop-genera--text-button action cell focused colors))
                       group "  ") rows))
    (nreverse rows)))

(defun lispm-desktop-genera--welcome-logo (win)
  "Return a centered, three-line lambda image when WIN supports it."
  (let ((file (expand-file-name "icons/lispm-lambda.png" lispm-desktop-directory)))
    (when (and (display-images-p (window-frame win))
               (image-type-available-p 'png) (file-readable-p file))
      (let* ((size (* 3 (frame-char-height (window-frame win))))
             (offset (max 0 (/ (- (window-body-width win t) size) 2))))
        (concat (propertize " " 'display `(space :width (,offset)))
                (propertize " " 'display (create-image file 'png nil :width size :height size
                                                       :scale 1 :ascent 100)))))))

(defun lispm-desktop-genera--welcome-input (width &optional content-width inactive)
  "Fit command and IME composition to CONTENT-WIDTH centered in WIDTH.
Keep a stable edit anchor but hide the block cursor when INACTIVE."
  (pcase-let* ((`(,bg ,fg . ,_) (lispm-desktop-genera--welcome-colors))
               (cols (max 1 (min (or content-width 62) (- width 4))))
               (left (max 0 (/ (- width cols) 2)))
               (prefix (cond ((>= cols 18) (lispm-desktop-tr "Command: %s" ""))
                             ((>= cols 5) "> ") (t "")))
               (room (max 0 (- cols (string-width prefix) 1)))
               (input (concat lispm-desktop-genera--listener-input
                              (propertize (or lispm-desktop-genera--listener-working-text "")
                                          'face 'underline)))
               (text (replace-regexp-in-string "[\t\r\n]" " " input))
               (size (string-width text))
               (tail (cond ((<= size room) text)
                           ((< room 2) "")
                           (t (concat "…" (truncate-string-to-width
                                           text size (1+ (- size room)))))))
               (line (concat prefix tail
                             (propertize (if inactive " " "█") 'lispm-desktop-welcome-cursor t))))
    (add-face-text-property 0 (length line)
                            `(:foreground ,fg :background ,bg :weight bold) t line)
    (concat (make-string left ?\s)
            (propertize line 'lispm-desktop-welcome-action 'command))))

(defun lispm-desktop-genera--welcome-output (width rows)
  "Return up to ROWS of Listener output fitted to WIDTH."
  (when (> rows 0)
    (let* ((raw (or lispm-desktop-genera--listener-output ""))
           (token (lispm-desktop-genera--approval-token))
           (tail (and (not token) lispm-desktop-genera--listener-ai-active))
           (slice (lispm-desktop-genera--output-slice
                   (lispm-desktop-genera--display-output raw) width rows tail))
           (lines (lispm-desktop-genera--wrap-lines slice width)))
      (cond ((and token (equal slice raw) (<= (length lines) rows)
                  (cl-every (lambda (line) (<= (string-width line) width)) lines))
             (mapcar (lambda (s) (propertize s 'lispm-listener-approval token)) lines))
            ((<= (length lines) rows) lines)
            (tail (last lines rows))
            (t (append (seq-take lines (1- rows))
                       (list (concat (truncate-string-to-width
                                      (nth (1- rows) lines) (1- width)) "…"))))))))

(defun lispm-desktop-genera-welcome-text (width height &optional focused logo)
  "Lay out FOCUSED actions and native Listener text in WIDTH by HEIGHT.
LOGO, when supplied, replaces the text logo on graphical displays."
  (pcase-let* ((`(,bg ,fg ,dim ,chrome) (lispm-desktop-genera--welcome-colors))
               (cols (max 1 (min 62 (- width 4))))
               (body `(:foreground ,fg :background ,bg))
               (title `(:foreground ,fg :background ,bg :weight bold
                        :height ,(if (and logo (>= cols 25)) 1.4 1.0)))
               (sub `(:foreground ,dim :background ,bg))
               (center (lambda (str &optional face)
                         (let ((line (truncate-string-to-width str cols)))
                           (concat (make-string (max 0 (/ (- width (string-width line)) 2)) ?\s)
                                   (if face (propertize line 'face face) line)))))
               (actions (lispm-desktop-genera-welcome-actions))
               (images (lispm-desktop-welcome-image-rows actions width height focused))
               (buttons (or images
                            (mapcar center (lispm-desktop-genera--welcome-button-rows
                                            actions cols height focused (list bg fg dim chrome)))))
               (height (if images
                           (- height (max 0 (- (ceiling (* (length images) (+ 6 lispm-ui-button-height))
                                                       (frame-char-height))
                                              (length images))))
                         height))
               (space (- height (length buttons)))
               (header (when (>= space 6)
                         (list (concat
                                (make-string (max 0 (/ (- width (if (and logo (>= cols 25))
                                                                      20 14)) 2)) ?\s)
                                (propertize "LispM Desktop™" 'face title)) "")))
               (brand (when (and (>= cols 16) (>= space 13))
                        (if logo (list logo "")
                          (mapcar center (lispm-desktop-genera--lambda-text-lines nil bg)))))
               (label (when (and (>= cols 24) (>= space 8))
                        (list (funcall center "Dynamic Lisp Listener 1" sub) "")))
               (before (append brand header label))
               (after (append (cond ((>= space 13) '("" ""))
                                    ((>= space 4) '(""))) buttons))
               ;; The image spans three lines.  The text logo already
               ;; contributes its full height to BEFORE.  Always keep
               ;; the result next to the prompt, even in a short split.
               (extra (if (and logo brand) 2 0))
               (room (- height (length before) (length after) 2 extra))
               (out (lispm-desktop-genera--welcome-output cols (max 1 (min 8 room))))
               (left (make-string (max 0 (/ (- width cols) 2)) ?\s))
               (rows (append before
                             (mapcar (lambda (s)
                                       (concat left (propertize s 'face body)))
                                     out)
                             (list (lispm-desktop-genera--welcome-input width nil focused))
                             after)))
    (setq lispm-desktop-genera--welcome-hits nil
          lispm-desktop-genera--welcome-cursor-xy nil)
    (concat (make-string (max 0 (/ (- height (length rows) extra) 3)) ?\n)
            (string-join rows "\n"))))

(defun lispm-desktop-genera--native-keycap (label bg fg)
  "Return LABEL styled as a 1-bit Genera keycap in FG on BG."
  (propertize (concat " " label " ")
              'face `(:foreground ,fg :background ,bg :weight bold
                      :height 0.85 :box (:line-width (-1 . -1) :color ,fg))))

(defun lispm-desktop-genera--native-herald-lines (width cols bg fg dim)
  "Return centered Genera workstation herald lines for WIDTH and COLS."
  (let* ((title-face `(:foreground ,fg :background ,bg :weight bold :slant italic
                       :height ,(if (>= cols 28) 1.35 1.0)))
         (body-face `(:foreground ,fg :background ,bg))
         (emph-face `(:foreground ,fg :background ,bg :weight bold :slant italic))
         (dim-face `(:foreground ,dim :background ,bg))
         (center (lambda (str &optional visual-w)
                   (let* ((lw (or visual-w (string-width str))))
                     (concat (make-string (max 0 (/ (- width lw) 2)) ?\s) str))))
         (host (or (system-name) "LISPM-HOST"))
         (root-dir (abbreviate-file-name (or lispm-desktop-directory default-directory)))
         (line1 (concat (propertize "This machine is " 'face body-face)
                        (propertize host 'face emph-face)
                        (propertize ", a LispM Workstation," 'face body-face)))
         (line2 (concat (propertize "running on " 'face body-face)
                        (propertize (format "GNU Emacs %s" emacs-version) 'face emph-face)
                        (propertize (format " (%s)." system-configuration) 'face body-face)))
         (sub1 (propertize (format "LispM Desktop Environment - Loaded from %s" root-dir)
                           'face dim-face))
         (sub2 (propertize "Multi-agent Lisp workstation with Dynamic Windows, Focus Mode, Editor and Control Panels."
                           'face dim-face)))
    (append
     (list (funcall center (propertize "LispM Desktop™" 'face title-face)
                    (if (>= cols 28) 19 14)))
     (when (>= cols 44)
       (list (funcall center line1)
             (funcall center line2)))
     (when (>= cols 60)
       (list ""
             (funcall center sub1)
             (funcall center sub2))))))

(defvar lispm-desktop-genera--desktop-version-cache nil
  "Cached version string of LispM Desktop read from `lispm-desktop.el'.")

(defun lispm-desktop-genera--desktop-version ()
  "Return LispM Desktop's version string from `lisp/lispm-desktop.el'."
  (or lispm-desktop-genera--desktop-version-cache
      (let* ((file (and (boundp 'lispm-desktop-directory)
                        (expand-file-name "lisp/lispm-desktop.el" lispm-desktop-directory)))
             (ver (when (and (stringp file) (file-readable-p file))
                    (with-temp-buffer
                      (insert-file-contents file nil 0 1024)
                      (when (re-search-forward "^;; Version:[ \t]+\\([^ \t\r\n]+\\)" nil t)
                        (match-string 1))))))
        (setq lispm-desktop-genera--desktop-version-cache (or ver "0.1")))))

(defun lispm-desktop-genera--native-table-lines (left cols bg fg dim)
  "Return the Genera version table lines (LispM Desktop and GNU Emacs) in COLS."
  (when (>= cols 56)
    (let ((sys-face `(:foreground ,fg :background ,bg))
          (dim-face `(:foreground ,dim :background ,bg)))
      (mapcar
       (pcase-lambda (`(,sys ,ver ,note))
         (concat left
                 (propertize (format "%-16s" sys) 'face sys-face)
                 (propertize (format "%-9s" ver) 'face dim-face)
                 (propertize (truncate-string-to-width note (max 10 (- cols 25)) nil nil "…")
                             'face dim-face)))
       `(("LispM Desktop" ,(lispm-desktop-genera--desktop-version)
          "Dynamic Windows, Who-Line and workstation chrome")
         ("GNU Emacs" ,emacs-version
          "Native Elisp runtime, Zmacs buffers and Listener"))))))

(defun lispm-desktop-genera--native-rules-lines (left cols bg fg)
  "Return the Genera Listener keycap instructions block in COLS."
  (when (>= cols 52)
    (let* ((body `(:foreground ,fg :background ,bg))
           (ital `(:foreground ,fg :background ,bg :slant italic))
           (rule (concat left (propertize (make-string cols ?─) 'face body)))
           (ret (lispm-desktop-genera--native-keycap "RET" bg fg))
           (guide (lispm-desktop-genera--native-keycap "C-c ?" bg fg))
           (focus (lispm-desktop-genera--native-keycap "C-c T" bg fg))
           (agent (lispm-desktop-genera--native-keycap "C-c a" bg fg))
           (help (lispm-desktop-genera--native-keycap "C-h ?" bg fg)))
      (list
       rule
       (concat left (propertize "You are typing to " 'face body)
               (propertize "Dynamic Lisp Listener 1." 'face ital))
       (concat left (propertize "Press " 'face body) ret
               (propertize " to run a command, evaluate a Lisp form, or ask LispM." 'face body))
       (concat left (propertize "Type \"Help Commands\" to list Command Processor commands, or \"clear\" to clear." 'face body))
       (concat left (propertize "Press " 'face body) guide
               (propertize " for the LispM Desktop Guide." 'face body))
       (concat left (propertize "Press " 'face body) focus
               (propertize " to enter Focus Mode (full-screen Agent & Lisp Listener)." 'face body))
       (concat left (propertize "Press " 'face body) agent
               (propertize " to switch or create an AI Agent session." 'face body))
       (concat left (propertize "Press " 'face body) help
               (propertize " for Emacs help and editing commands." 'face body))
       (concat left (propertize "Right-click (or click [Select] on the Who-Line) to open the LispM System Menu." 'face body))
       rule))))

(defun lispm-desktop-genera--native-notice-lines (left cols bg fg dim)
  "Return the classic Genera configuration tip and status lines in COLS."
  (when (>= cols 52)
    (let ((bold `(:foreground ,fg :background ,bg :weight bold))
          (dim-face `(:foreground ,dim :background ,bg))
          (ret-hint (if (lispm-desktop-genera-agent-ready-p)
                        "or press Return to ask LispM, run a command, or evaluate a Lisp form."
                      "or press Return to evaluate a command or Lisp form.")))
      (list
       (concat left (propertize "Use Control Panels or Configure to customize your workstation:" 'face bold))
       (concat left (propertize "Appearance, Language, Security, AI Providers & Sandboxed Tools." 'face bold))
       (concat left (propertize "Right-click or double-click anywhere for the LispM System Menu," 'face bold))
       (concat left (propertize ret-hint 'face bold))
       ""
       (concat left (propertize "Status: All LispM Desktop subsystems are initialized and ready (AGPL-3.0-or-later)." 'face dim-face))))))

(defun lispm-desktop-genera--native-transcript-lines (cols left body bold)
  "Return formatted lines for `lispm-desktop-genera--listener-transcript' in COLS."
  (let ((rows nil))
    (pcase-dolist (`(,cmd . ,out) lispm-desktop-genera--listener-transcript)
      (dolist (line (lispm-desktop-genera--wrap-lines (format "Command: %s" cmd) cols))
        (push (concat left (propertize line 'face bold)) rows))
      (dolist (line (lispm-desktop-genera--wrap-lines (or out "") cols))
        (push (concat left (propertize line 'face body)) rows))
      (push "" rows))
    (nreverse rows)))

(defun lispm-desktop-genera-root-text (width height &optional logo)
  "Lay out Genera's natively scrollable root Listener for WIDTH by HEIGHT.
LOGO, when supplied, is a centered rainbow lambda image on graphical displays.
Unlike the fixed SVG splash, output and transcript are never truncated to 12
lines so long replies and multi-command sessions scroll natively."
  (pcase-let* ((`(,bg ,fg ,dim . ,_) (lispm-desktop-genera--welcome-colors))
               (width (max 24 width))
               (cols (max 20 (min 84 (- width 6))))
               (left (make-string (max 0 (/ (- width cols) 2)) ?\s))
               (body `(:foreground ,fg :background ,bg))
               (bold `(:foreground ,fg :background ,bg :weight bold))
               (brand (when (and (>= cols 16) (>= height 10))
                        (if logo (list logo "")
                          (append
                           (mapcar (lambda (s)
                                     (concat (make-string (max 0 (/ (- width (string-width s)) 2)) ?\s) s))
                                   (lispm-desktop-genera--lambda-text-lines nil bg))
                           '("")))))
               (herald (when (>= height 6)
                         (lispm-desktop-genera--native-herald-lines width cols bg fg dim)))
               (table (lispm-desktop-genera--native-table-lines left cols bg fg dim))
               (rules (lispm-desktop-genera--native-rules-lines left cols bg fg))
               (notice (lispm-desktop-genera--native-notice-lines left cols bg fg dim))
               (transcript (lispm-desktop-genera--native-transcript-lines cols left body bold))
               (raw (or lispm-desktop-genera--listener-output "Ready."))
               (token (lispm-desktop-genera--approval-token))
               (display-out (lispm-desktop-genera--display-output raw))
               (out-lines (mapcar (lambda (s)
                                    (let ((line (concat left (propertize s 'face body))))
                                      (if token
                                          (propertize line 'lispm-listener-approval token)
                                        line)))
                                  (lispm-desktop-genera--wrap-lines display-out cols)))
               (prompt (lispm-desktop-genera--welcome-input width cols))
               (rows (append brand herald
                             (when table (cons "" table))
                             (when rules (cons "" rules))
                             (when notice (cons "" notice))
                             '("") transcript out-lines '("") (list prompt)))
               (extra (if (and logo brand) 2 0))
               (pad (if (<= (+ (length rows) extra) height)
                        (max 1 (/ (- height (length rows) extra) 4))
                      1))
               (text (concat (make-string pad ?\n) (string-join rows "\n"))))
    (setq lispm-desktop-genera--welcome-hits nil
          lispm-desktop-genera--welcome-cursor-xy nil
          lispm-desktop-genera--welcome-output-truncated-p nil)
    (add-text-properties
     0 1
     (list 'lispm-desktop-native-root t
           'lispm-desktop-listener-output lispm-desktop-genera--listener-output
           'lispm-desktop-listener-transcript lispm-desktop-genera--listener-transcript
           'lispm-desktop-listener-width width
           'lispm-desktop-listener-columns cols
           'lispm-listener-approval token)
     text)
    text))

(provide 'lispm-desktop-genera-welcome)
;;; lispm-desktop-genera-welcome.el ends here
