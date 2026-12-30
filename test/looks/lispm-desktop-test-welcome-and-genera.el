;;; lispm-desktop-test-welcome-and-genera.el --- Welcome and Genera tests  -*- lexical-binding: t; -*-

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

(defvar lispm-terminal-mode)

(ert-deftest lispm-desktop-test-declarative-system-theme-and-look-config ()
  "Each system theme (`lispm-desktop-define-theme') and look
\(`lispm-ui-look-define') is equivalent to a declarative configuration plist:
registering a new theme and look automatically drives theme-to-look resolution,
Control Panels, the Control Strip, the First-Start Assistant, and all look
behavioral policies without writing any `cl-defmethod' or modifying consumers."
  (let ((lispm-desktop-themes (copy-sequence lispm-desktop-themes))
        (lispm-ui-looks (copy-sequence lispm-ui-looks))
        (bg-menu-called nil)
        (bg-dbl-called nil)
        (bg-open-called nil))
    (lispm-ui-look-define
     'custom-workstation
     :title "Custom Workstation"
     :description "Declarative test workstation look"
     :theme 'custom-workstation
     :menu-bar nil
     :control-strip nil
     :icon-side :left
     :floating-apps t
     :title-double-click 'zoom
     :placards (lambda (_active) '(" [Custom] "))
     :mode-line '(" Custom Who-Line ")
     :background-menu (lambda (x y) (setq bg-menu-called (cons x y)))
     :background-double-click (lambda (ev) (setq bg-dbl-called ev))
     :background-open (lambda () (setq bg-open-called t)))
    (lispm-desktop-define-theme 'custom-workstation
      :label "Custom OS"
      :look 'custom-workstation
      :emacs-theme 'genera
      :colors '(:content "#1A1200" :text "#FFB000" :desktop "#1A1200" :chrome "#2A1D00")
      :note "custom workstation note"
      :assistant '(:order 0 :key ?c :label "Custom OS" :text "Declarative workstation.")
      :preview '(:colors ("#000000" "#FFFFFF" "#888888" "#FFFFFF")
                 :code ("#FFFFFF" "#FFFFFF" "#888888" "#888888" "#FFFFFF")))
    ;; 1. Theme -> Look, Emacs deftheme & `:colors' metadata come from `lispm-desktop-themes'.
    (should (eq (lispm-desktop-theme-look 'custom-workstation) 'custom-workstation))
    (should (eq (lispm-desktop-theme-emacs-theme 'custom-workstation) 'genera))
    (should (equal (lispm-desktop-theme-get :label 'custom-workstation) "Custom OS"))
    (let ((lispm-desktop-theme 'custom-workstation)
          (lispm-desktop-platinum-colors '(:desktop "#FFFFFF" :chrome "#FFFFFF")))
      (should (equal (plist-get (lispm-desktop-platinum-named-colors) :desktop) "#1A1200"))
      (should (equal (plist-get (lispm-desktop-platinum-named-colors) :chrome) "#2A1D00")))
    ;; 2. Control Strip Appearance menu includes the configured theme automatically.
    (let* ((lispm-desktop-theme 'custom-workstation)
           (strip-items (lispm-desktop-strip--appearance-items))
           (entry (seq-find (lambda (it)
                              (and (consp it) (equal (plist-get it :label) "Custom OS")))
                            strip-items)))
      (should entry)
      (should (plist-get entry :checked)))
    ;; 3. Control Panels Appearance -> Theme radio buttons include the configured theme.
    (with-temp-buffer
      (let ((lispm-desktop-theme 'custom-workstation))
        (lispm-desktop-settings--themes)
        (should (string-search "Custom OS" (buffer-string)))
        (should (string-search "custom workstation note" (buffer-string)))))
    ;; 4. First-Start Assistant choices and previews include the configured theme in `:order'.
    (let* ((theme-q (assq 'lispm-desktop-theme lispm-desktop-assistant-questions))
           (choices (lispm-desktop-assistant--choices theme-q)))
      (should (eq (caar choices) 'custom-workstation))
      (should (equal (plist-get (cdar choices) :label) "Custom OS"))
      (should (equal (plist-get (cdar choices) :key) ?c)))
    ;; 5. Look behavioral policies come directly from `lispm-ui-look-define' properties.
    (let ((lispm-desktop-look 'custom-workstation))
      (should-not (lispm-desktop-platinum-menu-bar-look-p))
      (should-not (lispm-desktop-strip-look-p))
      (should (eq (lispm-desktop-icon-side) :left))
      (should (lispm-desktop-apps-floating-look-p))
      (should (equal (lispm-desktop-platinum-look-placards t) '(" [Custom] ")))
      (should (equal (lispm-desktop-mode-line-format) '(" Custom Who-Line ")))
      (lispm-desktop-background-context-menu 10 20)
      (should (equal bg-menu-called '(10 . 20)))
      (lispm-desktop-background-double-click 'dbl-ev)
      (should (eq bg-dbl-called 'dbl-ev))
      (lispm-desktop-background-open)
      (should bg-open-called))))

(ert-deftest lispm-desktop-test-unified-welcome-page-svg-tui-and-focus-mode ()
  "The unified LispM Desktop welcome page renders LispM's rainbow lambda logo
and `LispM Desktop™' header across GUI (SVG), TUI, and Focus Mode
\(`lispm-terminal-mode'), and `lispm-desktop-editor-splash-buffer' uses
`lispm-desktop-editor-splash-mode'."
  ;; 1. SVG unified welcome page includes LispM lambda PNG URI and `LispM Desktop™',
  ;;    plus interactive hit rectangles on both full screens and narrow split panes.
  (let* ((lispm-desktop-genera--welcome-hits nil)
         (svg (lispm-desktop-genera-welcome-svg 960 640 t 'file)))
    (should (string-search "LispM Desktop™" svg))
    (should-not (string-search "LispM Desktop™  ·  GNU Emacs" svg))
    (should (string-search "Dynamic Lisp Listener 1" svg))
    (should (or (string-search "data:image/png;base64," svg)
                (string-search "λ" svg)))
    (should (>= (length lispm-desktop-genera--welcome-hits) 5))
    (should (eq (caar lispm-desktop-genera--welcome-hits) 'file)))
  (let* ((lispm-desktop-genera--welcome-hits nil)
         (narrow-svg (lispm-desktop-genera-welcome-svg 440 360 t 'file)))
    (should (string-search "LispM Desktop™" narrow-svg))
    (should (>= (length lispm-desktop-genera--welcome-hits) 5))
    (should (assq 'guide lispm-desktop-genera--welcome-hits)))
  ;; 2. `lispm-ui-file-dialog--key' ignores non-key area symbols from `lispm-ui-modal-areas'.
  (dolist (area lispm-ui-modal-areas)
    (should (eq (lispm-ui-file-dialog--key nil area) 'ignore)))
  ;; 3. TUI unified welcome page and Genera text-desktop render the LispM logo and action buttons.
  (let ((tui (lispm-desktop-genera-welcome-text 100 32 'file))
        (genera-tui (let ((lispm-desktop-look 'genera))
                      (lispm-desktop--text-desktop 100 32))))
    (should (string-search "LispM Desktop™" tui))
    (should-not (string-search "LispM Desktop™  ·  GNU Emacs" tui))
    (should (string-search "New File…" tui))
    (should (string-search "LispM Desktop™" genera-tui)))
  ;; 3. Focus Mode toggles the action button between Focus Mode (C-c T) and Leave Focus Mode (C-c C-q),
  ;;    and `lispm-desktop-editor--astray-p' never hijacks Focus Mode (`lispm-terminal-mode').
  (cl-letf (((symbol-function 'lispm-desktop-lispm-terminal-available-p) #'always))
    (let ((lispm-terminal-mode nil))
      (should (equal (cdr (assq 'focus (lispm-desktop-genera-welcome-actions)))
                     '("Focus Mode" lispm-desktop-apps-focus-mode "C-c T"))))
    (let ((lispm-terminal-mode t))
      (should (equal (cdr (assq 'focus (lispm-desktop-genera-welcome-actions)))
                     '("Leave Focus Mode" lispm-terminal-quit "C-c C-q")))
      (should-not (lispm-desktop-editor--astray-p "*scratch*" nil))))
  ;; 4. `*GNU Emacs*' splash buffer uses `lispm-desktop-editor-splash-mode' and renders the unified page.
  (when (get-buffer "*GNU Emacs*")
    (kill-buffer "*GNU Emacs*"))
  (let ((buf (lispm-desktop-editor-splash-buffer)))
    (with-current-buffer buf
      (should (eq major-mode 'lispm-desktop-editor-splash-mode))
      (should (> (buffer-size) 0))))
  ;; 5. Interactive `Command: █' typing, backspace, completion, and evaluation on `Dynamic Lisp Listener 1'.
  (let ((lispm-desktop-genera--listener-input "")
        (lispm-desktop-genera--listener-output "Ready.")
        (lispm-desktop-genera--listener-history nil)
        (lispm-desktop-genera--listener-history-index nil))
    (dolist (ch (string-to-list "(+ 20 22)"))
      (let ((last-command-event ch))
        (lispm-desktop-genera-listener-self-insert)))
    (should (equal lispm-desktop-genera--listener-input "(+ 20 22)"))
    (let ((svg (lispm-desktop-genera-welcome-svg 800 600 nil)))
      (should (string-search "Command: (+ 20 22)█" svg)))
    (lispm-desktop-genera-listener-ret)
    (should (equal lispm-desktop-genera--listener-input ""))
    (should (equal lispm-desktop-genera--listener-output "(+ 20 22) => 42"))
    (let ((svg (lispm-desktop-genera-welcome-svg 800 600 nil)))
      (should (string-search "(+ 20 22) =&gt; 42" svg)))
    (setq lispm-desktop-genera--listener-input "Help Com")
    (lispm-desktop-genera-listener-complete)
    (should (equal lispm-desktop-genera--listener-input "Help Commands"))
    (lispm-desktop-genera-listener-backspace)
    (should (equal lispm-desktop-genera--listener-input "Help Command"))
    (lispm-desktop-genera-listener-ret)
    (should (string-prefix-p "Commands:" lispm-desktop-genera--listener-output))))

(ert-deftest lispm-desktop-test-genera-and-looks-preserve-nerd-icon-font-in-controls ()
  "Claude and Codex Nerd Font icons (`nf-cod-claude', `nf-cod-openai') keep
their `Symbols Nerd Font Mono' `:family' across `genera' and all other looks
in SVG bevel buttons, menus, and tabs, while `genera' renders them in 1-bit
monochrome ink (`#000000' normally, `#FFFFFF' inverted when pressed/front)."
  (require 'lispm-agents-claude)
  (require 'lispm-agents-codex)
  (pcase-let ((`(,claude-btn . ,codex-btn)
               (let ((had (featurep 'nerd-icons))
                     (lispm-agents-defined (copy-tree lispm-agents-defined))
                     (lispm-agents-key-maps nil))
                 (lispm-agents-setup-claude)
                 (lispm-agents-setup-codex)
                 (provide 'nerd-icons)
                 (unwind-protect
                     (cl-letf (((symbol-function 'display-graphic-p) #'always)
                               ((symbol-function 'nerd-icons-codicon)
                                (lambda (name)
                                  (propertize (if (equal name "nf-cod-claude")
                                                  (string #xec82)
                                                (string #xec81))
                                              'face '(:family "Symbols Nerd Font Mono" :height 1.0)))))
                       (cons (concat (lispm-agents-icon 'claude) "+")
                             (concat (lispm-agents-icon 'codex) "+")))
                   (unless had
                     (setq features (delq 'nerd-icons features))))))
              (claude-ref "&#60546;")
              (codex-ref "&#60545;"))
    (cl-flet ((icon-text-node (svg ref)
                (seq-find (lambda (node) (equal (dom-text node) ref))
                          (dom-by-tag svg 'text))))
      ;; 1. Every look and state preserves `Symbols Nerd Font Mono' on `[claude+]' and `[codex+]'.
      (dolist (look '(platinum win3 genera os2 phosphor neon))
        (let* ((lispm-desktop-look look)
               (palette (lispm-desktop-test--theme-palette (lispm-ui-look-get :theme look))))
          (dolist (state '(nil pressed disabled))
            (dolist (pair (list (cons claude-btn claude-ref)
                                (cons codex-btn codex-ref)))
              (let ((svg (svg-create 40 20)))
                (lispm-ui-svg-bevel-button svg 0 0 palette 40 20
                                           :state state :label (car pair))
                (let ((node (icon-text-node svg (cdr pair))))
                  (should node)
                  (should (string-search "Symbols Nerd Font Mono"
                                         (or (dom-attr node 'font-family) "")))))))))
      ;; 2. `genera' renders Claude and Codex icons in 1-bit monochrome (#000000 / #FFFFFF)
      ;;    in bevel buttons, menus, and tabs, without losing `Symbols Nerd Font Mono'.
      (let* ((lispm-desktop-look 'genera)
             (palette (lispm-desktop-test--theme-palette 'genera)))
        (dolist (pair (list (cons claude-btn claude-ref)
                            (cons codex-btn codex-ref)))
          (let ((unpressed (svg-create 40 20))
                (pressed (svg-create 40 20)))
            (lispm-ui-svg-bevel-button unpressed 0 0 palette 40 20 :label (car pair))
            (lispm-ui-svg-bevel-button pressed 0 0 palette 40 20
                                       :state 'pressed :label (car pair))
            (should (equal (dom-attr (icon-text-node unpressed (cdr pair)) 'fill) "#000000"))
            (should (equal (dom-attr (icon-text-node pressed (cdr pair)) 'fill) "#FFFFFF")))
          (let* ((menu (lispm-ui-draw-menu palette (list (list :label (car pair) :action #'ignore))
                                           120 nil))
                 (menu-lit (lispm-ui-draw-menu palette (list (list :label (car pair) :action #'ignore))
                                               120 0))
                 (tab-back (lispm-desktop-platinum-draw-tab palette (car pair) 60))
                 (tab-front (lispm-desktop-platinum-draw-tab palette (car pair) 60 :front t)))
            (dolist (entry (list (cons menu "#000000")
                                 (cons menu-lit "#FFFFFF")
                                 (cons tab-back "#000000")
                                 (cons tab-front "#FFFFFF")))
              (let ((node (icon-text-node (car entry) (cdr pair))))
                (should node)
                (should (string-search "Symbols Nerd Font Mono"
                                       (or (dom-attr node 'font-family) "")))
                (should (equal (dom-attr node 'fill) (cdr entry)))))))
        ;; 3. Tab truncation (`lispm-desktop-platinum--fit-tabs') preserves Nerd Font faces.
        (let* ((long (concat claude-btn " " (make-string 80 ?a)))
               (fitted (car (lispm-desktop-platinum--fit-tabs (list long) 64 'lispm-ui-title))))
          (should (string-suffix-p "…" fitted))
          (should (string-search "Symbols Nerd Font Mono"
                                 (format "%S" (get-text-property 0 'face fitted)))))))))

(ert-deftest lispm-desktop-test-genera-browser-ui-bury-kill-and-xwidget-fit ()
  "In the `genera' look, Browser fits its WebKit view inside the page window so
the bottom `[Select]', `[Bury]' and `[Kill]' placards stay uncovered and lit
with the Browser window, while `[Bury]', `[Kill]' and `Expand' preserve Genera
Dynamic Windows semantics."
  ;; 1. `lispm-desktop-browser--fit-window-xwidget' resizes `xwidget-webkit-mode'
  ;;    views strictly to `window-inside-pixel-edges' and skips redundant resizes.
  (with-temp-buffer
    (save-window-excursion
      (setq major-mode 'xwidget-webkit-mode)
      (set-window-buffer (selected-window) (current-buffer))
      (let ((resized nil)
            (current-size '(917 . 528)))
        (cl-letf (((symbol-function 'xwidget-at) (lambda (_pos) 'fake-xw))
                  ((symbol-function 'xwidget-info)
                   (lambda (_xw)
                     (vector 'webkit "Test" (car current-size) (cdr current-size))))
                  ((symbol-function 'window-inside-pixel-edges)
                   (lambda (_win) '(8 154 911 538)))
                  ((symbol-function 'xwidget-resize)
                   (lambda (_xw w h)
                     (setq current-size (cons w h))
                     (push (cons w h) resized))))
          (lispm-desktop-browser--fit-window-xwidget (selected-window))
          (should (equal resized '((903 . 384))))
          ;; Calling again with identical dimensions must be a no-op.
          (lispm-desktop-browser--fit-window-xwidget (selected-window))
          (should (equal resized '((903 . 384))))))))
  ;; 2. Browser page window bottom edge renders `[Select]', `[Bury]', `[Kill]'
  ;;    placards in `genera' look and stays active when ` *Browser Address*' is
  ;;    focused, whereas narrow `lispm-desktop-chrome' panes omit look placards.
  (with-temp-buffer
    (setq major-mode 'xwidget-webkit-mode)
    (lispm-desktop-browser--setup)
    (let* ((lispm-desktop-look 'genera)
           (lispm-ui-current-palette (lispm-desktop-test--theme-palette 'genera))
           (lispm-desktop-browser--frame (selected-frame)))
      (cl-letf (((symbol-function 'mode-line-window-selected-p) #'ignore)
                ((symbol-function 'old-selected-window) #'selected-window)
                ((symbol-function 'lispm-desktop-browser--status) (lambda () "Document: Done")))
        (should (lispm-desktop-platinum--bottom-active-p))
        (let ((text (lispm-desktop-test--bottom-text (lispm-desktop-platinum-mode-line-left))))
          (should (string-search "[Select]" text))
          (should (string-search "[Bury]" text))
          (should (string-search "[Kill]" text))
          (should (string-search "Document: Done" text)))
        ;; Chrome sub-panes (such as ` *Browser Places*') do not duplicate look placards.
        (unwind-protect
            (progn
              (set-window-parameter (selected-window) 'lispm-desktop-chrome t)
              (let ((text (lispm-desktop-test--bottom-text (lispm-desktop-platinum-mode-line-left))))
                (should-not (string-search "[Bury]" text))
                (should-not (string-search "[Kill]" text))
                (should (string-search "Document: Done" text))))
          (set-window-parameter (selected-window) 'lispm-desktop-chrome nil)))))
  ;; 3. Burying a floating Browser frame marks `lispm-desktop-buried' so
  ;;    `lispm-desktop-app-window--follow-frontmost' keeps it buried until reopened;
  ;;    killing Browser quits tabs, kills Places, and clears saved geometry.
  (let* ((frame (selected-frame))
         (hidden nil)
         (shown-count 0)
         (quit-called nil)
         (lispm-desktop-app-window--frames (list (cons 'browser frame)))
         (lispm-desktop-app-window--geometry '((browser 80 40 900 560))))
    (unwind-protect
        (progn
          (set-frame-parameter frame 'lispm-desktop-window t)
          (set-frame-parameter frame 'lispm-desktop-window-kind 'browser)
          (get-buffer-create " *Browser Places*")
          (cl-letf (((symbol-function 'lispm-desktop-apps-focus-after) (lambda (_f) nil))
                    ((symbol-function 'lispm-desktop-apps-hidden-p) #'ignore)
                    ((symbol-function 'lispm-desktop-platinum-hide-window)
                     (lambda (_f) (setq hidden t)))
                    ((symbol-function 'lispm-desktop-platinum-show-window)
                     (lambda (f)
                       (set-frame-parameter f 'lispm-desktop-buried nil)
                       (cl-incf shown-count)))
                    ((symbol-function 'frame-visible-p) (lambda (_f) (not hidden)))
                    ((symbol-function 'lispm-desktop-activate)
                     (lambda () (lispm-desktop-app-window--follow-frontmost 'desktop))))
            (lispm-desktop-genera-bury-window (selected-window))
            (should hidden)
            (should (frame-parameter frame 'lispm-desktop-buried))
            ;; Activating `desktop' must NOT un-bury the buried Browser frame!
            (should (= shown-count 0))
            ;; Explicit show clears `lispm-desktop-buried'.
            (funcall #'lispm-desktop-platinum-show-window frame)
            (should-not (frame-parameter frame 'lispm-desktop-buried))
            (should (= shown-count 1)))
          (cl-letf (((symbol-function 'lispm-browser-quit)
                     (lambda () (setq quit-called t)))
                    ((symbol-function 'lispm-desktop-app-window-close) #'ignore))
            (lispm-desktop-genera-kill-window (selected-window))
            (should quit-called)
            (should-not (assq 'browser lispm-desktop-app-window--geometry))
            (should-not (get-buffer " *Browser Places*"))))
      (set-frame-parameter frame 'lispm-desktop-window nil)
      (set-frame-parameter frame 'lispm-desktop-window-kind nil)
      (set-frame-parameter frame 'lispm-desktop-buried nil)))
  ;; 4. In floating-apps looks (`genera'), `lispm-desktop-browser--zoom-box' zooms
  ;;    the floating pane in place; pressed 1-bit toolbar buttons invert ink to white.
  (let ((zoomed-frame nil)
        (toggled nil)
        (lispm-desktop-browser--frame (selected-frame)))
    (cl-letf (((symbol-function 'lispm-desktop-browser-floating-p) #'always)
              ((symbol-function 'lispm-desktop-browser--unshade) #'ignore)
              ((symbol-function 'lispm-desktop-platinum-zoom-frame)
               (lambda (f) (setq zoomed-frame f)))
              ((symbol-function 'lispm-desktop-browser-toggle-floating)
               (lambda () (setq toggled t))))
      (let ((lispm-desktop-look 'genera))
        (lispm-desktop-browser--zoom-box (selected-window))
        (should (eq zoomed-frame (selected-frame)))
        (should-not toggled))
      (setq zoomed-frame nil)
      (let ((lispm-desktop-look 'platinum))
        (lispm-desktop-browser--zoom-box (selected-window))
        (should toggled)
        (should-not zoomed-frame))))
  (when (image-type-available-p 'svg)
    (let* ((lispm-desktop-look 'genera)
           (lispm-ui-current-palette (lispm-desktop-test--theme-palette 'genera))
           (svg (lispm-desktop-browser--draw-tool 'back "Back" t t 54)))
      (should (string-search "fill='#FFFFFF'>Back</text>" svg)))))

(ert-deftest lispm-desktop-test-genera-command-ai-and-bar-eval-fallback ()
  "On `Dynamic Lisp Listener 1' (`Command: █'), unconfigured Agent state keeps
default command + Emacs Lisp evaluation, while configured Agent state keeps
built-in commands and `(...)' S-expressions local and streams natural-language
queries through LispM's system agent inline; on OS 9 (`lispm-bar'), unconfigured
Agent state falls back to inline Emacs Lisp evaluation while preserving Desktop
application items."
  (require 'lispm-bar)
  (require 'lispm-desktop-bar)
  (let ((lispm-desktop-genera--listener-input "")
        (lispm-desktop-genera--listener-output "Ready.")
        (lispm-desktop-genera--listener-history nil)
        (lispm-desktop-genera--listener-history-index nil)
        (lispm-desktop-genera--listener-ai-active nil)
        (asked-inputs nil)
        (fake-reply nil))
    ;; 1. Without an Agent configured: default Listener behavior (commands + Lisp eval).
    (cl-letf (((symbol-function 'lispm-bar-ready-p) (lambda () nil)))
      (should-not (lispm-desktop-genera-agent-ready-p))
      (lispm-desktop-genera-command "(+ 19 23)")
      (should (equal lispm-desktop-genera--listener-output "(+ 19 23) => 42"))
      (lispm-desktop-genera-command "emacs-version")
      (should (equal lispm-desktop-genera--listener-output
                     (format "emacs-version => %S" emacs-version)))
      (lispm-desktop-genera-command "not-a-bound-symbol-xyz")
      (should (string-prefix-p "Command Processor error:"
                               lispm-desktop-genera--listener-output)))
    ;; 2. With an Agent configured: built-in commands & `(...)' forms stay local,
    ;;    while natural language routes to LispM AI and renders multi-line replies
    ;;    in both SVG and TUI welcome views.
    (cl-letf (((symbol-function 'lispm-bar-ready-p) (lambda () t))
              ((symbol-function 'lispm-system-agent) (lambda () 'fake-system-agent))
              ((symbol-function 'lispm-system-agent-p)
               (lambda (a) (eq a 'fake-system-agent)))
              ((symbol-function 'lispm-bar-asked-state)
               (lambda (_a) (if fake-reply 'done 'working)))
              ((symbol-function 'lispm-bar--reply-text)
               (lambda (_a) fake-reply))
              ((symbol-function 'lispm-bar--question) (lambda (_a) nil))
              ((symbol-function 'lispm-bar--activity)
               (lambda (_a) (unless fake-reply "✢ Thinking…\n")))
              ((symbol-function 'lispm-bar-ask)
               (lambda (req &optional text)
                 (push (cons req text) asked-inputs)
                 (setq lispm-bar-asked (cons (or text req) "turn-1")))))
      (should (lispm-desktop-genera-agent-ready-p))
      ;; S-expression still evaluates locally without calling AI.
      (lispm-desktop-genera-command "(* 6 7)")
      (should (equal lispm-desktop-genera--listener-output "(* 6 7) => 42"))
      (should-not asked-inputs)
      ;; Built-in command still executes locally without calling AI.
      (lispm-desktop-genera-command "Show System")
      (should (string-search "GNU Emacs" lispm-desktop-genera--listener-output))
      (should-not asked-inputs)
      ;; Short conversational word "hi" is NOT hijacked by "Hide Others" — it asks AI!
      (setq fake-reply nil)
      (lispm-desktop-genera-command "hi LispM")
      (should (equal asked-inputs '(("hi LispM" . "hi LispM"))))
      (should lispm-desktop-genera--listener-ai-active)
      (should (string-search "λ hi LispM" lispm-desktop-genera--listener-output))
      (should (string-search "Thinking…" lispm-desktop-genera--listener-output))
      ;; Streaming / final multi-line reply updates Listener SVG & TUI cleanly.
      (setq fake-reply "Hello from LispM.\nSecond line of answer.")
      (lispm-desktop-genera--on-agent-state 'fake-system-agent)
      (should (string-search "⏺ Hello from LispM." lispm-desktop-genera--listener-output))
      (should (string-search "Second line of answer." lispm-desktop-genera--listener-output))
      (let ((svg (lispm-desktop-genera-welcome-svg 800 600 nil))
            (tui (lispm-desktop-genera-welcome-text 100 32)))
        (should (string-search "Hello from LispM." svg))
        (should (string-search "Second line of answer." svg))
        (should (string-search "Hello from LispM." tui))
        (should (string-search "Second line of answer." tui)))))
  ;; 3. OS 9 `lispm-bar' without a model configured evaluates Lisp inline while
  ;;    keeping Desktop applications selectable right below line 0.
  (let ((lispm-bar-ready-function (lambda (_agent) nil))
        (lispm-bar-source-functions
         (list #'lispm-desktop-bar-applications #'lispm-bar-skills #'lispm-bar-tools))
        (lispm-bar--open t)
        (lispm-bar--things nil)
        (lispm-bar--text "")
        (lispm-bar--found nil)
        (lispm-bar--choice 0)
        (lispm-bar--evaluated nil)
        (lispm-bar-asked nil)
        (lispm-bar--reply nil))
    (lispm-bar-ready-p)
    (lispm-bar-gather)
    (lispm-bar--set-text "Browser")
    (should (= lispm-bar--choice 0))
    (let ((rendered (substring-no-properties (lispm-bar--text))))
      (should (string-match-p "\\`❯ Evaluate Lisp “Browser”" rendered))
      (should (string-search "Browser" rendered))
      (should (string-search "Set up a model…" rendered)))
    (should (equal (lispm-bar-eval "(+ 40 2)") "=> 42"))
    (lispm-bar--set-text "")
    (should (string-search "=> 42" (substring-no-properties (lispm-bar--text))))))

(ert-deftest lispm-desktop-test-genera-ime-working-text-and-ai-introspection ()
  "Verify Chinese IME preedit composition on `Dynamic Lisp Listener 1',
empty Return behavior at `Command: █', and AI scenario introspection."
  (require 'lispm-bar)
  (require 'lispm-desktop-lispm)
  (dlet ((lispm-desktop-look 'genera)
         (lispm-desktop-theme 'genera)
         (lispm-desktop-genera--listener-input "")
         (lispm-desktop-genera--listener-working-text nil)
         (lispm-desktop-genera--listener-output "Ready.")
         (lispm-desktop-genera--listener-history '("Home" "hi"))
         (lispm-desktop-genera--listener-history-index nil)
         (lispm-desktop-genera--listener-ai-active t)
         (ns-working-text nil)
         (ns-working-overlay nil))
    (with-temp-buffer
      (lispm-desktop-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize " " 'display '(image :type svg :data "<svg/>"))))
      (goto-char (point-min))
      (should (lispm-desktop-genera--listener-surface-p))
      (should (lispm-desktop-genera--image-at-point-p))
      ;; 1. Keystroke 1 (`n'): `ns-put-working-text' updates inline working text
      ;;    without creating `ns-working-overlay' at point 1.
      (setq ns-working-text "n")
      (lispm-desktop-genera--ns-put-working-text #'ignore)
      (should (equal lispm-desktop-genera--listener-working-text "n"))
      (should-not ns-working-overlay)
      ;; 2. Keystroke 2 (`ni'): `setMarkedText:' sets `ns-working-text' to "ni"
      ;;    and queues `[ns-put-working-text]', updating inline preedit text.
      (setq ns-working-text "ni")
      (lispm-desktop-genera--ns-put-working-text #'ignore)
      (should (equal lispm-desktop-genera--listener-working-text "ni"))
      (should-not ns-working-overlay)
      (let* ((svg (lispm-desktop-genera-welcome-svg 800 600 nil))
             (xy0 lispm-desktop-genera--welcome-cursor-xy))
        (should (string-search "<tspan text-decoration=\"underline\">ni</tspan>█" svg))
        (should (consp xy0))
        (should (> (car xy0) 100))
        (should (> (cdr xy0) 200))
        ;; Canvas slicing places point on the bottom-right slice at `(cx . cy)'
        ;; so Emacs's `phys_cursor' and macOS `firstRectForCharacterRange:' IME
        ;; candidate window track `Command: █' instead of `(0, 0)' top-left.
        (let ((inhibit-read-only t)
              (img '(image :type svg :data "<svg/>")))
          (erase-buffer)
          (let ((pt (lispm-desktop-genera-insert-canvas img 800 600 xy0)))
            (goto-char pt)
            (should (= pt 4))
            (should (lispm-desktop-genera--image-at-point-p))
            (should (get-text-property 4 'lispm-desktop-cursor-anchor))
            (should (equal (get-text-property 1 'lispm-desktop-slice-offset) '(0 . 0)))
            (should (equal (get-text-property 3 'lispm-desktop-slice-offset)
                           (cons 0 (cdr xy0))))
            (should (equal (get-text-property 4 'lispm-desktop-slice-offset) xy0))
            (should (equal (cdr (assq 'slice (get-text-property 4 'display)))
                           (list (car xy0) (cdr xy0)
                                 (- 800 (car xy0)) (- 600 (cdr xy0))))))))
      ;; 3. Deleting last preedit char (`setMarkedText:""' -> `deleteWorkingText')
      ;;    or committing Chinese characters `你好': `[ns-unput-working-text]' runs
      ;;    even though C `deleteWorkingText' left `ns-working-text' as "ni", and
      ;;    must clear `lispm-desktop-genera--listener-working-text' immediately.
      (let ((xy-before lispm-desktop-genera--welcome-cursor-xy))
        (lispm-desktop-genera--ns-unput-working-text #'ignore)
        (should-not lispm-desktop-genera--listener-working-text)
        (should-not ns-working-text)
        (let ((last-command-event ?你))
          (lispm-desktop-genera-listener-self-insert))
        (let ((last-command-event ?好))
          (lispm-desktop-genera-listener-self-insert))
        (should (equal lispm-desktop-genera--listener-input "你好"))
        (let ((svg (lispm-desktop-genera-welcome-svg 800 600 nil)))
          (should (string-search "Command: 你好█" svg))
          ;; Committing `你好' (4 columns wide) advances cursor X by 4 * 6 = 24px.
          (should (= (car lispm-desktop-genera--welcome-cursor-xy)
                     (+ (car xy-before) 24)))))
      ;; 4. Pressing Return on empty `Command: █' must NOT invoke `completing-read'
      ;;    or accidentally execute "Home".
      (setq lispm-desktop-genera--listener-input ""
            lispm-desktop-genera--listener-working-text nil)
      (let ((prompted nil))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (&rest _) (setq prompted t) "Home")))
          (lispm-desktop-genera-listener-ret)
          (should-not prompted)))
      ;; 5. AI scenario introspection accurately reports `Dynamic Lisp Listener 1',
      ;;    `genera' look, and recent Listener Command history.
      (dlet ((lispm-bar-asked '("why home" . "entry-42"))
             (lispm-bar-entrypoint 'genera-listener))
        (cl-letf (((symbol-function 'lispm-system-agent-p) #'always)
                  ((symbol-function 'lispm-agent-entry)
                   (lambda (_a) '(:id "entry-42"))))
          (let ((ctx (lispm-desktop-lispm--request-context 'fake-system-agent)))
            (should (string-search "Active surface: Dynamic Lisp Listener 1" ctx))
            (should (string-search "NO top LispM bar in the genera look" ctx))
            (should (string-search "Desktop look: genera" ctx))
            (should (string-search "(\"Home\" \"hi\")" ctx)))))
      ;; 6. Asking from LispM Bar (`lispm-bar-entrypoint' = `bar') or from the
      ;;    session buffer (different `entry-id') does not misreport Listener.
      (dlet ((lispm-bar-asked '("from bar" . "entry-43"))
             (lispm-bar-entrypoint 'bar))
        (cl-letf (((symbol-function 'lispm-system-agent-p) #'always)
                  ((symbol-function 'lispm-agent-entry)
                   (lambda (_a) '(:id "entry-43"))))
          (let ((ctx (lispm-desktop-lispm--request-context 'fake-system-agent)))
            (should (string-search "Active surface: LispM Bar" ctx))))
        (cl-letf (((symbol-function 'lispm-system-agent-p) #'always)
                  ((symbol-function 'lispm-agent-entry)
                   (lambda (_a) '(:id "entry-99"))))
          (let ((ctx (lispm-desktop-lispm--request-context 'fake-system-agent)))
            (should (string-search "Active surface: LispM Agent chat / session buffer" ctx))))))))

(provide 'lispm-desktop-test-welcome-and-genera)
;;; lispm-desktop-test-welcome-and-genera.el ends here
