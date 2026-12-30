;;; lispm-desktop-characters-view.el --- Character list and detail cards  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Draw the character grid, list and tabbed detail cards.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'image)
(require 'svg)
(require 'lispm-desktop-core)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-form)

(declare-function lispm-character-name "lispm-core" (character))
(declare-function lispm-character-title* "lispm-core" (character))
(declare-function lispm-character-description "lispm-core" (character))
(declare-function lispm-character-avatar "lispm-core" (character))
(declare-function lispm-character-skill "lispm-core" (character))
(declare-function lispm-character-model "lispm-core" (character))
(declare-function lispm-character-backend "lispm-core" (character))
(declare-function lispm-character-endpoint "lispm-core" (character))
(declare-function lispm-character-soul "lispm-core" (character))
(declare-function lispm-character-appearance "lispm-core" (character))
(declare-function lispm-character-workflow "lispm-core" (character))
(declare-function lispm-character-role "lispm-core" (character))
(declare-function lispm-character-effort "lispm-core" (character))
(declare-function lispm-character-file "lispm-core" (character))
(declare-function lispm-character-directory "lispm-core" (character))
(declare-function lispm-character-self "lispm-characters" (character))
(declare-function lispm-character-knowledge-files "lispm-characters" (character))
(declare-function lispm-character-rag-chunks "lispm-characters" (character))
(declare-function lispm-character-conversations "lispm-characters" (character))
(declare-function lispm-character-days "lispm-characters" (character &optional count))
(declare-function lispm-skills--find "lispm-skills" (name &optional agent))
(declare-function lispm-skills--index "lispm-skills" (skill))
(declare-function lispm-skills--text "lispm-skills" (file))
(declare-function lispm-memory--entries "lispm-memory" (buffer))
(declare-function lispm-character-rag-enabled-p "lispm-characters" (character-or-agent))
(declare-function lispm-character-comfyui-enabled-p "lispm-characters" (character-or-agent))
(declare-function lispm-desktop-characters--listed "lispm-desktop-characters" ())
(declare-function lispm-desktop-characters--icons "lispm-desktop-characters" (character))
(declare-function lispm-desktop-characters-mode "lispm-desktop-characters" ())
(declare-function lispm-desktop-characters-select-tab "lispm-desktop-characters" (tab))

(defvar lispm-desktop-characters-buffer-name)
(defvar lispm-desktop-characters--selected)
(defvar lispm-desktop-characters--view)
(defvar lispm-desktop-characters--tab)

(defun lispm-desktop-characters--buffer ()
  "Return the buffer listing the characters, drawn."
  (with-current-buffer (get-buffer-create lispm-desktop-characters-buffer-name)
    (unless (derived-mode-p 'lispm-desktop-characters-mode)
      (lispm-desktop-characters-mode))
    (lispm-desktop-characters--draw)
    (current-buffer)))

(defun lispm-desktop-characters--icon (character height)
  "CHARACTER's picture, or a person's, HEIGHT pixels tall, as a string."
  (if (or (lispm-desktop-tty-p) (not (display-images-p)))
      (lispm-ui-icon 'character)
    (propertize " " 'display (create-image (lispm-ui-icon-file
                                            (cdr (lispm-desktop-characters--icons character)))
                                           nil nil :height height :ascent 'center))))

(defun lispm-desktop-characters--width ()
  "Pixels the list has for its rows: its window's, or what a window of the
Characters has, before one shows it."
  (if-let* ((window (get-buffer-window (current-buffer) t)))
      (window-body-width window t)
    (- (or (car (plist-get (alist-get 'characters lispm-desktop-app-window-kinds) :size)) 600) 24)))

(defun lispm-desktop-characters--badge (character)
  "Short identity badge for CHARACTER: @name and its role or app skill."
  (concat "@" (symbol-name (lispm-character-name character))
          (cond ((lispm-character-skill character)
                 (concat " · " (lispm-character-skill character)))
                ((lispm-character-role character)
                 (concat " · " (symbol-name (lispm-character-role character))))
                (t ""))))

(defun lispm-desktop-characters--grid-tile (character selected-p)
  "Insert a portrait tile for CHARACTER in the SillyTavern-style avatar grid."
  (let* ((name (lispm-character-name character))
         (title (lispm-character-title* character))
         (tag (if (lispm-character-skill character)
                  (concat "@" (symbol-name name) " · app")
                (concat "@" (symbol-name name))))
         (start (point)))
    (if (or (lispm-desktop-tty-p) (not (display-images-p)))
        (let ((cell (format (if selected-p "[*%s %s]" "[ %s %s]")
                            (lispm-ui-icon 'character) title)))
          (insert (propertize cell 'face (if selected-p 'highlight 'lispm-ui-title))))
      (let* ((palette (or lispm-ui-current-palette
                          '(:chrome "#DDDDDD" :content "#FFFFFF" :outline "#000000"
                                    :text "#000000" :highlight "#000080" :highlight-text "#FFFFFF")))
             (w 128) (h 78)
             (svg (svg-create w h))
             (bg (if selected-p
                     (or (plist-get palette :content) "#FFFFFF")
                   (or (plist-get palette :chrome) "#DDDDDD")))
             (border (if selected-p
                         (or (plist-get palette :highlight) "#000080")
                       (or (plist-get palette :outline) "#000000")))
             (icon-file (ignore-errors
                          (lispm-ui-icon-file (cdr (lispm-desktop-characters--icons character)))))
             (font (lispm-ui-svg-font 'lispm-ui-title))
             (subfont (lispm-ui-svg-font 'lispm-ui-list)))
        (lispm-ui-svg-fill svg 0 0 w h bg)
        (svg-rectangle svg 0.5 0.5 (- w 1) (- h 1)
                       :fill "none" :stroke border :stroke-width (if selected-p 2 1))
        (when (and icon-file (file-readable-p icon-file))
          (lispm-ui-svg-emacs-image svg (create-image icon-file) (/ (- w 32) 2) 6 32 32))
        (lispm-ui-svg-label svg (lispm-desktop-characters--fit title (- w 12))
                            (/ w 2) 54 (or (plist-get palette :text) "#000000") font "middle")
        (lispm-ui-svg-label svg (lispm-desktop-characters--fit tag (- w 12))
                            (/ w 2) 70 (lispm-ui-grey palette #x66) subfont "middle")
        (insert (propertize title 'display `(image :type svg :ascent center
                                                   :data ,(with-temp-buffer
                                                            (svg-print svg)
                                                            (buffer-string)))))))
    (put-text-property start (point) 'lispm-desktop-characters-name name)
    (put-text-property start (point) 'mouse-face 'highlight)))

(defun lispm-desktop-characters--draw-grid (characters selected)
  "Draw CHARACTERS as a multi-column portrait grid, SELECTED highlighted."
  (let* ((width (lispm-desktop-characters--width))
         (cols (max 1 (/ (max 128 (- width 24)) 136)))
         (indent (lispm-desktop-px 12))
         (gap (lispm-desktop-px 8))
         (rows (seq-partition characters cols)))
    (dolist (row rows)
      (insert (propertize " " 'display `(space :width (,indent))))
      (cl-loop for character in row
               for rest on row
               do (lispm-desktop-characters--grid-tile character (eq character selected))
               when (cdr rest)
               do (insert (propertize " " 'display `(space :width (,gap)))))
      (insert "\n"))))

(defun lispm-desktop-characters--draw ()
  "Draw the list or grid of characters in this buffer, point on the one it
was on, and below it, who the one point is on is."
  (let* ((name (or (get-text-property (point) 'lispm-desktop-characters-name)
                   lispm-desktop-characters--selected))
         (characters (lispm-desktop-characters--listed))
         (selected (or (seq-find (lambda (character) (eq (lispm-character-name character) name)) characters)
                       (car characters)))
         (on-row (get-text-property (point) 'lispm-desktop-characters-name))
         (inhibit-read-only t))
    (erase-buffer)
    (setq lispm-desktop-characters--selected (and selected (lispm-character-name selected)))
    (if (eq lispm-desktop-characters--view 'grid)
        (lispm-desktop-characters--draw-grid characters selected)
      (dolist (character characters)
        (let ((start (point))
              (indent (lispm-desktop-px 12)))
          (insert (propertize " " 'display `(space :width (,indent)))
                  (lispm-desktop-characters--icon character 32)
                  (propertize " " 'display `(space :width (,indent)))
                  (propertize (lispm-character-title* character) 'face 'lispm-ui-title))
          (when-let* ((description (lispm-character-description character)))
            (insert (propertize " " 'display `(space :align-to (,(lispm-desktop-px 160))))
                    (propertize description 'face 'shadow)))
          (insert "\n")
          (put-text-property start (point) 'lispm-desktop-characters-name
                             (lispm-character-name character)))))
    (when selected
      (insert "\n")
      (lispm-desktop-characters--card selected))
    (goto-char (point-min))
    (when-let* ((at (and (or on-row (not (get-text-property (point) 'lispm-desktop-characters-name)))
                         name
                         (text-property-any (point-min) (point-max)
                                            'lispm-desktop-characters-name name))))
      (goto-char at))))

(defun lispm-desktop-characters--card-row (insert &optional thin)
  "Insert a row of the card, what INSERT, a function, inserts, between its
group box's sides; THIN makes it a gap of a few pixels."
  (let* ((side (or (lispm-ui-form-group 'side)
                   ;; No palette yet, as on a terminal without a theme's
                   ;; colours: the group box's side as text.
                   (lispm-ui-group-side 1)))
         (margin (lispm-desktop-px 12))
         (face (and thin '(:height 40))))
    (insert (propertize " " 'display `(space :align-to (,margin)) 'face face) side
            (propertize " " 'display `(space :width (,(lispm-desktop-px 10))) 'face face))
    (funcall insert)
    (insert (propertize " " 'display `(space :align-to (- right (,(+ margin 2)))) 'face face) side
            (if thin (propertize "\n" 'face face) "\n"))))

(defun lispm-desktop-characters--thinks (character)
  "What CHARACTER thinks with, and its role or skill, in words."
  (concat (cond ((lispm-character-skill character)
                 (concat (lispm-desktop-tr "Skill") ": " (lispm-character-skill character) " · "))
                ((lispm-character-role character)
                 (concat (lispm-desktop-tr "Role") ": "
                         (symbol-name (lispm-character-role character)) " · "))
                (t ""))
          (cond ((lispm-character-endpoint character)
                 (lispm-desktop-tr "Its own endpoint, %s" (plist-get (lispm-character-endpoint character) :url)))
                ((lispm-character-backend character)
                 (lispm-desktop-tr "The backend %s" (lispm-character-backend character)))
                (t (lispm-desktop-tr "LispM's model")))
          (if-let* ((model (lispm-character-model character))) (concat " · " model) "")
          (if-let* ((effort (lispm-character-effort character))) (concat " · " effort) "")
          (if (and (fboundp 'lispm-character-rag-enabled-p)
                   (lispm-character-rag-enabled-p character))
              (concat " · " (lispm-desktop-tr "Knowledge"))
            "")
          (if (and (fboundp 'lispm-character-comfyui-enabled-p)
                   (lispm-character-comfyui-enabled-p character))
              " · ComfyUI"
            "")))

(defun lispm-desktop-characters--conversation-line (conversation)
  "What the list says of CONVERSATION, as `lispm-character-conversations' gives it."
  (let ((agent (plist-get conversation :live)))
    (concat (if (plist-get conversation :home)
                (lispm-desktop-tr "At home")
              (lispm-desktop-tr "In %s" (abbreviate-file-name (plist-get conversation :root))))
            (propertize " · " 'face 'shadow)
            (propertize (cond ((and agent (not (eq (plist-get conversation :state) 'idle)))
                               (lispm-desktop-tr "working now"))
                              (agent (lispm-desktop-tr "open"))
                              ((plist-get conversation :time)
                               (lispm-desktop-format-time "%a %e %b %H:%M" (plist-get conversation :time)))
                              (t ""))
                        'face 'shadow))))

(defun lispm-desktop-characters--wrap-lines (text width &optional limit)
  "Split and wrap TEXT into lines fitting WIDTH pixels, at most LIMIT lines."
  (when (and text (not (string-blank-p text)))
    (let ((lines (mapcan (lambda (paragraph)
                           (let ((trimmed (string-trim paragraph)))
                             (if (string-empty-p trimmed)
                                 nil
                               (or (ignore-errors
                                     (lispm-ui-text-wrap trimmed (lambda (s) (<= (string-pixel-width s) width))))
                                   (list (lispm-desktop-characters--fit trimmed width))))))
                         (split-string (string-trim text) "\n+"))))
      (if limit (seq-take lines limit) lines))))

(defun lispm-desktop-characters--skill-info (character)
  "Return (:file FILE :summary TEXT :tools LIST) for CHARACTER's skill, or nil."
  (when-let* ((name (lispm-character-skill character))
              (skill (and (fboundp 'lispm-skills--find) (ignore-errors (lispm-skills--find name))))
              (file (plist-get skill :file)))
    (let* ((raw (and (fboundp 'lispm-skills--text) (ignore-errors (lispm-skills--text file))))
           (body (and raw (string-trim (replace-regexp-in-string
                                        "\\`\\(?:#\\+.*\n\\)+" ""
                                        (car (split-string raw "^\\* "))))))
           (tools (and (fboundp 'lispm-skills--index)
                       (ignore-errors (mapcar #'car (plist-get (lispm-skills--index skill) :tools))))))
      (list :file file
            :summary (or (and body (not (string-empty-p body)) body)
                         (plist-get skill :description))
            :tools tools))))

(defun lispm-desktop-characters--memories (character)
  "Personal memory entries of CHARACTER from its memory.org, as plists."
  (when (and (fboundp 'lispm-character-directory) (fboundp 'lispm-memory--entries))
    (let ((file (expand-file-name "memory.org"
                                  (lispm-character-directory (lispm-character-name character)))))
      (when (file-readable-p file)
        (with-temp-buffer
          (insert-file-contents file)
          (delay-mode-hooks (org-mode))
          (mapcar (lambda (entry) (plist-put entry :file file))
                  (ignore-errors (lispm-memory--entries (current-buffer)))))))))

(defun lispm-desktop-characters--tab-keymap (tab)
  "Keymap selecting TAB on click or Return."
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] (lambda () (interactive) (lispm-desktop-characters-select-tab tab)))
    (define-key map (kbd "RET") (lambda () (interactive) (lispm-desktop-characters-select-tab tab)))
    map))

(defun lispm-desktop-characters--card-tabs (character width)
  "Insert the tab strip of CHARACTER's card across WIDTH pixels."
  (let* ((current (or lispm-desktop-characters--tab 'all))
         (tabs `((,(lispm-desktop-tr "All") ,(eq current 'all)
                  keymap ,(lispm-desktop-characters--tab-keymap 'all)
                  mouse-face highlight
                  help-echo ,(lispm-desktop-tr "Next card tab"))
                 (,(if (lispm-character-skill character)
                       (lispm-desktop-tr "Skill")
                     (lispm-desktop-tr "Soul"))
                  ,(eq current 'soul)
                  keymap ,(lispm-desktop-characters--tab-keymap 'soul)
                  mouse-face highlight
                  help-echo ,(lispm-desktop-tr "Next card tab"))
                 (,(lispm-desktop-tr-in "agents' memory" "Memory") ,(eq current 'memory)
                  keymap ,(lispm-desktop-characters--tab-keymap 'memory)
                  mouse-face highlight
                  help-echo ,(lispm-desktop-tr "Next card tab"))
                 (,(lispm-desktop-tr "Knowledge") ,(eq current 'knowledge)
                  keymap ,(lispm-desktop-characters--tab-keymap 'knowledge)
                  mouse-face highlight
                  help-echo ,(lispm-desktop-tr "Next card tab"))
                 (,(lispm-desktop-tr "Conversations") ,(eq current 'conversations)
                  keymap ,(lispm-desktop-characters--tab-keymap 'conversations)
                  mouse-face highlight
                  help-echo ,(lispm-desktop-tr "Next card tab"))))
         (tab-width (if (lispm-desktop-tty-p)
                        (max 24 (/ (max 240 (- width 24)) (frame-char-width)))
                      (max 120 (- width 24)))))
    (dolist (row (split-string (lispm-ui-tabs tabs tab-width) "\n"))
      (lispm-desktop-characters--card-row (lambda () (insert row))))))

(defun lispm-desktop-characters--card-soul-section (character tab text-width heading line)
  "Render CHARACTER's Soul or Skill section for TAB using HEADING and LINE."
  (when (memq tab '(all soul))
    (let ((limit (if (eq tab 'all) 4 12)))
      (if (lispm-character-skill character)
          (let* ((info (lispm-desktop-characters--skill-info character))
                 (file (plist-get info :file))
                 (summary (or (plist-get info :summary) (lispm-character-description character)))
                 (tools (plist-get info :tools)))
            (when (or summary tools (eq tab 'soul))
              (lispm-desktop-characters--card-row #'ignore t)
              (funcall heading (lispm-desktop-tr "Skill"))
              (dolist (row (lispm-desktop-characters--wrap-lines summary text-width limit))
                (funcall line row nil file))
              (when tools
                (funcall line (propertize (lispm-desktop-tr "Tools: %s" (string-join tools ", "))
                                          'face 'shadow)
                         nil file))))
        (when-let* ((soul (lispm-character-soul character))
                    (rows (lispm-desktop-characters--wrap-lines soul text-width limit)))
          (lispm-desktop-characters--card-row #'ignore t)
          (funcall heading (lispm-desktop-tr "Soul"))
          (dolist (row rows)
            (funcall line row nil (lispm-character-file character))))
        (when-let* (((fboundp 'lispm-character-appearance))
                    (appearance (lispm-character-appearance character)))
          (funcall line
                   (propertize (lispm-desktop-tr "Appearance: %s"
                                                 (concat appearance
                                                         (if-let* ((wf (and (fboundp 'lispm-character-workflow)
                                                                            (lispm-character-workflow character))))
                                                             (concat " (" wf ")")
                                                           "")))
                               'face 'shadow)
                   nil (lispm-character-file character)))))))

(defun lispm-desktop-characters--card-memory-section (character tab text-width heading line)
  "Render CHARACTER's Self and Memory sections for TAB using HEADING and LINE."
  (when (memq tab '(all soul memory))
    (when-let* (((fboundp 'lispm-character-self))
                (self (lispm-character-self character))
                (self-file (and (fboundp 'lispm-character-directory)
                                (expand-file-name "self.org"
                                                  (lispm-character-directory
                                                   (lispm-character-name character)))))
                (rows (lispm-desktop-characters--wrap-lines
                       self text-width (if (eq tab 'all) 3 10))))
      (lispm-desktop-characters--card-row #'ignore t)
      (funcall heading (lispm-desktop-tr "In its own words"))
      (dolist (row rows)
        (funcall line row nil self-file))))
  (when (memq tab '(all memory))
    (let ((memories (lispm-desktop-characters--memories character)))
      (when (or memories (eq tab 'memory))
        (lispm-desktop-characters--card-row #'ignore t)
        (funcall heading (lispm-desktop-tr-in "agents' memory" "Memory"))
        (if (null memories)
            (funcall line (propertize (lispm-desktop-tr "No memories yet.") 'face 'shadow))
          (dolist (entry (seq-take memories (if (eq tab 'all) 4 10)))
            (let* ((tags (plist-get entry :tags))
                   (tag-str (if tags (concat "  :" (string-join tags ":") ":") ""))
                   (target (cons (plist-get entry :file) (plist-get entry :beg))))
              (funcall line
                       (concat (lispm-desktop-characters--fit
                                (concat "• " (plist-get entry :title))
                                (- text-width (string-pixel-width tag-str)))
                               (propertize tag-str 'face 'shadow))
                       nil target)
              (when (eq tab 'memory)
                (dolist (row (lispm-desktop-characters--wrap-lines
                              (plist-get entry :body) (- text-width 16) 2))
                  (funcall line (propertize (concat "  " row) 'face 'shadow) nil target))))))))))

(defun lispm-desktop-characters--card-knowledge-section (character tab text-width heading line)
  "Render CHARACTER's RAG Knowledge section for TAB using HEADING and LINE."
  (when (memq tab '(all knowledge))
    (let ((files (and (fboundp 'lispm-character-knowledge-files)
                      (ignore-errors (lispm-character-knowledge-files character))))
          (chunks (and (fboundp 'lispm-character-rag-chunks)
                       (ignore-errors (lispm-character-rag-chunks character)))))
      (when (or files (eq tab 'knowledge))
        (lispm-desktop-characters--card-row #'ignore t)
        (funcall heading (lispm-desktop-tr "Knowledge"))
        (if (null files)
            (funcall line (propertize (lispm-desktop-tr "No knowledge files yet.") 'face 'shadow))
          (dolist (chunk (seq-take chunks (if (eq tab 'all) 4 10)))
            (let* ((kws (plist-get chunk :keywords))
                   (kw-str (if kws (concat "  :" (string-join kws ":") ":") ""))
                   (file (plist-get chunk :file)))
              (funcall line
                       (concat (lispm-desktop-characters--fit
                                (concat "• " (file-name-nondirectory file) " · " (plist-get chunk :title))
                                (- text-width (string-pixel-width kw-str)))
                               (propertize kw-str 'face 'shadow))
                       nil file)
              (when (eq tab 'knowledge)
                (dolist (row (lispm-desktop-characters--wrap-lines
                              (plist-get chunk :text) (- text-width 16) 2))
                  (funcall line (propertize (concat "  " row) 'face 'shadow) nil file))))))))))

(defun lispm-desktop-characters--card-conversations-section (character tab text-width heading line)
  "Render CHARACTER's Conversations and Lately sections for TAB."
  (when (memq tab '(all conversations))
    (when (fboundp 'lispm-character-conversations)
      (let ((conversations (lispm-character-conversations character)))
        (when (or conversations (eq tab 'conversations))
          (lispm-desktop-characters--card-row #'ignore t)
          (funcall heading (lispm-desktop-tr "Conversations"))
          (if (null conversations)
              (funcall line (propertize (lispm-desktop-tr "No conversations yet.") 'face 'shadow))
            (dolist (conversation (seq-take conversations (if (eq tab 'all) 6 12)))
              (funcall line (lispm-desktop-characters--conversation-line conversation) conversation))))))
    (when (fboundp 'lispm-character-days)
      (when-let* ((days (lispm-character-days character (if (eq tab 'all) 4 12))))
        (lispm-desktop-characters--card-row #'ignore t)
        (funcall heading (lispm-desktop-tr "Lately"))
        (dolist (day days)
          (let ((episode-file (and (fboundp 'lispm-character-directory)
                                   (plist-get day :day)
                                   (expand-file-name
                                    (format "episodes/%s.org" (plist-get day :day))
                                    (lispm-character-directory (lispm-character-name character))))))
            (funcall line
                     (lispm-desktop-characters--day-line day text-width)
                     nil (and episode-file (file-readable-p episode-file) episode-file))))))))

(defun lispm-desktop-characters--card (character)
  "Insert who CHARACTER is, in a group box titled with its name: its picture,
what it is told to be, what it thinks with, its soul or skill, its memory,
its conversations and its days."
  (let* ((margin (lispm-desktop-px 12))
         (width (- (lispm-desktop-characters--width) (* 2 margin)))
         (text-width (max 80 (- width (lispm-desktop-px 48))))
         (tab (or lispm-desktop-characters--tab 'all))
         (title-line (concat (lispm-character-title* character)
                             "  " (lispm-desktop-characters--badge character)))
         (heading (lambda (text)
                    (lispm-desktop-characters--card-row
                     (lambda () (insert (propertize text 'face 'lispm-ui-title))))))
         (line (lambda (text &optional object file)
                 (lispm-desktop-characters--card-row
                  (lambda ()
                    (insert (propertize " " 'display `(space :width (,(lispm-desktop-px 12))))
                            (cond (object
                                   (propertize text 'lispm-desktop-characters-conversation object
                                               'mouse-face 'highlight
                                               'help-echo (lispm-desktop-tr "Return opens the conversation")))
                                  (file
                                   (propertize text 'lispm-desktop-characters-file file
                                               'mouse-face 'highlight
                                               'help-echo (lispm-desktop-tr "Return opens the file")))
                                  (t text))))))))
    (insert (propertize " " 'display `(space :align-to (,margin)))
            (lispm-ui-group-edge width (lispm-character-title* character))
            "\n")
    (lispm-desktop-characters--card-row #'ignore t)
    ;; Its picture in a well, beside who it is; on a text terminal, who it
    ;; is alone, a line each.
    (if (lispm-desktop-tty-p)
        (dolist (text (delq nil (list (propertize title-line 'face 'lispm-ui-title)
                                      (lispm-character-description character)
                                      (propertize (lispm-desktop-characters--thinks character)
                                                  'face 'shadow))))
          (lispm-desktop-characters--card-row (lambda () (insert text))))
      (lispm-desktop-characters--card-row
       (lambda ()
         (insert (if (lispm-desktop-tty-p)
                     ""
                   (propertize " " 'display (lispm-desktop-core--ui-form-well (lispm-character-avatar character))))
                 (propertize " " 'display `(space :width (,(lispm-desktop-px 12)))))
         (let ((lines (delq nil (list (propertize title-line 'face '(lispm-ui-title (:height 1.3)))
                                      (lispm-character-description character)
                                      (propertize (lispm-desktop-characters--thinks character)
                                                  'face 'shadow)))))
           ;; Beside the picture, one line under another, as tall as it.
           (insert (propertize " " 'display
                               `(image :type svg :ascent center
                                       :data ,(lispm-desktop-characters--lines-svg lines width))))))))
    (lispm-desktop-characters--card-row #'ignore t)
    (lispm-desktop-characters--card-tabs character width)
    ;; 1. Soul (for person characters) or Skill (for app characters).
    (lispm-desktop-characters--card-soul-section character tab text-width heading line)
    ;; 2. Self (in its own words) and Memory (Lorebook).
    (lispm-desktop-characters--card-memory-section character tab text-width heading line)
    ;; 3. Knowledge base (RAG lorebook and attached documents).
    (lispm-desktop-characters--card-knowledge-section character tab text-width heading line)
    ;; 4. Conversations & Lately (diary).
    (lispm-desktop-characters--card-conversations-section character tab text-width heading line)
    (lispm-desktop-characters--card-row #'ignore t)
    (insert (propertize " " 'display `(space :align-to (,margin)))
            (lispm-ui-group-edge width nil t)
            "\n")))

(defun lispm-desktop-characters--day-line (day width)
  "What the list says of DAY, a line of a character's diary, in WIDTH pixels:
when, and who asked what."
  (let* ((text (car (split-string (plist-get day :text) "\n")))
         (what (if (string-match "\\`In .*?, \\(.*?\\) asked: \\(.*\\)" text)
                   (let ((who (match-string 1 text))
                         (asked (match-string 2 text)))
                     (concat (if (equal who "the user") (lispm-desktop-tr "You") who) ": " asked))
                 text))
         (when (concat (unless (equal (plist-get day :day) (format-time-string "%Y-%m-%d"))
                         (concat (plist-get day :day) " "))
                       (car (split-string (plist-get day :title)))
                       "  ")))
    (concat (propertize when 'face 'shadow)
            (lispm-desktop-characters--fit what (- width (string-pixel-width when))))))

(defun lispm-desktop-characters--fit (text width)
  "TEXT, cut short with an ellipsis to fit in WIDTH pixels, as the list draws it."
  (if (<= (string-pixel-width text) width)
      text
    (let ((end (length text)))
      (while (and (> end 0) (> (string-pixel-width (concat (substring text 0 end) "…")) width))
        (setq end (1- end)))
      (concat (substring text 0 end) "…"))))

(defun lispm-desktop-characters--lines-svg (lines width)
  "SVG text of LINES, strings, one under another, in their faces' fonts."
  (let* ((palette lispm-ui-current-palette)
         (height (* (length lines) 20))
         (svg (svg-create (max 1 (- width 120)) height)))
    (cl-loop for text in lines
             for y from 15 by 20
             do (let* ((face (get-text-property 0 'face text))
                       (font (lispm-ui-svg-font
                              (if (eq face 'shadow) 'lispm-ui-list 'lispm-ui-title))))
                  (lispm-ui-svg-label svg (substring-no-properties text) 0 y
                                      (if (eq face 'shadow)
                                          (lispm-ui-grey palette #x66)
                                        (plist-get palette :text))
                                      (if (consp face)
                                          (plist-put (copy-sequence font) :size
                                                     (* 1.3 (plist-get font :size)))
                                        font)
                                      "start")))
    (with-temp-buffer (svg-print svg) (buffer-string))))

(provide 'lispm-desktop-characters-view)
;;; lispm-desktop-characters-view.el ends here
