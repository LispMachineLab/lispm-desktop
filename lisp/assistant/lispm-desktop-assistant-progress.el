;;; lispm-desktop-assistant-progress.el --- Setup progress and confirmation  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Report package progress and present update confirmations during setup.

;;; Code:

(require 'cl-lib)
(require 'face-remap)
(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-popup)
(require 'lispm-ui-modal)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-assistant-view "assistant/lispm-desktop-assistant-view")

(declare-function lispm-desktop-auth-prompt-active-p "lispm-desktop-auth" ())
(declare-function lispm-desktop-assistant--color-echo-area "lispm-desktop-assistant" (color))
(declare-function lispm-desktop-assistant--save-frame-colors "lispm-desktop-assistant" (frame))
(declare-function lispm-desktop-assistant--restore-frame-colors "lispm-desktop-assistant" ())
(declare-function lispm-desktop-assistant-available-p "lispm-desktop-assistant" ())
(declare-function lispm-desktop-assistant--root-frame "lispm-desktop-assistant" (&optional frame))
(declare-function lispm-desktop-assistant--open "lispm-desktop-assistant" ())
(declare-function lispm-desktop-assistant--show "lispm-desktop-assistant" (page focused pressed))
(declare-function lispm-desktop-assistant--visible-p "lispm-desktop-assistant" ())

(defvar lispm-desktop-assistant--setup-stage "Preparing setup")
(defvar lispm-desktop-assistant--last-done 0)
(defvar lispm-desktop-assistant--last-total 4)
(defvar lispm-desktop-assistant--package-count nil
  "Cons (INSTALLED . TOTAL) while installing archive packages during setup.")

(defconst lispm-desktop-assistant--stage-translations
  '((zh-Hans
     ("Preparing setup" . "正在准备设置…")
     ("Preparing common packages" . "正在准备常用软件包…")
     ("Setting up the desktop" . "正在设置桌面环境…")
     ("Setting up appearance and language" . "正在设置外观与语言…")
     ("Setting up terminal and language" . "正在设置终端与语言…")
     ("Finishing setup" . "正在完成设置…")
     ("Preparing password protection" . "正在准备密码保护…")
     ("Synchronous setup finished" . "基础设置已完成")
     ("Installing LispM Auth service…" . "正在安装 LispM 认证服务…")
     ("Installing the icon font…" . "正在安装图标字体…")
     ("Installing updates…" . "正在安装更新…")
     ("Installing component: %s…" . "正在安装组件：%s…")
     ("Updating component: %s…" . "正在更新组件：%s…")
     ("Update LispM Auth service to %s? " . "是否将 LispM 认证服务更新至 %s？")
     ("Update LispM Auth client to %s? " . "是否将 LispM 认证客户端更新至 %s？")
     ("Update component %s to its latest release? " . "是否将组件 %s 更新至最新版本？")
     ("Install LispM updates (%s) now? " . "是否现在安装 LispM 更新（%s）？")
     ("Installing package: %s (%d / %d)…" . "正在安装软件包：%s（%d / %d）…")
     ("Installing package: %s…" . "正在安装软件包：%s…")
     ("Compiling packages (%d / %d)…" . "正在编译软件包（%d / %d）…"))
    (zh-Hant
     ("Preparing setup" . "正在準備設定…")
     ("Preparing common packages" . "正在準備常用套件…")
     ("Setting up the desktop" . "正在設定桌面環境…")
     ("Setting up appearance and language" . "正在設定外觀與語言…")
     ("Setting up terminal and language" . "正在設定終端機與語言…")
     ("Finishing setup" . "正在完成設定…")
     ("Preparing password protection" . "正在準備密碼保護…")
     ("Synchronous setup finished" . "基礎設定已完成")
     ("Installing LispM Auth service…" . "正在安裝 LispM 認證服務…")
     ("Installing the icon font…" . "正在安裝圖示字型…")
     ("Installing updates…" . "正在安裝更新…")
     ("Installing component: %s…" . "正在安裝組件：%s…")
     ("Updating component: %s…" . "正在更新組件：%s…")
     ("Update LispM Auth service to %s? " . "是否將 LispM 認證服務更新至 %s？")
     ("Update LispM Auth client to %s? " . "是否將 LispM 認證用戶端更新至 %s？")
     ("Update component %s to its latest release? " . "是否將組件 %s 更新至最新版本？")
     ("Install LispM updates (%s) now? " . "是否現在安裝 LispM 更新（%s）？")
     ("Installing package: %s (%d / %d)…" . "正在安裝套件：%s（%d / %d）…")
     ("Installing package: %s…" . "正在安裝套件：%s…")
     ("Compiling packages (%d / %d)…" . "正在編譯套件（%d / %d）…"))
    (ja
     ("Preparing setup" . "セットアップを準備中…")
     ("Preparing common packages" . "基本パッケージを準備中…")
     ("Setting up the desktop" . "デスクトップを設定中…")
     ("Setting up appearance and language" . "外観と言語を設定中…")
     ("Setting up terminal and language" . "ターミナルと言語を設定中…")
     ("Finishing setup" . "セットアップを完了中…")
     ("Preparing password protection" . "パスワード保護を準備中…")
     ("Synchronous setup finished" . "基本セットアップ完了")
     ("Installing LispM Auth service…" . "LispM 認証サービスをインストール中…")
     ("Installing the icon font…" . "アイコンフォントをインストール中…")
     ("Installing updates…" . "アップデートをインストール中…")
     ("Installing component: %s…" . "コンポーネントをインストール中: %s…")
     ("Updating component: %s…" . "コンポーネントを更新中: %s…")
     ("Update LispM Auth service to %s? " . "LispM 認証サービスを %s に更新しますか？ ")
     ("Update LispM Auth client to %s? " . "LispM 認証クライアントを %s に更新しますか？ ")
     ("Update component %s to its latest release? " . "コンポーネント %s を最新リリースに更新しますか？ ")
     ("Install LispM updates (%s) now? " . "LispM のアップデート (%s) を今すぐインストールしますか？ ")
     ("Installing package: %s (%d / %d)…" . "パッケージをインストール中: %s (%d / %d)…")
     ("Installing package: %s…" . "パッケージをインストール中: %s…")
     ("Compiling packages (%d / %d)…" . "パッケージをコンパイル中 (%d / %d)…"))
    (fr
     ("Preparing setup" . "Préparation de la configuration…")
     ("Preparing common packages" . "Préparation des paquets courants…")
     ("Setting up the desktop" . "Configuration du bureau…")
     ("Setting up appearance and language" . "Configuration de l'apparence et de la langue…")
     ("Setting up terminal and language" . "Configuration du terminal et de la langue…")
     ("Finishing setup" . "Finalisation de la configuration…")
     ("Preparing password protection" . "Préparation de la protection par mot de passe…")
     ("Synchronous setup finished" . "Configuration terminée")
     ("Installing LispM Auth service…" . "Installation du service d'authentification LispM…")
     ("Installing the icon font…" . "Installation de la police d'icônes…")
     ("Installing updates…" . "Installation des mises à jour…")
     ("Installing component: %s…" . "Installation du composant : %s…")
     ("Updating component: %s…" . "Mise à jour du composant : %s…")
     ("Update LispM Auth service to %s? " . "Mettre à jour le service d'authentification LispM vers %s ? ")
     ("Update LispM Auth client to %s? " . "Mettre à jour le client d'authentification LispM vers %s ? ")
     ("Update component %s to its latest release? " . "Mettre à jour le composant %s vers sa dernière version ? ")
     ("Install LispM updates (%s) now? " . "Installer les mises à jour de LispM (%s) maintenant ? ")
     ("Installing package: %s (%d / %d)…" . "Installation du paquet : %s (%d / %d)…")
     ("Installing package: %s…" . "Installation du paquet : %s…")
     ("Compiling packages (%d / %d)…" . "Compilation des paquets (%d / %d)…"))
    (de
     ("Preparing setup" . "Einrichtung wird vorbereitet …")
     ("Preparing common packages" . "Standardpakete werden vorbereitet …")
     ("Setting up the desktop" . "Schreibtisch wird eingerichtet …")
     ("Setting up appearance and language" . "Erscheinungsbild und Sprache werden eingerichtet …")
     ("Setting up terminal and language" . "Terminal und Sprache werden eingerichtet …")
     ("Finishing setup" . "Einrichtung wird abgeschlossen …")
     ("Preparing password protection" . "Passwortschutz wird vorbereitet …")
     ("Synchronous setup finished" . "Einrichtung abgeschlossen")
     ("Installing LispM Auth service…" . "LispM-Authentifizierungsdienst wird installiert …")
     ("Installing the icon font…" . "Symbolschriftart wird installiert …")
     ("Installing updates…" . "Updates werden installiert …")
     ("Installing component: %s…" . "Komponente wird installiert: %s …")
     ("Updating component: %s…" . "Komponente wird aktualisiert: %s …")
     ("Update LispM Auth service to %s? " . "LispM-Authentifizierungsdienst auf %s aktualisieren? ")
     ("Update LispM Auth client to %s? " . "LispM-Authentifizierungs-Client auf %s aktualisieren? ")
     ("Update component %s to its latest release? " . "Komponente %s auf die neueste Version aktualisieren? ")
     ("Install LispM updates (%s) now? " . "LispM-Updates (%s) jetzt installieren? ")
     ("Installing package: %s (%d / %d)…" . "Paket wird installiert: %s (%d / %d) …")
     ("Installing package: %s…" . "Paket wird installiert: %s …")
     ("Compiling packages (%d / %d)…" . "Pakete werden kompiliert (%d / %d) …"))))

(defun lispm-desktop-assistant--tr-status (status &rest args)
  "Translate setup STATUS with ARGS in the desktop's current language."
  (let* ((lang (and (fboundp 'lispm-desktop-current-language)
                    (ignore-errors (lispm-desktop-current-language))))
         (lang-sym (if (symbolp lang) lang (and (stringp lang) (intern lang))))
         (table (alist-get lang-sym lispm-desktop-assistant--stage-translations))
         (template (or (cdr (assoc status table)) status)))
    (cond
     (args (apply #'format template args))
     ((and (stringp status)
           (string-match "\\`\\(Installing component\\|Updating component\\): \\(.*\\)…\\'" status))
      (lispm-desktop-assistant--tr-status
       (concat (match-string 1 status) ": %s…")
       (match-string 2 status)))
     (t template))))

(defun lispm-desktop-assistant--update-page (&optional status)
  "Return the progress page shown when setup installs or updates components."
  (let* ((answers (mapcar (lambda (question)
                            (cons (car question)
                                  (if (boundp (car question))
                                      (symbol-value (car question))
                                    (lispm-desktop-assistant-default question))))
                          lispm-desktop-assistant-questions))
         (page (lispm-desktop-assistant--done-page
                lispm-desktop-assistant-questions answers)))
    (setq page (plist-put page :progress lispm-desktop-assistant--last-done))
    (setq page (plist-put page :total (max 1 lispm-desktop-assistant--last-total)))
    (setq page (plist-put page :status
                          (and status (lispm-desktop-assistant--tr-status status))))
    page))

(defun lispm-desktop-assistant--activate-frame (frame)
  "Make FRAME visible and active on the desktop, including when started hidden."
  (when (frame-live-p frame)
    (unless (frame-visible-p frame)
      (make-frame-visible frame))
    (raise-frame frame)
    (select-frame-set-input-focus frame)))

(defun lispm-desktop-assistant--auth-active-p ()
  "Return non-nil when an Auth password prompt or lock screen is active."
  (and (fboundp 'lispm-desktop-auth-prompt-active-p)
       (lispm-desktop-auth-prompt-active-p)))

(defun lispm-desktop-assistant-ensure-progress (&optional status)
  "Ensure the assistant's Platinum progress page is visible during setup.
Optional STATUS updates the setup stage label when non-nil."
  (when (and (not noninteractive)
             (not (daemonp))
             (not (equal (terminal-name) "initial_terminal"))
             (not (lispm-desktop-assistant--focus-mode-p))
             (not (lispm-desktop-assistant--auth-active-p))
             (or (lispm-desktop-assistant-available-p)
                 (not (display-graphic-p))))
    (let ((root (lispm-desktop-assistant--root-frame)))
      (when (and (frame-live-p root) (not (eq root (selected-frame))))
        (select-frame root))
      (unless (frame-visible-p (selected-frame))
        (lispm-desktop-assistant--activate-frame (selected-frame))))
    (unless (lispm-desktop-assistant--visible-p)
      (lispm-desktop-assistant--open)
      (setq lispm-desktop-assistant--last-page
            (lispm-desktop-assistant--update-page
             (or status lispm-desktop-assistant--setup-stage))))
    (let ((page (copy-sequence lispm-desktop-assistant--last-page)))
      (when status
        (setq page (plist-put page :status
                              (lispm-desktop-assistant--tr-status status))))
      (lispm-desktop-assistant--show page nil nil))))

(defun lispm-desktop-assistant--focus-mode-p ()
  "Return non-nil when LispM runs in or is starting as Focus Mode."
  (if (bound-and-true-p lispm-desktop-started-as)
      (eq lispm-desktop-started-as 'terminal)
    (eq (or (and (fboundp 'lispm-desktop-start-as--argument)
                 (lispm-desktop-start-as--argument (cdr command-line-args)))
            (bound-and-true-p lispm-desktop-start-as))
        'terminal)))

(defun lispm-desktop-assistant--tty-alert (icon message buttons &optional detail)
  "Render a visual text alert in the selected window when child frames lack."
  (let* ((default (nth 1 (seq-find (lambda (b) (eq (nth 2 b) 'default)) buttons)))
         (cancel (nth 1 (seq-find (lambda (b) (eq (nth 2 b) 'cancel)) buttons)))
         (values (mapcar #'cadr buttons))
         (desktop (or (plist-get lispm-ui-current-palette :desktop) "#666699"))
         (buf (generate-new-buffer " *lispm-tty-alert*"))
         (win (selected-window))
         (old-buf (window-buffer win))
         (old-ded (window-dedicated-p win))
         (pressed nil)
         (focused default)
         (choice cancel))
    (with-current-buffer buf
      (face-remap-add-relative 'default :background desktop)
      (face-remap-add-relative 'fringe :background desktop)
      (setq-local mode-line-format nil
                  header-line-format nil
                  tab-line-format nil
                  cursor-type nil
                  truncate-lines t))
    (unwind-protect
        (cl-flet ((redraw ()
                    (with-current-buffer buf
                      (let ((inhibit-read-only t)
                            (box (lispm-desktop-core--ui-alert-text icon message detail buttons
                                                                    pressed focused))
                            (win-w (window-body-width win))
                            (win-h (window-body-height win)))
                        (erase-buffer)
                        (let* ((lines (split-string box "\n"))
                               (box-h (length lines))
                               (box-w (if lines (string-width (car lines)) 0))
                               (pad-top (max 0 (/ (- win-h box-h) 2)))
                               (pad-left (make-string (max 0 (/ (- win-w box-w) 2)) ?\s)))
                          (insert (make-string pad-top ?\n))
                          (dolist (line lines)
                            (insert pad-left line "\n")))
                        (goto-char (point-min))))
                    (set-window-dedicated-p win nil)
                    (set-window-buffer win buf)
                    (redisplay t)))
          (redraw)
          (catch 'done
            (while t
              (let* ((event (lispm-ui-modal-read))
                     (role (lispm-ui-modal-role event))
                     (step (lispm-ui-modal-step event)))
                (cond
                 ((seq-find (lambda (b) (memql event (nthcdr 3 b))) buttons)
                  (setq choice (nth 1 (seq-find (lambda (b) (memql event (nthcdr 3 b))) buttons)))
                  (throw 'done nil))
                 ((and (eq role 'cancel) (or cancel default))
                  (setq choice (or cancel default))
                  (throw 'done nil))
                 ((and (eq role 'confirm) default)
                  (setq choice default)
                  (throw 'done nil))
                 (step
                  (setq focused (nth (lispm-ui-modal-cycle (seq-position values focused)
                                                           step (length values))
                                     values))
                  (redraw))
                 ((and focused (eq role 'press))
                  (setq choice focused)
                  (throw 'done nil)))))))
      (when (window-live-p win)
        (set-window-buffer win old-buf)
        (set-window-dedicated-p win old-ded))
      (when (buffer-live-p buf)
        (kill-buffer buf)))
    choice))

(defun lispm-desktop-assistant--prepare-focus-backdrop ()
  "Show a clean modeline-free, cursor-free backdrop in Focus Mode during setup."
  (when (and (not noninteractive)
             (not (equal (terminal-name) "initial_terminal"))
             (or (bound-and-true-p lispm-desktop-setup--in-progress)
                 (not (bound-and-true-p lispm-desktop--set-up))))
    (let ((root (lispm-desktop-assistant--root-frame)))
      (when (and (frame-live-p root) (not (eq root (selected-frame))))
        (select-frame root)))
    (let ((window (selected-window))
          (backdrop (get-buffer-create " *lispm-focus-backdrop*")))
      (with-current-buffer backdrop
        (setq-local mode-line-format nil
                    header-line-format nil
                    tab-line-format nil
                    cursor-type nil
                    cursor-in-non-selected-windows nil
                    evil-emacs-state-cursor '(nil)
                    evil-normal-state-cursor '(nil)
                    evil-insert-state-cursor '(nil)
                    evil-motion-state-cursor '(nil)
                    truncate-lines t
                    left-fringe-width 0
                    right-fringe-width 0
                    left-margin-width 0
                    right-margin-width 0
                    vertical-scroll-bar nil
                    horizontal-scroll-bar nil))
      (when (window-live-p window)
        (set-window-dedicated-p window nil)
        (ignore-errors (delete-other-windows window))
        (setq window (selected-window))
        (set-window-dedicated-p window nil)
        (set-window-buffer window backdrop)
        (set-window-scroll-bars window 0 nil 0 nil)
        (set-window-fringes window 0 0)
        (set-window-margins window 0 0)
        (internal-show-cursor window nil)
        (redisplay t)))))

(defun lispm-desktop-assistant--init-backdrop-buffer (backdrop desktop)
  "Configure BACKDROP buffer with DESKTOP background and hidden chrome/cursors."
  (with-current-buffer backdrop
    (setq-local face-remapping-alist
                `((default (:background ,desktop) default)
                  (fringe (:background ,desktop) fringe))
                mode-line-format nil
                header-line-format nil
                tab-line-format nil
                cursor-type nil
                cursor-in-non-selected-windows nil
                evil-emacs-state-cursor '(nil)
                evil-normal-state-cursor '(nil)
                evil-insert-state-cursor '(nil)
                evil-motion-state-cursor '(nil)
                truncate-lines t
                left-fringe-width 0
                right-fringe-width 0
                left-margin-width 0
                right-margin-width 0
                vertical-scroll-bar nil
                horizontal-scroll-bar nil)))

(defun lispm-desktop-assistant--prepare-confirm-backdrop ()
  "Ensure a clean desktop backdrop in the selected window while confirming.
Return a cleanup function restoring the window's prior state."
  (let ((was-visible (lispm-desktop-assistant--visible-p))
        (in-setup (or (bound-and-true-p lispm-desktop-setup--in-progress)
                      (not (bound-and-true-p lispm-desktop--set-up)))))
    (if (or (equal (terminal-name) "initial_terminal")
            (and (not was-visible) (not in-setup)))
        #'ignore
      (let ((root (lispm-desktop-assistant--root-frame)))
        (when (and (frame-live-p root) (not (eq root (selected-frame))))
          (select-frame root)))
      (unless custom-enabled-themes
        (add-to-list 'custom-theme-load-path (expand-file-name "themes/" lispm-desktop-directory))
        (with-demoted-errors "LispM's Setup Assistant could not load Platinum: %S"
          (load-theme 'platinum t)))
      (unless lispm-ui-current-palette
        (lispm-ui-palette-update))
      (let* ((palette (or (bound-and-true-p lispm-ui-current-palette)
                          (bound-and-true-p lispm-ui-platinum-palette)))
             (desktop (or (plist-get palette :desktop) "#6E6E6E"))
             (frame (selected-frame))
             (window (selected-window))
             (backdrop (get-buffer-create " *lispm-confirm-backdrop*")))
        (lispm-desktop-assistant--save-frame-colors frame)
        (set-frame-parameter frame 'background-color desktop)
        (set-face-background 'fringe desktop frame)
        (lispm-desktop-assistant--color-echo-area desktop)
        (lispm-desktop-assistant--init-backdrop-buffer backdrop desktop)
        (let ((message-log-max nil))
          (message nil))
        (cond
         (was-visible
          ;; Temporarily clear the setup card so the alert dialog does not
          ;; collide with the "Setting LispM up…" window underneath.
          (with-current-buffer (window-buffer lispm-desktop-assistant--window)
            (let ((inhibit-read-only t))
              (erase-buffer)))
          (setq lispm-desktop-assistant--shown nil)
          (when (and (window-parameter lispm-desktop-assistant--window
                                       'lispm-desktop-platinum-scroll-frame)
                     (fboundp 'lispm-desktop-platinum-scroll-sync))
            (lispm-desktop-platinum-scroll-sync))
          (set-window-scroll-bars lispm-desktop-assistant--window 0 nil 0 nil)
          (internal-show-cursor lispm-desktop-assistant--window nil)
          (redisplay t)
          (lambda ()
            (when (buffer-live-p backdrop)
              (kill-buffer backdrop))
            (when (and (lispm-desktop-assistant--visible-p)
                       lispm-desktop-assistant--last-page)
              (lispm-desktop-assistant--show lispm-desktop-assistant--last-page nil nil))))
         (t
          (set-window-dedicated-p window nil)
          (ignore-errors (delete-other-windows window))
          (setq window (selected-window))
          (set-window-dedicated-p window nil)
          (set-window-buffer window backdrop)
          (when (and (window-parameter window 'lispm-desktop-platinum-scroll-frame)
                     (fboundp 'lispm-desktop-platinum-scroll-sync))
            (lispm-desktop-platinum-scroll-sync))
          (set-window-scroll-bars window 0 nil 0 nil)
          (set-window-fringes window 0 0)
          (set-window-margins window 0 0)
          (internal-show-cursor window nil)
          (redisplay t)
          (lambda ()
            (when (window-live-p window)
              (internal-show-cursor window t))
            (unless (lispm-desktop-assistant--visible-p)
              (lispm-desktop-assistant--restore-frame-colors)))))))))

(defun lispm-desktop-assistant-confirm-update (template &rest args)
  "Confirm an update with TEMPLATE and ARGS.
In GUI and TUI Desktop Mode, display a visual Mac OS 9 alert dialog;
in Focus Mode, prompt with `y-or-n-p'."
  (if noninteractive
      t
    (let* ((question (apply #'lispm-desktop-assistant--tr-status template args))
           (trimmed (string-trim question)))
      (cond
       ((or (lispm-desktop-assistant--focus-mode-p)
            (and (not (subrp (symbol-function 'y-or-n-p)))
                 (not (byte-code-function-p (symbol-function 'y-or-n-p)))
                 (or (equal (terminal-name) "initial_terminal")
                     (not (lispm-ui-popup-available-p)))))
        (let ((win (selected-window)))
          (when (lispm-desktop-assistant--focus-mode-p)
            (lispm-desktop-assistant--prepare-focus-backdrop))
          (unwind-protect
              (let ((use-dialog-box nil))
                (y-or-n-p question))
            (when (window-live-p win)
              (internal-show-cursor win t)))))
       (t
        (let ((restore (lispm-desktop-assistant--prepare-confirm-backdrop)))
          (unwind-protect
              (progn
                (unless (frame-visible-p (selected-frame))
                  (lispm-desktop-assistant--activate-frame (selected-frame))
                  (redisplay t))
                (let* ((lispm-ui-current-palette
                        (or (bound-and-true-p lispm-ui-current-palette)
                            (bound-and-true-p lispm-ui-platinum-palette)))
                       (buttons `((,(lispm-desktop-tr "Later") later cancel ?n ?N)
                                  (,(lispm-desktop-tr "Update") update default ?y ?Y))))
                  (eq 'update
                      (if (lispm-ui-popup-available-p)
                          (lispm-ui-alert 'note trimmed buttons)
                        (lispm-desktop-assistant--tty-alert 'note trimmed buttons)))))
            (funcall restore))))))))

(defun lispm-desktop-assistant-progress (done total status)
  "Show DONE of TOTAL synchronous setup stages and STATUS on the page."
  (setq lispm-desktop-assistant--setup-stage status
        lispm-desktop-assistant--last-done done
        lispm-desktop-assistant--last-total total
        lispm-desktop-assistant--package-count nil)
  (when (lispm-desktop-assistant--visible-p)
    (let ((page (copy-sequence lispm-desktop-assistant--last-page)))
      (setq page (plist-put page :progress done)
            page (plist-put page :subprogress 0.0)
            page (plist-put page :total total)
            page (plist-put page :message nil)
            page (plist-put page :status (lispm-desktop-assistant--tr-status status)))
      (lispm-desktop-assistant--show page nil nil))))

(defun lispm-desktop-assistant-compile-progress (done total)
  "Update setup page with parallel compilation progress DONE of TOTAL files."
  (when (and (lispm-desktop-assistant--visible-p)
             lispm-desktop-assistant--last-page)
    (let ((page (copy-sequence lispm-desktop-assistant--last-page)))
      (setq page (plist-put page :subprogress (* 0.95 (/ (float done) (float (max 1 total)))))
            page (plist-put page :status
                            (lispm-desktop-assistant--tr-status
                             "Compiling packages (%d / %d)…" done total)))
      (lispm-desktop-assistant--show page nil nil))))

(defvar lispm-desktop-assistant--capturing-message nil)

(defun lispm-desktop-assistant--package-message (original format-string &rest args)
  "Display package ORIGINAL's FORMAT-STRING and ARGS on the setup page."
  (if (or inhibit-message lispm-desktop-assistant--capturing-message
          (not (stringp format-string)))
      (apply original format-string args)
    (let ((inhibit-message t)
          (lispm-desktop-assistant--capturing-message t))
      (prog1 (apply original format-string args)
        (when-let* ((message (condition-case nil
                                 (apply #'format-message format-string args)
                               (error nil)))
                    ((not (string-empty-p message)))
                    ((lispm-desktop-assistant--visible-p))
                    (page lispm-desktop-assistant--last-page))
          (lispm-desktop-assistant--show
           (plist-put (copy-sequence page)
                      :message (lispm-desktop-assistant--tr-status message))
           nil nil))))))

(defvar lispm-desktop-assistant--package-depth 0)

;; Only package.el's installation hooks call this advice.  Loading an
;; assistant page alone should leave the package manager unloaded.
(declare-function package-desc-p "package" (object))
(declare-function package-desc-name "package" (desc))
(declare-function package-compute-transaction "package" (packages requirements &optional seen))
(declare-function lispm-desktop-deps--required "lispm-desktop-deps" ())

(defun lispm-desktop-assistant--package-operation (original &rest args)
  "Capture messages and update progress during package operation ORIGINAL.
ARGS are forwarded to ORIGINAL."
  (if (lispm-desktop-assistant--auth-active-p)
      (apply original args)
    (when (and (bound-and-true-p lispm-desktop-setup--in-progress)
               (not (lispm-desktop-assistant--visible-p)))
      (lispm-desktop-assistant-ensure-progress lispm-desktop-assistant--setup-stage))
    (when (and (lispm-desktop-assistant--visible-p)
               (package-desc-p (car args))
               lispm-desktop-assistant--last-page)
      (let* ((desc (car args))
             (name (package-desc-name desc))
             (counts (or lispm-desktop-assistant--package-count
                         (setq lispm-desktop-assistant--package-count
                               (cons 0 (max 1 (length (ignore-errors
                                                        (when (fboundp 'lispm-desktop-deps--required)
                                                          (package-compute-transaction
                                                           nil (lispm-desktop-deps--required))))))))))
             (installed (1+ (car counts)))
             (total (max installed (cdr counts)))
             (page (copy-sequence lispm-desktop-assistant--last-page)))
        (setcar counts installed)
        (setcdr counts total)
        (setq page (plist-put page :subprogress (* 0.9 (/ (float installed) (float total))))
              page (plist-put page :status
                              (if (> total 1)
                                  (lispm-desktop-assistant--tr-status
                                   "Installing package: %s (%d / %d)…" name installed total)
                                (lispm-desktop-assistant--tr-status
                                 "Installing package: %s…" name))))
        (lispm-desktop-assistant--show page nil nil)))
    (if (or (not (lispm-desktop-assistant--visible-p))
            (> lispm-desktop-assistant--package-depth 0))
        (apply original args)
      (let ((lispm-desktop-assistant--package-depth (1+ lispm-desktop-assistant--package-depth)))
        (advice-add 'message :around #'lispm-desktop-assistant--package-message)
        (unwind-protect (apply original args)
          (advice-remove 'message #'lispm-desktop-assistant--package-message))))))

(provide 'lispm-desktop-assistant-progress)
;;; lispm-desktop-assistant-progress.el ends here
