;;; lispm-desktop-test-requirements.el --- Requirements tests  -*- lexical-binding: t; -*-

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

;;;; Needs

(defconst lispm-desktop-test--needs
  '((program "lispm-test-player" :for "playing music" :brew "lispm-test-player"
             :instead ("lispm-test-stand-in") :more "seeking")
    (program "lispm-test-tagger" :for "reading tags" :brew "lispm-test-tagger"))
  "What an app's catalog says it needs, for the tests.")

(ert-deftest lispm-desktop-test-needs-declared ()
  "A catalog declares what an app needs: each of a kind, with what it is
for, what installs it and what may stand in for it; those malformed are
not taken."
  (should (lispm-desktop-needs-list-valid-p lispm-desktop-test--needs))
  (should (lispm-desktop-needs-list-valid-p nil))
  (should (lispm-desktop-needs-valid-p '(application "Spotify" :for "playing" :cask "spotify"
                                                     :bundle "com.spotify.client")))
  (should (lispm-desktop-needs-valid-p '(library "libvterm" :for "terminals" :brew "libvterm"
                                                 :file "lib/libvterm.dylib")))
  (should-not (lispm-desktop-needs-valid-p '(program "mpv" :brew "mpv")))
  (should-not (lispm-desktop-needs-valid-p '(widget "mpv" :for "playing")))
  (should-not (lispm-desktop-needs-valid-p '("mpv" :for "playing")))
  (should-not (lispm-desktop-needs-valid-p '(program "mpv" :for "playing" :instead "afplay")))
  (should-not (lispm-desktop-needs-valid-p '(program "mpv" :for "playing" :commands ("play"))))
  (should (lispm-desktop-needs-valid-p '(library "TDLib" :for "Telegram" :brew "tdlib" :head t)))
  (should-not (lispm-desktop-needs-valid-p '(library "TDLib" :for "Telegram" :brew "tdlib" :head "yes")))
  (should (lispm-desktop-needs-valid-p '(program "rotom" :for "models" :cargo "rotom")))
  (should-not (lispm-desktop-needs-valid-p '(program "rotom" :for "models" :cargo "rotom; rm -rf ~")))
  (should-not (lispm-desktop-needs-valid-p '(library "libgw" :for "models" :cargo "gw")))
  (should-not (lispm-desktop-store--item-valid-p
               '(emms :kind app :name "EMMS" :command emms :needs (("mpv"))))))

(ert-deftest lispm-desktop-test-needs-stand ()
  "A need is present, missing with a stand-in installed, or missing; what
is said of it says which, and the App Store installs those missing or
copies the commands installing them."
  (let ((system-type 'gnu/linux))
    (cl-letf (((symbol-function 'executable-find) (lambda (name &rest _) (equal name "lispm-test-stand-in"))))
      (pcase-let ((`(,player ,tagger) lispm-desktop-test--needs))
        (should (eq (lispm-desktop-needs-state player) 'instead))
        (should (eq (lispm-desktop-needs-state tagger) 'missing))
        (should (equal (lispm-desktop-needs-missing lispm-desktop-test--needs) (list tagger)))
        (should (equal (lispm-desktop-needs-missing lispm-desktop-test--needs t) lispm-desktop-test--needs))
        (should (equal (lispm-desktop-needs-text "EMMS" player)
                       "EMMS uses lispm-test-stand-in for playing music; lispm-test-player would add seeking."))
        (should (equal (lispm-desktop-needs-text "EMMS" tagger) "EMMS needs lispm-test-tagger for reading tags."))
        (should (equal (lispm-desktop-needs-install-command tagger) "brew install lispm-test-tagger")))
      (let ((props `(:kind app :name "EMMS" :description "Music." :needs ,lispm-desktop-test--needs)))
        (should (equal (lispm-desktop-store--install-commands props)
                       "brew install lispm-test-player && brew install lispm-test-tagger"))
        (should (equal (lispm-desktop-store--needs-to-install props) lispm-desktop-test--needs))
        (should (string-search "It needs lispm-test-tagger for reading tags." (lispm-desktop-store--description props)))
        (should (string-search "With it, lispm-test-tagger, for reading tags: brew install lispm-test-tagger."
                               (lispm-desktop-store--preview (cons 'emms props))))))
    (cl-letf (((symbol-function 'executable-find) #'always))
      (should-not (lispm-desktop-store--install-commands
                   `(:kind app :name "EMMS" :needs ,lispm-desktop-test--needs))))))

(ert-deftest lispm-desktop-test-needs-command-line-tools ()
  "On macOS a program of Apple's command line tools is missing while they
are, though its name on PATH is found: it is Apple's, offering the tools."
  (let ((system-type 'darwin))
    (cl-letf (((symbol-function 'executable-find) #'always)
              ((symbol-function 'lispm-desktop-needs-command-line-tools-p) #'ignore))
      (should-not (lispm-desktop-needs-present-p '(program "git" :for "keeping history" :xcode t)))
      (should (lispm-desktop-needs-present-p '(program "git" :for "keeping history"))))
    (should (equal (lispm-desktop-needs-install-command '(program "git" :for "keeping history" :xcode t))
                   "xcode-select --install"))
    (should (equal (lispm-desktop-needs-install-command '(library "TDLib" :for "Telegram" :brew "tdlib" :head t))
                   "brew install --HEAD tdlib"))))

(ert-deftest lispm-desktop-test-needs-on-gnu-linux ()
  "On GNU/Linux a program of Apple's command line tools is a program as
any other; casks and Apple's tools are neither installed nor offered
there; Homebrew is found where it installs there."
  (let ((git '(program "git" :for "keeping history" :xcode t))
        (spotify '(application "Spotify" :for "playing Spotify" :cask "spotify")))
    (let ((system-type 'gnu/linux))
      (cl-letf (((symbol-function 'executable-find) #'always)
                ((symbol-function 'lispm-desktop-needs-command-line-tools-p) #'ignore))
        (should (lispm-desktop-needs-present-p git)))
      (dolist (need (list git spotify))
        (should-not (lispm-desktop-needs-installable-p need))
        (should-not (lispm-desktop-needs-install-command need)))
      (should-not (string-search "Homebrew" (lispm-desktop-needs-detail (list spotify))))
      (should (lispm-desktop-needs-installable-p '(program "mpv" :for "playing videos" :brew "mpv")))
      (let ((exec-path exec-path)
            (process-environment (copy-sequence process-environment)))
        (cl-letf (((symbol-function 'executable-find) #'ignore)
                  ((symbol-function 'file-executable-p)
                   (lambda (file) (equal file "/home/linuxbrew/.linuxbrew/bin/brew"))))
          (should (equal (lispm-desktop-needs-brew) "/home/linuxbrew/.linuxbrew/bin/brew"))
          (should (member "/home/linuxbrew/.linuxbrew/bin/" exec-path)))))
    (let ((system-type 'darwin))
      (should (lispm-desktop-needs-installable-p spotify))
      (should (equal (lispm-desktop-needs-install-command spotify) "brew install --cask spotify")))))

(ert-deftest lispm-desktop-test-needs-on-freebsd ()
  "On FreeBSD without Homebrew, brew formulae and casks are not auto-installed
and show FreeBSD `pkg install' hints instead of offering Homebrew."
  (let ((mpv '(program "mpv" :for "playing videos" :brew "mpv"))
        (custom-pkg '(program "rg" :for "searching" :brew "ripgrep" :pkg "ripgrep"))
        (spotify '(application "Spotify" :for "playing Spotify" :cask "spotify"))
        (rotom '(program "rotom" :for "running tasks" :cargo "rotom")))
    (let ((system-type 'berkeley-unix))
      (cl-letf (((symbol-function 'lispm-desktop-needs-brew) #'ignore)
                ((symbol-function 'lispm-desktop-needs--in-cargo-directory) #'ignore)
                ((symbol-function 'executable-find) #'ignore))
        (should-not (lispm-desktop-needs-installable-p mpv))
        (should (equal (lispm-desktop-needs-install-command mpv) "pkg install mpv"))
        (should (equal (lispm-desktop-needs-install-command custom-pkg) "pkg install ripgrep"))
        (should-not (string-search "Homebrew" (lispm-desktop-needs-detail (list mpv))))
        (should-not (lispm-desktop-needs-installable-p spotify))
        (should-not (lispm-desktop-needs-install-command spotify))
        (should-not (lispm-desktop-needs-installable-p rotom))
        (should (equal (lispm-desktop-needs-install-command rotom)
                       "pkg install rust && cargo install --locked rotom")))
      ;; Cargo discovered in ~/.cargo/bin makes cargo needs installable.
      (cl-letf (((symbol-function 'lispm-desktop-needs-brew) #'ignore)
                ((symbol-function 'executable-find) #'ignore)
                ((symbol-function 'lispm-desktop-needs--in-cargo-directory)
                 (lambda (name) (and (equal name "cargo") "/home/user/.cargo/bin/cargo"))))
        (should (lispm-desktop-needs-installable-p rotom))
        (should (equal (lispm-desktop-needs-install-command rotom) "cargo install --locked rotom")))
      ;; Libraries installed under /usr/local on FreeBSD are recognized.
      (cl-letf (((symbol-function 'lispm-desktop-needs-brew) #'ignore)
                ((symbol-function 'file-exists-p)
                 (lambda (path) (equal path "/usr/local/lib/libvterm.so"))))
        (should (lispm-desktop-needs-present-p
                 '(library "libvterm" :for "drawing terminals" :brew "libvterm" :file "lib/libvterm.so")))))))

(ert-deftest lispm-desktop-test-needs-on-netbsd ()
  "On NetBSD without Homebrew, brew formulae and casks are not auto-installed
and show NetBSD `pkgin install' hints instead of offering Homebrew."
  (let ((mpv '(program "mpv" :for "playing videos" :brew "mpv"))
        (custom-pkg '(program "rg" :for "searching" :brew "ripgrep" :pkg "ripgrep"))
        (spotify '(application "Spotify" :for "playing Spotify" :cask "spotify"))
        (rotom '(program "rotom" :for "running tasks" :cargo "rotom")))
    (let ((system-type 'berkeley-unix)
          (system-configuration "x86_64--netbsd"))
      (should (lispm-desktop-netbsd-p))
      (cl-letf (((symbol-function 'lispm-desktop-needs-brew) #'ignore)
                ((symbol-function 'lispm-desktop-needs--in-cargo-directory) #'ignore)
                ((symbol-function 'executable-find) #'ignore))
        (should-not (lispm-desktop-needs-installable-p mpv))
        (should (equal (lispm-desktop-needs-install-command mpv) "pkgin install mpv"))
        (should (equal (lispm-desktop-needs-install-command custom-pkg) "pkgin install ripgrep"))
        (should-not (string-search "Homebrew" (lispm-desktop-needs-detail (list mpv))))
        (should-not (lispm-desktop-needs-installable-p spotify))
        (should-not (lispm-desktop-needs-install-command spotify))
        (should-not (lispm-desktop-needs-installable-p rotom))
        (should (equal (lispm-desktop-needs-install-command rotom)
                       "pkgin install rust && cargo install --locked rotom")))
      ;; Libraries installed under /usr/pkg on NetBSD are recognized.
      (cl-letf (((symbol-function 'lispm-desktop-needs-brew) #'ignore)
                ((symbol-function 'file-exists-p)
                 (lambda (path) (equal path "/usr/pkg/lib/libvterm.so"))))
        (should (lispm-desktop-needs-present-p
                 '(library "libvterm" :for "drawing terminals" :brew "libvterm" :file "lib/libvterm.so")))))))

(ert-deftest lispm-desktop-test-store-needs-from-the-catalog ()
  "An installed app needs what its catalog declares now, though it was
installed before the catalog declared it; the commands a need names are
guarded while the app is installed."
  (let ((lispm-desktop-store-installed '((emms :kind app :name "EMMS" :command emms-browser)))
        (lispm-desktop-store--catalogs
         `((:url "https://example.org/store"
            :items ((emms :kind app :name "EMMS" :command emms-browser
                          :needs ((program "lispm-test-player" :for "playing music" :brew "lispm-test-player"
                                           :commands (lispm-desktop-test--play))))))))
        (lispm-desktop-apps nil)
        (lispm-desktop-needs--guards nil))
    (defalias 'lispm-desktop-test--play #'ignore)
    (unwind-protect
        (progn
          (lispm-desktop-store--register-app 'emms (cdr (assq 'emms (lispm-desktop-store-items))))
          (should (equal (mapcar #'lispm-desktop-needs-name (lispm-desktop-app-ui-needs 'emms))
                         '("lispm-test-player")))
          (should (assq 'lispm-desktop-test--play lispm-desktop-needs--guards))
          (lispm-desktop-needs-unguard-all (lispm-desktop-store--needs 'emms))
          (should-not (assq 'lispm-desktop-test--play lispm-desktop-needs--guards)))
      (lispm-desktop-needs-unguard 'lispm-desktop-test--play)
      (fmakunbound 'lispm-desktop-test--play))))

(ert-deftest lispm-desktop-test-app-needs-in-help ()
  "An app's Help menu offers to install each need missing; one with
nothing standing in is offered as it opens, once a session."
  (let ((lispm-desktop-apps (list (list 'emms :name "EMMS" :needs (lambda () lispm-desktop-test--needs))))
        (lispm-desktop-app-ui--told nil)
        (asked nil))
    (cl-letf (((symbol-function 'executable-find) (lambda (name &rest _) (equal name "lispm-test-stand-in")))
              ((symbol-function 'lispm-ui-alert)
               (lambda (_icon message &rest _) (push message asked) 'cancel)))
      (should (equal (seq-filter #'stringp (mapcar (lambda (item) (and (consp item) (plist-get item :label)))
                                                   (lispm-desktop-app-ui--help-items 'emms)))
                     '("EMMS Keys" "About EMMS" "Install lispm-test-player…" "Install lispm-test-tagger…")))
      (lispm-desktop-app-ui--offer-missing 'emms)
      (lispm-desktop-app-ui--offer-missing 'emms)
      (should (equal asked '("EMMS needs lispm-test-tagger.  Install it?"))))))

(ert-deftest lispm-desktop-test-app-needs-then-installed ()
  "Once what an app lacked is installed, its skin's :installed is called,
as Rotom's reads Rotom again; nothing is asked nor called when nothing
is missing."
  (let ((lispm-desktop-apps (list (list 'emms :name "EMMS" :needs (lambda () lispm-desktop-test--needs))))
        (lispm-desktop-app-ui-skins nil)
        (called 0)
        (asked 0))
    (lispm-desktop-app-ui-define 'lispm-desktop-test-app-mode :app 'emms :installed (lambda () (cl-incf called)))
    (cl-letf (((symbol-function 'lispm-desktop-needs-ask)
               (lambda (_needs _who then) (cl-incf asked) (when then (funcall then t)))))
      (cl-letf (((symbol-function 'executable-find) #'ignore))
        (lispm-desktop-app-ui-install-needs 'emms)
        (should (= asked 1))
        (should (= called 1)))
      (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "/bin/true")))
        (lispm-desktop-app-ui-install-needs 'emms)
        (should (= asked 1))
        (should (= called 1))))))

(defvar lispm-rotom-state)
(defvar lispm-rotom-accounts)
(defvar lispm-rotom-daemon)
(defvar lispm-rotom-busy)

(ert-deftest lispm-desktop-test-app-skin-rotom ()
  "Rotom's window says where its daemon runs, the accounts and LispM's
model at its bottom; while Rotom is missing, its page installs it."
  (let ((skin (alist-get 'lispm-rotom-mode lispm-desktop-app-ui-skins))
        (lispm-rotom-state 'ready)
        (lispm-rotom-accounts '((:provider codex) (:provider grok)))
        (lispm-rotom-daemon '(:running t :url "http://127.0.0.1:14550"))
        (lispm-rotom-busy nil)
        (running t))
    (should (eq (plist-get skin :app) 'rotom))
    (cl-letf (((symbol-function 'lispm-rotom-running-p) (lambda () running))
              ((symbol-function 'lispm-rotom-installed-p) (lambda () "/usr/local/bin/rotom"))
              ((symbol-function 'lispm-rotom-lispm) (lambda () '(:rotom t :model "gpt-6.1-sol"))))
      (should (equal (lispm-desktop-app-skins--rotom-status)
                     '("Running at http://127.0.0.1:14550" "2 accounts" "LispM uses gpt-6.1-sol")))
      ;; Its buttons and keys are Rotom's own, declared with lispm-kit.
      (should-not (plist-member skin :buttons))
      (should-not (plist-member skin :keys))
      (setq running nil)
      (should (equal (car (lispm-desktop-app-skins--rotom-status)) "Daemon stopped"))
      (should-not (funcall (car (plist-get skin :empty))))
      (setq lispm-rotom-state 'missing)
      (should (funcall (car (plist-get skin :empty))))
      (should-not (lispm-desktop-app-skins--rotom-status)))))

(ert-deftest lispm-desktop-test-app-skins-of-packages-standing-alone ()
  "The skins of 1Password, Security, MYCIN, SHRDLU and ComfyUI are the desktop's,
made of what the packages say of themselves with public functions: their
buttons run commands and are enabled by functions, their status and
page are functions too, none of them private."
  (dolist (mode '(lispm-1password-mode lispm-1password-item-mode lispm-security-mode
                  lispm-security-finding-mode lispm-mycin-mode lispm-shrdlu-mode lispm-shrdlu-world-mode
                  lispm-comfyui-mode lispm-comfyui-workflows-mode))
    (let ((skin (alist-get mode lispm-desktop-app-ui-skins)))
      (dolist (button (plist-get skin :buttons))
        (should (symbolp (nth 1 button)))
        (dolist (part (list (nth 0 button) (nth 1 button) (nth 2 button)))
          (when (symbolp part)
            (should-not (and part (string-search "--" (symbol-name part)))))))
      (dolist (property '(:status :label))
        (let ((function (plist-get skin property)))
          (when (symbolp function)
            (should-not (and function (string-search "--" (symbol-name function)))))))
      (dolist (function (plist-get skin :empty))
        (should-not (string-search "--" (symbol-name function))))))
  (should (equal (plist-get (alist-get 'lispm-1password-mode lispm-desktop-app-ui-skins) :empty)
                 '(lispm-1password-page-p lispm-1password-page-text lispm-1password-page-buttons)))
  (should (eq (plist-get (alist-get 'lispm-mycin-mode lispm-desktop-app-ui-skins) :status) #'lispm-mycin-status))
  (should (eq (plist-get (alist-get 'lispm-shrdlu-world-mode lispm-desktop-app-ui-skins) :status)
              #'lispm-shrdlu-status))
  (should (plist-member (alist-get 'lispm-comfyui-workflows-mode lispm-desktop-app-ui-skins) :buttons))
  (should-not (plist-get (alist-get 'lispm-comfyui-workflows-mode lispm-desktop-app-ui-skins) :buttons)))

(ert-deftest lispm-desktop-test-app-ui-display-home ()
  "A buffer of an installed application shown from outside its window, as
a skill shows SHRDLU's dialogue with `display-buffer', goes to the
application's window, opened first; switched to in place, it stays where
it is asked for; an application not installed is no matter."
  (let ((lispm-desktop-apps (cons '(shrdlu :name "SHRDLU" :store t) lispm-desktop-apps))
        (activated nil)
        (buffer (get-buffer-create " *lispm-desktop-test-shrdlu*")))
    (unwind-protect
        (save-window-excursion
          (with-current-buffer buffer
            (setq major-mode 'lispm-shrdlu-mode))
          (should (eq (lispm-desktop-app-ui--home buffer) 'shrdlu))
          (should (lispm-desktop-app-ui--elsewhere-p buffer '(nil (inhibit-same-window . t))))
          (should-not (lispm-desktop-app-ui--elsewhere-p buffer '(display-buffer-same-window)))
          (cl-letf (((symbol-function 'lispm-desktop-apps-activate) (lambda (app) (push app activated)))
                    ((symbol-function 'lispm-desktop-app-window-of-app) (lambda (_) (selected-frame))))
            (let ((window (lispm-desktop-app-ui-display-home buffer nil)))
              (should (equal activated '(shrdlu)))
              (should (eq (window-buffer window) buffer))))
          ;; Shown from its own window, it is no matter.
          (cl-letf (((symbol-function 'lispm-desktop-app-ui-app) (lambda (&optional _) 'shrdlu)))
            (should-not (lispm-desktop-app-ui--elsewhere-p buffer nil)))
          ;; While the user reads in a minibuffer it stays put; while the
          ;; LispM bar is open, as LispM works, it goes home.
          (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () (frame-root-window))))
            (should-not (lispm-desktop-app-ui--elsewhere-p buffer nil))
            (let ((lispm-desktop-bar--field (selected-frame)))
              (should (lispm-desktop-app-ui--elsewhere-p buffer nil))))
          (let ((lispm-desktop-apps (cdr lispm-desktop-apps)))
            (should-not (lispm-desktop-app-ui--home buffer))))
      (kill-buffer buffer))))

(define-derived-mode lispm-desktop-test-list-mode tabulated-list-mode "Test List"
  "A tabulated list, as an application's."
  (setq tabulated-list-format [("Name" 10 t) ("Size" 6 t)]
        tabulated-list-entries '((a ["alpha" "1"]) (b ["beta" "2"])))
  (tabulated-list-init-header))

(ert-deftest lispm-desktop-test-app-ui-list-header ()
  "A tabulated list in an application's window names its columns in its
buffer, where the strip of buttons takes the header line: over a list
printed already, the first entry kept under point, and in each list
printed after.  Without a strip, its header line is left as it is."
  (with-temp-buffer
    (lispm-desktop-test-list-mode)
    (tabulated-list-print)
    (goto-char (point-min))
    (cl-letf (((symbol-function 'lispm-desktop-app-ui--strip-p) #'always))
      (lispm-desktop-app-ui--list-header))
    (should-not tabulated-list-use-header-line)
    (should (string-match-p "\\`.*Name.*Size.*\n.*alpha" (buffer-string)))
    (should (eq (tabulated-list-get-id) 'a))
    (tabulated-list-print t)
    (should (= (how-many "Name" (point-min) (point-max)) 1))
    (should (string-match-p "Name" (buffer-substring (point-min) (line-end-position 0)))))
  (with-temp-buffer
    (lispm-desktop-test-list-mode)
    (tabulated-list-print)
    (cl-letf (((symbol-function 'lispm-desktop-app-ui--strip-p) #'ignore))
      (lispm-desktop-app-ui--list-header))
    (should tabulated-list-use-header-line)
    (should-not (string-search "Name" (buffer-string)))))

(ert-deftest lispm-desktop-test-needs-guard ()
  "A guarded command run while its need is missing offers to install it,
then runs once it is; called from code, it runs as it is."
  (let ((lispm-desktop-needs--guards nil)
        (ran 0)
        (installs nil))
    (defalias 'lispm-desktop-test--guarded (lambda () (interactive) (cl-incf ran)))
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find) #'ignore)
                  ((symbol-function 'lispm-ui-alert) (lambda (&rest _) 'install))
                  ((symbol-function 'lispm-desktop-needs-install)
                   (lambda (needs who then) (push (list (mapcar #'lispm-desktop-needs-name needs) who) installs)
                     (funcall then t))))
          (lispm-desktop-needs-guard 'lispm-desktop-test--guarded "EMMS" (list (cadr lispm-desktop-test--needs)))
          (lispm-desktop-test--guarded)
          (should (= ran 1))
          (should-not installs)
          (call-interactively #'lispm-desktop-test--guarded)
          (should (equal installs '((("lispm-test-tagger") "EMMS"))))
          (should (= ran 2)))
      (lispm-desktop-needs-unguard 'lispm-desktop-test--guarded)
      (fmakunbound 'lispm-desktop-test--guarded))))

;; A package's option set from what it found as it loaded, for the test.
(defvar lispm-desktop-test--found nil)

(ert-deftest lispm-desktop-test-needs-refresh ()
  "Once a need is there, the options holding it that a package left nil
as it loaded are set again from their definitions; others are left."
  (let ((need '(program "lispm-test-player" :for "playing music" :brew "lispm-test-player"
                        :variables (lispm-desktop-test--option lispm-desktop-test--found))))
    (cl-letf (((symbol-function 'executable-find) #'ignore))
      (custom-declare-variable 'lispm-desktop-test--option
                               '(and (executable-find "lispm-test-player") "lispm-test-player")
                               "An option holding a program." :type 'sexp :group 'lispm-desktop))
    (unwind-protect
        (progn
          (should-not lispm-desktop-test--option)
          (lispm-desktop-needs-refresh (list need))
          (should-not lispm-desktop-test--option)
          (cl-letf (((symbol-function 'executable-find) #'always))
            (lispm-desktop-needs-refresh (list need)))
          (should (equal lispm-desktop-test--option "lispm-test-player"))
          (should (equal lispm-desktop-test--found "lispm-test-player")))
      (setq lispm-desktop-test--found nil)
      (makunbound 'lispm-desktop-test--option))))

(provide 'lispm-desktop-test-requirements)
;;; lispm-desktop-test-requirements.el ends here
