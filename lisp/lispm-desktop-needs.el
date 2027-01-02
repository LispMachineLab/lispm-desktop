;;; lispm-desktop-needs.el --- What the desktop and its applications need from outside Emacs  -*- lexical-binding: t; -*-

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

;; Applications use things Emacs does not have: programs run from PATH,
;; as Yeetube plays videos in mpv; libraries, as a terminal's libvterm;
;; and applications of macOS, as a Spotify client's Spotify.  Each is a
;; need, a list of its kind, its name and what is known of it:
;;
;;   (program "mpv" :for "playing videos" :brew "mpv"
;;            :commands (yeetube-play yeetube-replay))
;;   (library "libvterm" :for "drawing terminals" :brew "libvterm"
;;            :file "lib/libvterm.dylib")
;;   (application "Spotify" :for "playing Spotify" :cask "spotify"
;;                :bundle "com.spotify.client")
;;
;; :for       what it is needed for, said wherever it is missing
;; :brew      the Homebrew formula installing it; :cask, the cask, which
;;            macOS alone has
;; :head      t to install the formula's HEAD, built from its latest
;;            sources, where its release is too old, as TDLib's is for
;;            Telega
;; :xcode     t for a program of Apple's command line tools, as git or
;;            swift: on macOS their names on PATH are Apple's stand-ins
;;            until the tools are installed, by Apple's own window;
;;            elsewhere it is a program as any other
;; :cargo     the crate Cargo, Rust's package manager, builds a program
;;            from, for one Homebrew lacks, as Rotom: Cargo comes first,
;;            Homebrew's rust, when it is missing.  The program lands in
;;            Cargo's directory, ~/.cargo/bin, which goes on PATH once it
;;            is found there
;; :instead   programs doing its work while it is missing, as macOS's
;;            afplay plays music without mpv; :more, what it adds to them
;; :commands  commands needing it: run while it is missing, they offer
;;            to install it first, then run, see `lispm-desktop-needs-guard'
;; :variables options holding it, which a package set as it loaded, as
;;            Yeetube's `yeetube-mpv-program' is nil where mpv was not:
;;            once it is there, they are set again from their definitions
;; :file      a library's file, under its formula's prefix, or absolute
;; :bundle    an application's bundle identifier
;;
;; What LispM gets itself, not Homebrew, as lispm-kernel's program, is a
;; need made in code, never in a catalog, with two more:
;;
;; :install   a function the Installer calls with REPORT and DONE: it
;;            calls REPORT with a line saying how far it is and, when it
;;            knows, the fraction done, and DONE once, with nil when it
;;            went well, else why not, a sentence.  It may return a
;;            function stopping it.
;; :present   a function saying whether the need is there, in place of
;;            looking for it by its name
;;
;; A need is `present', `instead' while missing but a stand-in is there,
;; or `missing' (`lispm-desktop-needs-state').  Nothing is installed
;; unasked: `lispm-desktop-needs-ensure' asks in one alert whether to
;; install what an application lacks, then installs it;
;; `lispm-desktop-needs-install' installs for a caller that asked
;; already, as the App Store's Get does.
;;
;; Installs wait in one queue and run one at a time, as Homebrew locks
;; what it installs and two of them at once trip over each other's
;; locks.  They run in the Installer, a window of its own, as Mac OS 9's
;; Installer did: what is installed, what installs now, the last line
;; Homebrew wrote, a Stop button, and a Retry button for what failed,
;; with the whole log a click away.  Without Homebrew, the Installer
;; offers to install it first, in a terminal, where its installer asks
;; for the password; Apple's command line tools are installed by Apple's
;; window, which the Installer waits for.
;;
;; What Homebrew installed is uninstalled the same way, in the same
;; queue, once an application needing it is uninstalled and nothing else
;; needs it: `lispm-desktop-needs-uninstall'.  What Cargo built stays: a
;; program of its may run on its own, as Rotom's daemon does.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'cl-lib)
(require 'svg)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-catalog)

(declare-function lispm-ui-alert "lispm-ui-ask" (icon message buttons &optional detail))
(declare-function lispm-desktop-app-ui-define "lispm-desktop-app-ui" (key &rest properties))
(declare-function lispm-desktop-app-ui-menus "lispm-desktop-app-ui" (app))
(declare-function lispm-desktop-terminal-make "lispm-desktop-term" (name program &rest args))
(declare-function lispm-desktop-terminal-live-p "lispm-desktop-term" (buffer))
(declare-function lispm-desktop-sidebar-show-in-main "lispm-desktop-sidebar" (buffer))
(declare-function lispm-desktop-console-report "lispm-desktop-console"
                  (severity source message &optional details))

(defgroup lispm-desktop-needs nil
  "What the desktop and its applications need from outside Emacs."
  :group 'lispm-desktop)

(defcustom lispm-desktop-needs-homebrew-installer
  "/bin/bash -c \"$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)\""
  "The shell command installing Homebrew, as brew.sh gives it."
  :type 'string
  :group 'lispm-desktop-needs)

(defconst lispm-desktop-needs-kinds lispm-desktop-catalog-need-kinds
  "The kinds of need, as a catalog names them.")

(defconst lispm-desktop-needs-brew-places '("/opt/homebrew/bin/brew" "/usr/local/bin/brew"
                                            "/home/linuxbrew/.linuxbrew/bin/brew" "~/.linuxbrew/bin/brew")
  "Where Homebrew puts brew: on Apple silicon and on Intel Macs, and on
GNU/Linux, for every user or, installed without administrator rights,
in one's home.")

(defconst lispm-desktop-needs-lock-regexp
  "already locked\\|Another active Homebrew\\|Please wait for it to finish"
  "What Homebrew says when another brew holds a lock it needs.")

(defconst lispm-desktop-needs-lock-tries 20
  "How many times an install waits for another brew before it fails.")

(defconst lispm-desktop-needs-lock-wait 15
  "Seconds an install waits for another brew before trying again.")

(defun lispm-desktop-needs-cargo ()
  "Return Cargo, Rust's package manager, as a need: what builds the needs
with a :cargo crate, installed before them when it is missing."
  `(program "cargo" :for ,(lispm-desktop-tr "building programs written in Rust") :brew "rust" :pkg "rust"))

(defconst lispm-desktop-needs-poll 2
  "Seconds between looks for what another program is installing: Homebrew
in its terminal, Apple's command line tools in Apple's window.")

(defconst lispm-desktop-needs-poll-limit 3600
  "Seconds the Installer waits for another program to install a need.")

(defconst lispm-desktop-needs-log-buffer-name "*Installer Log*"
  "Name of the buffer holding what the installs wrote.")

(defconst lispm-desktop-needs-buffer-name " *Installer*"
  "Name of the Installer window's buffer.")

;;;; Needs

(defun lispm-desktop-needs-kind (need)
  "Return the kind of NEED."
  (car need))

(defun lispm-desktop-needs-name (need)
  "Return the name of NEED."
  (cadr need))

(defun lispm-desktop-needs-get (need property)
  "Return PROPERTY of NEED."
  (plist-get (cddr need) property))

(defun lispm-desktop-needs-key (need)
  "Return what tells NEED from another: its kind and name."
  (cons (lispm-desktop-needs-kind need) (lispm-desktop-needs-name need)))

(defun lispm-desktop-needs-valid-p (need)
  "Return non-nil when NEED is well formed, as a catalog may give it, see
`lispm-desktop-catalog-need-problems'."
  (null (lispm-desktop-catalog-errors (lispm-desktop-catalog-need-problems need))))

(defun lispm-desktop-needs-list-valid-p (needs)
  "Return non-nil when NEEDS is a list of well-formed needs."
  (null (lispm-desktop-catalog-errors (lispm-desktop-catalog-needs-problems needs))))

;;;; Where things are

(defun lispm-desktop-needs-brew ()
  "Return the brew program, or nil when Homebrew is not installed.
Found where Homebrew puts it, its directory goes on PATH: Emacs started
from the Dock may not have it there."
  (let ((brew (or (executable-find "brew")
                  (seq-find #'file-executable-p (mapcar #'expand-file-name lispm-desktop-needs-brew-places)))))
    (when brew
      (let ((directory (file-name-directory brew)))
        (unless (member (directory-file-name directory) (mapcar #'directory-file-name exec-path))
          (push directory exec-path)
          (setenv "PATH" (concat directory path-separator (getenv "PATH"))))))
    brew))

(defun lispm-desktop-needs--brew-prefix ()
  "Return Homebrew's prefix, the directory above its bin, or nil."
  (when-let* ((brew (lispm-desktop-needs-brew)))
    (file-name-directory (directory-file-name (file-name-directory brew)))))

(defun lispm-desktop-needs-cargo-directory ()
  "Return the directory Cargo installs programs in: $CARGO_HOME/bin, else
~/.cargo/bin."
  (file-name-as-directory (expand-file-name "bin" (or (getenv "CARGO_HOME") "~/.cargo"))))

(defun lispm-desktop-needs--in-cargo-directory (name)
  "Return the program NAME in Cargo's directory, or nil.  Found there, the
directory goes on PATH, after what is there: a shell may not have put it
there, and Emacs started from the Dock gets none of the shell's."
  (let* ((directory (lispm-desktop-needs-cargo-directory))
         (file (let ((exec-path (list directory)))
                 (executable-find name))))
    (when file
      (unless (member (directory-file-name directory) (mapcar #'directory-file-name exec-path))
        (setq exec-path (append exec-path (list directory)))
        (setenv "PATH" (concat (getenv "PATH") path-separator (directory-file-name directory))))
      file)))

(defvar lispm-desktop-needs--command-line-tools nil
  "Non-nil once Apple's command line tools were found installed.")

(defun lispm-desktop-needs-command-line-tools-p ()
  "Return non-nil when Apple's command line tools are installed.
Their programs' names on PATH, as git, are found without them: they are
Apple's, offering to install the tools."
  (or lispm-desktop-needs--command-line-tools
      (setq lispm-desktop-needs--command-line-tools
            (and (eq system-type 'darwin)
                 (eq 0 (ignore-errors (call-process "xcode-select" nil nil nil "-p")))))))

(defvar lispm-desktop-needs--applications (make-hash-table :test #'equal)
  "Applications found, by need key: (TIME . FOUND).")

(defun lispm-desktop-needs--application-p (need)
  "Return non-nil when the application of NEED is installed: NAME.app in
an Applications folder, or found by its :bundle with Spotlight.  Looks are
kept a while, as the App Store asks often."
  (let* ((key (lispm-desktop-needs-key need))
         (seen (gethash key lispm-desktop-needs--applications)))
    (if (and seen (< (- (float-time) (car seen)) 10))
        (cdr seen)
      (let ((found (or (seq-some (lambda (directory)
                                   (file-directory-p (expand-file-name
                                                      (concat (lispm-desktop-needs-name need) ".app")
                                                      directory)))
                                 '("/Applications" "~/Applications" "/System/Applications"))
                       (when-let* ((bundle (lispm-desktop-needs-get need :bundle))
                                   ((executable-find "mdfind")))
                         (not (string-blank-p
                               (with-output-to-string
                                 (ignore-errors
                                   (call-process "mdfind" nil standard-output nil
                                                 (format "kMDItemCFBundleIdentifier == '%s'" bundle))))))))))
        (puthash key (cons (float-time) found) lispm-desktop-needs--applications)
        found))))

(defun lispm-desktop-needs--library-p (need)
  "Return non-nil when the library of NEED is installed: its :file, under
its formula's prefix when relative (or `/usr/local' and `/usr/pkg' on BSD),
its formula's keg, or registered in BSD's `pkg' or `pkg_info' database."
  (let ((file (lispm-desktop-needs-get need :file))
        (formula (lispm-desktop-needs-get need :brew)))
    (cond ((and file (file-name-absolute-p file)) (file-exists-p file))
          ((and formula (lispm-desktop-needs--brew-prefix))
           ;; A tap's formula, OWNER/TAP/NAME, is kept as NAME.
           (file-exists-p (expand-file-name (or file "")
                                            (expand-file-name (file-name-nondirectory formula)
                                                              (expand-file-name
                                                               "opt" (lispm-desktop-needs--brew-prefix))))))
          ((lispm-desktop-bsd-p)
           (or (and file (seq-some (lambda (prefix)
                                     (file-exists-p (expand-file-name file prefix)))
                                   (if (lispm-desktop-netbsd-p)
                                       '("/usr/pkg" "/usr/local")
                                     '("/usr/local" "/usr/pkg"))))
               (when-let* ((pkg (lispm-desktop-needs--pkg-name need)))
                 (if (lispm-desktop-netbsd-p)
                     (and (executable-find "pkg_info")
                          (eq 0 (ignore-errors (call-process "pkg_info" nil nil nil "-qe" pkg))))
                   (and (executable-find "pkg")
                        (eq 0 (ignore-errors (call-process "pkg" nil nil nil "info" "-e" pkg)))))))))))

(defun lispm-desktop-needs-present-p (need)
  "Return non-nil when NEED is installed here."
  (pcase (lispm-desktop-needs-kind need)
    ((guard (lispm-desktop-needs-get need :present))
     (funcall (lispm-desktop-needs-get need :present)))
    ('program (and (or (executable-find (lispm-desktop-needs-name need))
                       (and (lispm-desktop-needs-get need :cargo)
                            (lispm-desktop-needs--in-cargo-directory (lispm-desktop-needs-name need))))
                   (or (not (lispm-desktop-needs-get need :xcode))
                       (not (eq system-type 'darwin))
                       (lispm-desktop-needs-command-line-tools-p))))
    ('library (lispm-desktop-needs--library-p need))
    ('application (lispm-desktop-needs--application-p need))))

(defun lispm-desktop-needs-refresh (needs)
  "Set again the :variables of those of NEEDS present that are nil: a
package set them from what it found as it loaded, before they were."
  (dolist (need needs)
    (when-let* ((variables (seq-filter (lambda (variable) (and (boundp variable) (null (symbol-value variable))))
                                       (lispm-desktop-needs-get need :variables)))
                ((lispm-desktop-needs-present-p need)))
      (dolist (variable variables)
        (if (custom-variable-p variable)
            (custom-reevaluate-setting variable)
          (set-default variable (lispm-desktop-needs-name need)))))))

(defun lispm-desktop-needs-stand-in (need)
  "Return the program standing in for NEED, one of its :instead found, or nil."
  (seq-find #'executable-find (lispm-desktop-needs-get need :instead)))

(defun lispm-desktop-needs-state (need)
  "Return how NEED stands: `present', `instead' while missing but a
stand-in is there, or `missing'."
  (cond ((lispm-desktop-needs-present-p need) 'present)
        ((lispm-desktop-needs-stand-in need) 'instead)
        (t 'missing)))

(defun lispm-desktop-needs-missing (needs &optional stand-ins)
  "Return those of NEEDS that are missing; with STAND-INS, also those a
stand-in does the work of."
  (seq-filter (lambda (need) (memq (lispm-desktop-needs-state need) (if stand-ins '(missing instead) '(missing))))
              needs))

;;;; How a need installs

(defun lispm-desktop-needs-provider (need)
  "Return how NEED installs: (lisp FUNCTION), (brew FORMULA), (cask CASK),
\(cargo CRATE), (xcode), or nil."
  (cond ((lispm-desktop-needs-get need :install) (list 'lisp (lispm-desktop-needs-get need :install)))
        ((lispm-desktop-needs-get need :brew) (list 'brew (lispm-desktop-needs-get need :brew)))
        ((lispm-desktop-needs-get need :cask) (list 'cask (lispm-desktop-needs-get need :cask)))
        ((lispm-desktop-needs-get need :cargo) (list 'cargo (lispm-desktop-needs-get need :cargo)))
        ((lispm-desktop-needs-get need :xcode) (list 'xcode))))

(defun lispm-desktop-needs--pkg-name (need)
  "Return the BSD `pkg'/`pkgin' package name hint for NEED, or nil."
  (or (lispm-desktop-needs-get need :pkg)
      (when-let* ((formula (lispm-desktop-needs-get need :brew)))
        (file-name-nondirectory formula))))

(defun lispm-desktop-needs--bsd-install-prefix ()
  "Return the BSD package-manager install command prefix for this host."
  (if (lispm-desktop-netbsd-p) "pkgin install" "pkg install"))

(defun lispm-desktop-needs--cargo-program ()
  "Return Cargo's executable path on PATH or in Cargo's bin directory, or nil."
  (or (executable-find "cargo")
      (lispm-desktop-needs--in-cargo-directory "cargo")))

(defun lispm-desktop-needs-installable-p (need)
  "Return non-nil when the Installer can install NEED: LispM's own
installs, Homebrew's formulae and Cargo run on macOS and GNU/Linux,
Homebrew's casks and Apple's command line tools only on macOS.  On BSD
systems without Homebrew, only LispM's own installs and Cargo (when
available on PATH or in Cargo's bin directory) are auto-installed; other
needs show `pkg' hints.  On Native Windows, Homebrew is unavailable and
needs show `winget' hints."
  (pcase (lispm-desktop-needs-provider need)
    ('nil nil)
    ((or '(xcode) `(cask ,_)) (eq system-type 'darwin))
    (`(brew ,_) (and (not (eq system-type 'windows-nt))
                     (or (not (lispm-desktop-bsd-p)) (and (lispm-desktop-needs-brew) t))))
    (`(cargo ,_) (if (eq system-type 'windows-nt)
                     (and (lispm-desktop-needs--cargo-program) t)
                   (or (not (lispm-desktop-bsd-p))
                       (and (lispm-desktop-needs--cargo-program) t)
                       (and (lispm-desktop-needs-brew) t))))
    (_ t)))

(defun lispm-desktop-needs-install-command (need)
  "Return the command installing NEED, as a shell would read it, or nil,
as for a cask off macOS.  On BSD systems without Homebrew, return a
`pkg install' (FreeBSD) or `pkgin install' (NetBSD) hint; on Native
Windows, return a `winget install' hint."
  (let ((bsd-no-brew (and (lispm-desktop-bsd-p) (not (lispm-desktop-needs-brew))))
        (windows (eq system-type 'windows-nt)))
    (pcase (lispm-desktop-needs-provider need)
      (`(brew ,formula)
       (cond (windows
              (format "winget install %s"
                      (or (lispm-desktop-needs-get need :winget)
                          (file-name-nondirectory formula))))
             (bsd-no-brew
              (format "%s %s" (lispm-desktop-needs--bsd-install-prefix)
                      (lispm-desktop-needs--pkg-name need)))
             (t
              (format "brew install %s%s" (if (lispm-desktop-needs-get need :head) "--HEAD " "") formula))))
      (`(cargo ,crate)
       (if (and bsd-no-brew (not (lispm-desktop-needs--cargo-program)))
           (format "%s rust && cargo install --locked %s"
                   (lispm-desktop-needs--bsd-install-prefix) crate)
         (format "cargo install --locked %s" crate)))
      ((guard (not (eq system-type 'darwin)))
       (cond ((and windows (lispm-desktop-needs-get need :winget))
              (format "winget install %s" (lispm-desktop-needs-get need :winget)))
             ((and bsd-no-brew (lispm-desktop-needs-get need :pkg))
              (format "%s %s" (lispm-desktop-needs--bsd-install-prefix)
                      (lispm-desktop-needs-get need :pkg)))))
      (`(cask ,cask) (format "brew install --cask %s" cask))
      ('(xcode) "xcode-select --install"))))

(defun lispm-desktop-needs-brewed-p (need)
  "Return non-nil when Homebrew installed NEED: its formula's keg or its
cask is there, whoever had Homebrew install it.  Only such a need is
uninstalled: Apple's command line tools never are, nor what Cargo built."
  (when-let* ((prefix (lispm-desktop-needs--brew-prefix)))
    (pcase (lispm-desktop-needs-provider need)
      (`(brew ,formula)
       (file-directory-p (expand-file-name (file-name-nondirectory formula) (expand-file-name "Cellar" prefix))))
      (`(cask ,cask)
       (file-directory-p (expand-file-name (file-name-nondirectory cask) (expand-file-name "Caskroom" prefix)))))))

(defun lispm-desktop-needs-text (who need)
  "Return what is said of NEED of WHO, a name, or of it when WHO is nil, as
it stands, in the language LispM speaks."
  (let ((name (lispm-desktop-needs-name need))
        (for (lispm-desktop-needs-get need :for)))
    (pcase (lispm-desktop-needs-state need)
      ('present (if who
                    (lispm-desktop-tr "%s uses %s for %s." who name for)
                  (lispm-desktop-tr "It uses %s for %s." name for)))
      ('instead (let ((stand-in (lispm-desktop-needs-stand-in need))
                      (more (lispm-desktop-needs-get need :more)))
                  (cond ((and who more)
                         (lispm-desktop-tr "%s uses %s for %s; %s would add %s." who stand-in for name more))
                        (who (lispm-desktop-tr "%s uses %s for %s; %s would add more." who stand-in for name))
                        (more (lispm-desktop-tr "It uses %s for %s; %s would add %s." stand-in for name more))
                        (t (lispm-desktop-tr "It uses %s for %s; %s would add more." stand-in for name)))))
      (_ (if who
             (lispm-desktop-tr "%s needs %s for %s." who name for)
           (lispm-desktop-tr "It needs %s for %s." name for))))))

(defun lispm-desktop-needs--names (needs)
  "Return the names of NEEDS as a sentence lists them, in the language
LispM speaks."
  (let ((names (mapcar #'lispm-desktop-needs-name needs)))
    (pcase (length names)
      (1 (car names))
      (2 (lispm-desktop-tr "%s and %s" (car names) (cadr names)))
      (_ (lispm-desktop-tr "%s and %s" (string-join (butlast names) ", ") (car (last names)))))))

(defun lispm-desktop-needs-detail (needs &optional also)
  "Return sentences saying what NEEDS are for and what installs them, in
the language LispM speaks.  ALSO non-nil says they are installed too,
besides what the caller installs."
  (let ((listed (mapconcat (lambda (need)
                             (lispm-desktop-tr "%s, for %s" (lispm-desktop-needs-name need)
                                               (lispm-desktop-needs-get need :for)))
                           needs "; "))
        (brewed (seq-some (lambda (need) (and (memq (car (lispm-desktop-needs-provider need)) '(brew cask))
                                              (lispm-desktop-needs-installable-p need)))
                          needs))
        (built (seq-some (lambda (need) (eq (car (lispm-desktop-needs-provider need)) 'cargo)) needs)))
    (concat (if also
                (lispm-desktop-tr "It also installs %s." listed)
              (lispm-desktop-tr "%s." listed))
            (cond ((and brewed (not (lispm-desktop-needs-brew)))
                   (concat "  " (lispm-desktop-tr-n
                                 "Homebrew installs it, and is installed first: its installer asks for your password."
                                 "Homebrew installs them, and is installed first: its installer asks for your password."
                                 (length needs))))
                  (brewed
                   (concat "  " (lispm-desktop-tr-n "Homebrew installs it." "Homebrew installs them."
                                                    (length needs)))))
            (when built
              (concat "  " (lispm-desktop-tr "Cargo, Rust's package manager, builds what is written in Rust, which takes some minutes."))))))

;;;; Asking

(defun lispm-desktop-needs-ask (needs who &optional then)
  "Ask in one alert whether to install NEEDS, which WHO, a name, uses;
install them if so.  THEN, if given, is called with non-nil once all of
NEEDS are present, at once when they are, or with nil when they are not
installed.  NEEDS nothing installs are said, with how to install them."
  (let ((needs (seq-remove #'lispm-desktop-needs-present-p needs)))
    (cond
     ((null needs) (when then (funcall then t)))
     ((not (seq-every-p #'lispm-desktop-needs-installable-p needs))
      (let ((commands (delq nil (mapcar #'lispm-desktop-needs-install-command needs))))
        (when (eq 'copy (lispm-ui-alert
                         'caution (lispm-desktop-tr "%s needs %s." who (lispm-desktop-needs--names needs))
                         (if commands
                             `((,(lispm-desktop-tr "Copy Command") copy) (,(lispm-desktop-tr "OK") ok default))
                           `((,(lispm-desktop-tr "OK") ok default)))
                         (concat (lispm-desktop-needs-detail needs)
                                 (when commands
                                   (concat "  " (lispm-desktop-tr "Install with: %s"
                                                                  (string-join commands " && ")))))))
          (kill-new (string-join commands " && "))
          (message (lispm-desktop-tr "Copied: %s") (string-join commands " && "))))
      (when then (funcall then nil)))
     ((eq 'install (lispm-ui-alert
                    'caution (lispm-desktop-tr-n "%s needs %s.  Install it?" "%s needs %s.  Install them?"
                                                 (length needs) who (lispm-desktop-needs--names needs))
                    `((,(lispm-desktop-tr "Not Now") cancel cancel) (,(lispm-desktop-tr "Install") install default))
                    (lispm-desktop-needs-detail needs)))
      (lispm-desktop-needs-install needs who then))
     (then (funcall then nil)))))

(defun lispm-desktop-needs-ensure (needs who &optional then)
  "Make sure WHO, a name, has its NEEDS: ask whether to install those
missing with nothing standing in for them, see `lispm-desktop-needs-ask'.
THEN is called as there."
  (lispm-desktop-needs-ask (lispm-desktop-needs-missing needs) who then))

;;;; Commands needing a need

(defvar lispm-desktop-needs--guards nil
  "The commands guarded: (COMMAND WHO . NEEDS).")

(defun lispm-desktop-needs-guard (command who needs)
  "Make COMMAND, which WHO, a name, has, need NEEDS: called interactively
while one is missing with nothing standing in for it, it offers to
install them first, then runs once they are."
  (setf (alist-get command lispm-desktop-needs--guards) (cons who needs))
  (advice-remove command 'lispm-desktop-needs-guard)
  (advice-add command :around
              (lambda (function &rest arguments)
                (let ((missing (and (called-interactively-p 'any)
                                    (lispm-desktop-needs-missing (cddr (assq command lispm-desktop-needs--guards))))))
                  (if (not missing)
                      (progn (lispm-desktop-needs-refresh (cddr (assq command lispm-desktop-needs--guards)))
                             (apply function arguments))
                    (let ((window (selected-window))
                          (buffer (current-buffer)))
                      (lispm-desktop-needs-ask
                       missing (cadr (assq command lispm-desktop-needs--guards))
                       ;; Run as it was called, past its guard.
                       (lambda (present)
                         (when (and present (buffer-live-p buffer))
                           (if (window-live-p window)
                               (with-selected-window window
                                 (with-current-buffer buffer
                                   (apply #'funcall-interactively function arguments)))
                             (with-current-buffer buffer
                               (apply #'funcall-interactively function arguments))))))))))
              '((name . lispm-desktop-needs-guard))))

(defun lispm-desktop-needs-unguard (command)
  "Let COMMAND run without its needs again."
  (advice-remove command 'lispm-desktop-needs-guard)
  (setq lispm-desktop-needs--guards (assq-delete-all command lispm-desktop-needs--guards)))

(defun lispm-desktop-needs-guard-all (needs who)
  "Guard the :commands of each of NEEDS, which WHO, a name, has."
  (let (commands)
    (dolist (need needs)
      (dolist (command (lispm-desktop-needs-get need :commands))
        (push need (alist-get command commands))))
    (pcase-dolist (`(,command . ,needs) commands)
      (lispm-desktop-needs-guard command who (nreverse needs)))))

(defun lispm-desktop-needs-unguard-all (needs)
  "Let the :commands of each of NEEDS run without them again."
  (dolist (need needs)
    (mapc #'lispm-desktop-needs-unguard (lispm-desktop-needs-get need :commands))))

(defun lispm-desktop-needs-guarded-p (need &optional except)
  "Return non-nil when a command guarded needs NEED, one not of EXCEPT, a
list of commands: something still uses it."
  (seq-some (pcase-lambda (`(,command ,_ . ,needs))
              (and (not (memq command except))
                   (seq-find (lambda (other) (equal (lispm-desktop-needs-key other) (lispm-desktop-needs-key need)))
                             needs)))
            lispm-desktop-needs--guards))

(require 'lispm-desktop-needs-install "needs/lispm-desktop-needs-install")

;;;; The Installer's window

(defvar-keymap lispm-desktop-needs-installer-mode-map
  :doc "Keys of the Installer's window."
  "s" #'lispm-desktop-needs-stop
  "r" #'lispm-desktop-needs-retry
  "l" #'lispm-desktop-needs-show-log
  "g" #'lispm-desktop-needs--render
  "q" #'lispm-desktop-app-window-quit
  "M-w" #'lispm-desktop-app-window-quit)

(define-derived-mode lispm-desktop-needs-installer-mode special-mode "Installer"
  "The Installer's window: what it installs, and how far it is."
  (setq-local truncate-lines t
              cursor-type nil))

(defun lispm-desktop-needs--buffer ()
  "Return the Installer's buffer, made when missing."
  (or (get-buffer lispm-desktop-needs-buffer-name)
      (with-current-buffer (get-buffer-create lispm-desktop-needs-buffer-name)
        (lispm-desktop-needs-installer-mode)
        (current-buffer))))

(defun lispm-desktop-needs--status ()
  "Return what the Installer's run has come to, a sentence or two in the
language LispM speaks."
  (let* ((jobs lispm-desktop-needs--jobs)
         (installing (seq-find (lambda (job) (eq (lispm-desktop-needs--job-state job) 'installing)) jobs))
         (failed (seq-filter (lambda (job) (memq (lispm-desktop-needs--job-state job) '(failed cancelled))) jobs))
         (done (seq-count (lambda (job) (not (lispm-desktop-needs--active-p job))) jobs))
         (names (lambda (jobs) (lispm-desktop-needs--names (mapcar #'lispm-desktop-needs--job-need jobs))))
         ;; Installs and uninstalls each said in a sentence of their own.
         (say (lambda (jobs install uninstall)
                (let ((removed (seq-filter #'lispm-desktop-needs--uninstall-p jobs))
                      (installed (seq-remove #'lispm-desktop-needs--uninstall-p jobs)))
                  (string-join (delq nil (list (and installed (funcall install installed))
                                               (and removed (funcall uninstall removed))))
                               "  ")))))
    (cond (installing (if (lispm-desktop-needs--uninstall-p installing)
                          (lispm-desktop-tr "Uninstalling %s (%d of %d)…"
                                            (lispm-desktop-needs-name (lispm-desktop-needs--job-need installing))
                                            (1+ done) (length jobs))
                        (lispm-desktop-tr "Installing %s (%d of %d)…"
                                          (lispm-desktop-needs-name (lispm-desktop-needs--job-need installing))
                                          (1+ done) (length jobs))))
          ((lispm-desktop-needs-running-p) (lispm-desktop-tr "Waiting…"))
          (failed (funcall say failed
                           (lambda (jobs) (lispm-desktop-tr-n "%s could not be installed." "%s could not be installed."
                                                              (length jobs) (funcall names jobs)))
                           (lambda (jobs) (lispm-desktop-tr-n "%s could not be uninstalled." "%s could not be uninstalled."
                                                              (length jobs) (funcall names jobs)))))
          (jobs (funcall say jobs
                         (lambda (jobs) (lispm-desktop-tr-n "Installed %s." "Installed %s." (length jobs) (funcall names jobs)))
                         (lambda (jobs) (lispm-desktop-tr-n "Uninstalled %s." "Uninstalled %s." (length jobs)
                                                            (funcall names jobs)))))
          (t (lispm-desktop-tr "Nothing to install.")))))

(defun lispm-desktop-needs--bar (width)
  "Return the Installer's progress bar, WIDTH pixels wide, as Mac OS 9 drew
one: a sunken track filled as far as the installs have come, the part
installing now filled as far as it says it is, else striped and moving."
  (let* ((jobs lispm-desktop-needs--jobs)
         (count (max 1 (length jobs)))
         (part (seq-some (lambda (job) (and (eq (lispm-desktop-needs--job-state job) 'installing)
                                            (lispm-desktop-needs--job-fraction job)))
                         jobs))
         ;; In hundredths, so that the images kept stay few.
         (part (and part (/ (round (* 100 (min 1.0 (max 0.0 part)))) 100.0)))
         (done (+ (seq-count #'lispm-desktop-needs--done-p jobs) (or part 0)))
         (running (and (lispm-desktop-needs-running-p) (not part)))
         (frame (if running (mod lispm-desktop-needs--frame 6) 0)))
    (lispm-ui-image
     (list 'lispm-desktop-needs-bar width count done running frame)
     (lambda ()
       (let* ((palette lispm-ui-current-palette)
              (height 12)
              (svg (svg-create width height))
              (inner (- width 2))
              (filled (round (* inner (/ done (float count)))))
              (step (round (* inner (/ 1.0 count))))
              (fill (or (plist-get palette :highlight) "#6666CC"))
              (light (or (plist-get palette :thumb-light) "#CCCCFF")))
         (lispm-ui-svg-fill svg 0 0 width height (lispm-ui-grey palette #x88))
         (lispm-ui-svg-fill svg 1 1 inner (- height 2) (lispm-ui-grey palette #xEE))
         (lispm-ui-svg-fill svg 1 1 filled (- height 2) fill)
         (when running
           (let ((from (+ 1 filled))
                 (to (min (+ 1 inner) (+ 1 filled step))))
             (lispm-ui-svg-fill svg from 1 (- to from) (- height 2) light)
             (cl-loop for x from (+ (- from 12) (* 2 frame)) below to by 12
                      do (svg-polygon svg (list (cons (max from x) 1) (cons (max from (min to (+ x 6))) 1)
                                                (cons (max from (min to (+ x 6 (- height 2)))) (1- height))
                                                (cons (max from (min to (+ x (- height 2)))) (1- height)))
                                      :fill fill :stroke "none"))))
         svg)))))

(defun lispm-desktop-needs--insert-bar (width columns)
  "Insert the Installer progress bar at WIDTH pixels or COLUMNS text cells."
  (if (lispm-desktop-tty-p)
      (let* ((jobs lispm-desktop-needs--jobs)
             (count (max 1 (length jobs)))
             (done (seq-count #'lispm-desktop-needs--done-p jobs))
             (cells (max 10 (min 36 (- columns 8))))
             (filled (round (* cells (/ (float done) count)))))
        (insert (concat "[" (make-string filled ?█)
                        (make-string (- cells filled) ?░) "]")))
    (insert-image (lispm-desktop-needs--bar width) "[progress]")))

(defun lispm-desktop-needs--render ()
  "Draw the Installer's window again."
  (when-let* ((buffer (get-buffer lispm-desktop-needs-buffer-name)))
    (with-current-buffer buffer
      (let* ((inhibit-read-only t)
             (window (get-buffer-window buffer t))
             (width (max 200 (- (if window (window-body-width window t) 420) 40)))
             (columns (max 20 (- (if window (window-body-width window) 60) 8))))
        (erase-buffer)
        (insert "\n")
        (dolist (job lispm-desktop-needs--jobs)
          (let ((need (lispm-desktop-needs--job-need job))
                (fit (lambda (text) (truncate-string-to-width text columns nil nil "…"))))
            (insert "  "
                    (pcase (lispm-desktop-needs--job-state job)
                      ((or 'installed 'removed) "✓") ('installing "▸") ('waiting "·") (_ "✕"))
                    "  "
                    (propertize (lispm-desktop-needs-name need) 'face 'bold)
                    (propertize (concat "  " (funcall fit (lispm-desktop-tr "for %s" (lispm-desktop-needs--job-who job))))
                                'face 'shadow)
                    "\n     "
                    (propertize (funcall fit (lispm-desktop-needs-get need :for)) 'face 'shadow)
                    "\n")
            (when-let* ((said (pcase (lispm-desktop-needs--job-state job)
                                ('installing
                                 (let ((note (lispm-desktop-needs--job-note job))
                                       (fraction (lispm-desktop-needs--job-fraction job)))
                                   (if (and note fraction)
                                       (lispm-desktop-tr "%s %d%%" note (floor (* 100 fraction)))
                                     note)))
                                ((or 'failed 'cancelled) (lispm-desktop-needs--job-error job)))))
              (insert "     " (propertize (funcall fit said) 'face 'italic) "\n"))))
        (insert "\n  ")
        (lispm-desktop-needs--insert-bar width columns)
        (insert "\n\n  " (lispm-desktop-needs--status) "\n")
        (goto-char (point-min))
        ;; The buttons' states and the bottom's placard follow the run.
        (force-mode-line-update)))))

(defun lispm-desktop-needs-show ()
  "Open the Installer's window, or bring it in front."
  (interactive)
  (lispm-desktop-needs--render)
  (if noninteractive
      (message "%s" (lispm-desktop-needs--status))
    (lispm-desktop-app-window-show 'installer :buffer (lispm-desktop-needs--buffer))
    (lispm-desktop-needs--render)))

;;;; Setup

(defun lispm-desktop-setup-needs ()
  "Make the Installer an application with its window and interface."
  (lispm-desktop-app-window-define 'installer
    :app 'installer :name (lispm-desktop-tr-noop "Installer") :size '(480 . 240) :documents 'keep
    :close #'lispm-desktop-app-window-close-box)
  (lispm-desktop-define-app 'installer :name (lispm-desktop-tr-noop "Installer") :icon "software-update"
                            :menus (lambda () (lispm-desktop-app-ui-menus 'installer))
                            :activate #'lispm-desktop-needs-show
                            :visible (lambda () (lispm-desktop-app-window-open-p 'installer)))
  (lispm-desktop-app-ui-define 'lispm-desktop-needs-installer-mode
    :title (lispm-desktop-tr-noop "Installer")
    :cursor nil
    :status (lambda () (lispm-desktop-needs--status))
    :buttons `((,(lispm-desktop-tr-noop "Stop") lispm-desktop-needs-stop lispm-desktop-needs-running-p)
               (,(lispm-desktop-tr-noop "Try Again") lispm-desktop-needs-retry lispm-desktop-needs-failed-p)
               (,(lispm-desktop-tr-noop "Show Log") lispm-desktop-needs-show-log))
    :keys `(("s" . ,(lispm-desktop-tr-noop "Stop the installs")) ("r" . ,(lispm-desktop-tr-noop "Try again what failed"))
            ("l" . ,(lispm-desktop-tr-noop "Show what the installs wrote")))))

(provide 'lispm-desktop-needs)
;;; lispm-desktop-needs.el ends here
