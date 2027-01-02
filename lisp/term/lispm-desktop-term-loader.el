;;; lispm-desktop-term-loader.el --- Loader for Term  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-term.el.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-core)
(require 'lispm-desktop-i18n)

(defvar lispm-desktop-term-enabled)
(defvar lispm-desktop-term-module-source)
(defvar lispm-desktop-term-download-enabled)
(defvar lispm-desktop-term-prebuilt-url)
(defvar lispm-desktop-term-source-directory)
(defvar lispm-desktop-term-sums-file)
(defvar lispm-desktop-term--channel)
(declare-function lispm-desktop-term--channel "lispm-desktop-term" ())

;;;; The module

(defun lispm-desktop-term--module-files ()
  "Return every library of the module Cargo built.  Cargo puts it under
target/release, or target/TRIPLE/release when a build target is set."
  (seq-filter (lambda (file) (member (file-name-extension file) '("dylib" "so" "dll")))
              (append (file-expand-wildcards
                       (expand-file-name "target/release/*lispm_desktop_term.*" lispm-desktop-term-source-directory))
                      (file-expand-wildcards
                       (expand-file-name "target/*/release/*lispm_desktop_term.*" lispm-desktop-term-source-directory)))))

(defvar lispm-desktop-term--building nil
  "The Cargo process building the module, while it runs.")

(defvar lispm-desktop-term--downloading nil
  "The curl process downloading the module, while it runs.")

(defvar lispm-desktop-term--load-failure nil
  "The library that did not load, and why: (FILE . ERROR).
It is not tried again in this session.")

(defun lispm-desktop-term--source-files ()
  "Return the module's sources, sorted: Cargo's manifest and lock file,
and the Rust files under src."
  (let ((directory lispm-desktop-term-source-directory))
    (sort (append (seq-filter #'file-exists-p
                              (mapcar (lambda (name) (expand-file-name name directory))
                                      '("Cargo.toml" "Cargo.lock")))
                  (when (file-directory-p (expand-file-name "src" directory))
                    (directory-files-recursively (expand-file-name "src" directory) "\\.rs\\'")))
          #'string<)))

(defun lispm-desktop-term--built-file ()
  "Return the newest library of the module Cargo built, or nil."
  (car (sort (lispm-desktop-term--module-files) #'file-newer-than-file-p)))

(defun lispm-desktop-term--stale-p ()
  "Return non-nil when a source of the module is newer than the library
Cargo built, as after an update."
  (when-let* ((library (lispm-desktop-term--built-file)))
    (seq-some (lambda (file) (file-newer-than-file-p file library))
              (lispm-desktop-term--source-files))))

(defun lispm-desktop-term--building-p ()
  "Return non-nil when the module is to be built with Cargo, not downloaded:
`lispm-desktop-term-module-source' is `build', or the obsolete
`lispm-desktop-term-download-enabled' is nil."
  (or (eq lispm-desktop-term-module-source 'build)
      (with-suppressed-warnings ((obsolete lispm-desktop-term-download-enabled))
        (not lispm-desktop-term-download-enabled))))

(defun lispm-desktop-term--freebsd-fallback-p ()
  "Return non-nil on FreeBSD or NetBSD when no prebuilt module is pinned.
In that case, a locally built Cargo library is used (and built when Cargo is
available); otherwise terminals fall back cleanly to Eat."
  (and (not (lispm-desktop-term--building-p))
       (let ((target (lispm-desktop-term--target)))
         (and target (or (string-suffix-p "-freebsd" target)
                         (string-suffix-p "-netbsd" target))))
       (not (lispm-desktop-term--pinned-sha256))))

(defun lispm-desktop-term--current-file ()
  "Return a library of the module current for its sources, or nil: when
building (or falling back to a local Cargo build on FreeBSD), the one
Cargo built unless a source is newer; else the one downloaded for them,
while its SHA-256 is the one pinned."
  (if (or (lispm-desktop-term--building-p) (lispm-desktop-term--freebsd-fallback-p))
      (let ((built (lispm-desktop-term--built-file)))
        (and built (not (lispm-desktop-term--stale-p)) built))
    (let ((prebuilt (lispm-desktop-term--prebuilt-file)))
      (and prebuilt (lispm-desktop-term--checked-p prebuilt) prebuilt))))

(defun lispm-desktop-term--module-file ()
  "Return the library of the module to load, or nil: a current one, see
`lispm-desktop-term--current-file', else the newest one out of date: when
building (or falling back on FreeBSD), of those Cargo built; else of
those downloaded for other sources, each checked against its pin when it
was downloaded."
  (or (lispm-desktop-term--current-file)
      (car (sort (if (or (lispm-desktop-term--building-p) (lispm-desktop-term--freebsd-fallback-p))
                     (lispm-desktop-term--module-files)
                   (remove (lispm-desktop-term--prebuilt-file) (lispm-desktop-term--prebuilt-files)))
                 #'file-newer-than-file-p))))

(defun lispm-desktop-term--plan ()
  "Return how a start is to get the module: `build' when building is asked
for (or on FreeBSD without a pinned prebuilt), Cargo is there and the
library it built is missing or older than a source; `download' otherwise,
when no library is current for the sources and one is pinned for this
Emacs; else nil.  Cargo there or not, the module is downloaded unless
building is asked for or FreeBSD has no pinned prebuilt."
  (if (or (lispm-desktop-term--building-p) (lispm-desktop-term--freebsd-fallback-p))
      (and (executable-find "cargo")
           (or (null (lispm-desktop-term--built-file)) (lispm-desktop-term--stale-p))
           'build)
    (and (lispm-desktop-term--prebuilt-file)
         (not (lispm-desktop-term--current-file))
         (lispm-desktop-term--pinned-sha256)
         (executable-find "curl")
         'download)))

(defun lispm-desktop-term--unpinned-p ()
  "Return non-nil when terminals run in Eat for want of a pin: the module
is downloaded, not built, one is published for this Emacs, none is
pinned for these sources and no library is there to load."
  (and (not (lispm-desktop-term--building-p))
       (not (lispm-desktop-term--freebsd-fallback-p))
       (lispm-desktop-term--prebuilt-file)
       (not (lispm-desktop-term--pinned-sha256))
       (not (lispm-desktop-term--module-file))))

(defun lispm-desktop-term--load-file (file)
  "Load the module's library FILE, unless it did not load before; return
non-nil once the module is loaded."
  (unless (equal file (car lispm-desktop-term--load-failure))
    (condition-case error
        (module-load file)
      (error
       (setq lispm-desktop-term--load-failure (cons file error))
       (message (lispm-desktop-tr "lispm-desktop-term does not load, so terminals run in Eat: %s")
                (error-message-string error)))))
  (featurep 'lispm-desktop-term-module))

(defun lispm-desktop-term-load ()
  "Load the module when a library of it is there; return non-nil once it
is loaded.  Nothing is loaded while it is being built or downloaded, nor
a library that did not load before."
  (or (featurep 'lispm-desktop-term-module)
      (when-let* (((fboundp 'module-load))
                  ((not (process-live-p lispm-desktop-term--building)))
                  ((not (process-live-p lispm-desktop-term--downloading)))
                  (file (lispm-desktop-term--module-file)))
        (lispm-desktop-term--load-file file))))

(defun lispm-desktop-term-build (&optional callback)
  "Build the module with Cargo in the background, then load it and call
CALLBACK.  Its output is in the *lispm-desktop-term build* buffer.  This is
how a start gets the module when `lispm-desktop-term-module-source' is
`build'; called otherwise, the library built is loaded now, and the next
start downloads the module again."
  (interactive)
  (unless (executable-find "cargo")
    (user-error (lispm-desktop-tr "Building lispm-desktop-term needs Rust's Cargo")))
  (unless (process-live-p lispm-desktop-term--building)
    (let ((default-directory (file-name-as-directory lispm-desktop-term-source-directory))
          (buffer (get-buffer-create "*lispm-desktop-term build*")))
      (with-current-buffer buffer (erase-buffer))
      (message (lispm-desktop-tr "Building lispm-desktop-term…"))
      (setq lispm-desktop-term--building
            (make-process
             :name "lispm-desktop-term build" :buffer buffer :noquery t
             :command '("cargo" "build" "--release")
             :sentinel
             (lambda (process _event)
               (unless (process-live-p process)
                 (if (and (= (process-exit-status process) 0) (lispm-desktop-term--built-file))
                     (progn
                       ;; Cargo leaves a library it found current untouched.
                       (set-file-times (lispm-desktop-term--built-file))
                       (if (featurep 'lispm-desktop-term-module)
                           (message (lispm-desktop-tr "lispm-desktop-term is rebuilt: restart Emacs to use it"))
                         (lispm-desktop-term--load-file (lispm-desktop-term--built-file))
                         (message (lispm-desktop-tr "lispm-desktop-term is built")))
                       (when callback (funcall callback)))
                   (message (lispm-desktop-tr "lispm-desktop-term could not be built: see %s")
                            "*lispm-desktop-term build*")))))))))

(defun lispm-desktop-term-ready-p ()
  "Return non-nil when terminals run in lispm-desktop-term: it is enabled, the
module is loaded, and Emacs can wake on its channel."
  (and lispm-desktop-term-enabled (lispm-desktop-term-load) (lispm-desktop-term--channel) t))

;;;; Prebuilt modules

(defun lispm-desktop-term--sha256 (file)
  "Return the SHA-256 of FILE's bytes, in hex."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun lispm-desktop-term-source-digest ()
  "Return the SHA-256 of the module's sources, in hex.
It is that of what sha256sum writes for them in the source directory:
for each, in order, a line of its SHA-256, two spaces and its name."
  (secure-hash 'sha256
               (mapconcat (lambda (file)
                            (format "%s  %s\n" (lispm-desktop-term--sha256 file)
                                    (file-relative-name file lispm-desktop-term-source-directory)))
                          (lispm-desktop-term--source-files) "")))

(defun lispm-desktop-term-source-version ()
  "Return the version of the module's sources: the first 16 digits of
`lispm-desktop-term-source-digest'.  A prebuilt module is published and
kept under it, so a library downloaded for the sources stays current for
them whatever its time, and none is once they change."
  (substring (lispm-desktop-term-source-digest) 0 16))

(defun lispm-desktop-term--windows-ucrt-p (configuration)
  "Return non-nil when Windows Emacs CONFIGURATION uses UCRT or MSVC.
On Windows, `emacs' 0.23.0 `Env::open_channel' passes CRT file descriptors
across the module boundary, so an MSVC/UCRT-built DLL only matches an Emacs
linked against UCRT (such as MSVC or MSYS2 UCRT64), not MSVCRT-only MinGW."
  (let ((case-fold-search t))
    (or (string-match-p "\\(?:windows\\|msvc\\|ucrt\\)" configuration)
        (and (boundp 'system-configuration-options)
             (stringp system-configuration-options)
             (string-match-p "\\(?:ucrt\\|msvc\\)" system-configuration-options))
        (and (boundp 'system-configuration-features)
             (stringp system-configuration-features)
             (string-match-p "\\(?:ucrt\\|msvc\\)" system-configuration-features)))))

(defun lispm-desktop-term--target (&optional configuration)
  "Return the Rust target of the prebuilt module for an Emacs built for
CONFIGURATION, by default this one's `system-configuration', or nil when
none is published for it."
  (let ((configuration (or configuration system-configuration)))
    (cond ((string-match-p "\\`\\(?:aarch64\\|arm64\\)-apple-darwin" configuration) "aarch64-apple-darwin")
          ((string-match-p "\\`x86_64-[^-]+-linux-gnu\\'" configuration) "x86_64-unknown-linux-gnu")
          ((string-match-p "\\`aarch64-[^-]+-linux-gnu\\'" configuration) "aarch64-unknown-linux-gnu")
          ((string-match-p "\\`\\(?:x86_64\\|amd64\\)-[^-]+-freebsd" configuration) "x86_64-unknown-freebsd")
          ((string-match-p "\\`\\(?:aarch64\\|arm64\\)-[^-]+-freebsd" configuration) "aarch64-unknown-freebsd")
          ((string-match-p "\\`\\(?:x86_64\\|amd64\\)-[^-]*-netbsd" configuration) "x86_64-unknown-netbsd")
          ((string-match-p "\\`\\(?:aarch64\\|arm64\\)-[^-]*-netbsd" configuration) "aarch64-unknown-netbsd")
          ((and (string-match-p "\\`x86_64-.*-\\(?:mingw\\|windows\\|msvc\\|nt\\)" configuration)
                (lispm-desktop-term--windows-ucrt-p configuration))
           "x86_64-pc-windows-msvc")
          ((and (string-match-p "\\`\\(?:aarch64\\|arm64\\)-.*-\\(?:mingw\\|windows\\|msvc\\|nt\\)" configuration)
                (lispm-desktop-term--windows-ucrt-p configuration))
           "aarch64-pc-windows-msvc"))))

(defun lispm-desktop-term--asset (target)
  "Return the name the library for Rust TARGET is published under."
  (cond ((string-suffix-p "-darwin" target) (format "liblispm_desktop_term-%s.dylib" target))
        ((string-search "-windows-" target) (format "lispm_desktop_term-%s.dll" target))
        (t (format "liblispm_desktop_term-%s.so" target))))

(defun lispm-desktop-term--prebuilt-directory ()
  "Return the directory downloaded libraries are kept in, by version."
  (expand-file-name "prebuilt" lispm-desktop-term-source-directory))

(defun lispm-desktop-term--prebuilt-file ()
  "Return where the library downloaded for the sources is kept, whether it
is there or not, or nil when none is published for this Emacs."
  (when-let* ((target (lispm-desktop-term--target)))
    (expand-file-name (lispm-desktop-term--asset target)
                      (expand-file-name (lispm-desktop-term-source-version)
                                        (lispm-desktop-term--prebuilt-directory)))))

(defun lispm-desktop-term--prebuilt-files ()
  "Return every library downloaded for this Emacs, of any version."
  (when-let* ((target (lispm-desktop-term--target)))
    (file-expand-wildcards (expand-file-name (concat "*/" (lispm-desktop-term--asset target))
                                             (lispm-desktop-term--prebuilt-directory)))))

(defun lispm-desktop-term--pinned-sha256 (&optional target)
  "Return the SHA-256 `lispm-desktop-term-sums-file' pins for the library of
these sources for Rust TARGET, by default this Emacs's, or nil when it
pins none for them."
  (when-let* ((target (or target (lispm-desktop-term--target)))
              ((file-readable-p lispm-desktop-term-sums-file))
              (pins (with-temp-buffer
                      (insert-file-contents lispm-desktop-term-sums-file)
                      (ignore-errors (read (current-buffer)))))
              ((listp pins))
              ((equal (plist-get pins :version) (lispm-desktop-term-source-version)))
              (sha256 (cdr (assoc target (plist-get pins :modules)))))
    (and (stringp sha256) (string-match-p "\\`[0-9a-f]\\{64\\}\\'" sha256) sha256)))

(defun lispm-desktop-term--checked-p (file)
  "Return non-nil when FILE is there and its SHA-256 is the one pinned for
the library of these sources."
  (when-let* ((pinned (lispm-desktop-term--pinned-sha256)))
    (and (file-exists-p file) (equal (lispm-desktop-term--sha256 file) pinned))))

(defun lispm-desktop-term--install-prebuilt (library sha256 file)
  "Keep the downloaded LIBRARY as FILE when its SHA-256 is SHA256, the one
pinned, and remove the libraries kept for other versions; return FILE.
Signal an error, saying why, when it is not."
  (let ((name (file-name-nondirectory file))
        (directory (directory-file-name (file-name-directory file))))
    (unless (file-exists-p library)
      (error "The download is incomplete"))
    (unless (equal (lispm-desktop-term--sha256 library) sha256)
      (error (lispm-desktop-tr "%s is not the library pinned for these sources: its SHA-256 differs, so it was refused")
             name))
    (make-directory directory t)
    ;; Renamed into place, so the library is there whole or not at all.
    (copy-file library (concat file ".part") t)
    (rename-file (concat file ".part") file t)
    (dolist (old (directory-files (lispm-desktop-term--prebuilt-directory) t "\\`[^.]"))
      (when (and (file-directory-p old) (not (string= old directory)))
        (delete-directory old t)))
    file))

(defun lispm-desktop-term-download (&optional callback)
  "Download the module built for this computer from the sources there are,
in the background, check it against the SHA-256 pinned for it, then load
it and call CALLBACK.
It comes from `lispm-desktop-term-prebuilt-url'; what went wrong, if
anything, is said, and is in the *lispm-desktop-term download* buffer."
  (interactive)
  (let ((file (lispm-desktop-term--prebuilt-file))
        (sha256 (lispm-desktop-term--pinned-sha256)))
    (unless file
      (user-error (lispm-desktop-tr "No lispm-desktop-term is published for %s: build it with Rust's Cargo")
                  system-configuration))
    (unless sha256
      (user-error (lispm-desktop-tr "No lispm-desktop-term is pinned for these sources (version %s), so terminals run in Eat")
                  (lispm-desktop-term-source-version)))
    (unless (executable-find "curl")
      (user-error (lispm-desktop-tr "Downloading lispm-desktop-term needs curl")))
    (unless (process-live-p lispm-desktop-term--downloading)
      (let* ((name (file-name-nondirectory file))
             (url (format "%s/term-module-%s/%s" (string-trim-right lispm-desktop-term-prebuilt-url "/+")
                          (lispm-desktop-term-source-version) name))
             (directory (make-temp-file "lispm-desktop-term" t))
             (library (expand-file-name name directory))
             (buffer (get-buffer-create "*lispm-desktop-term download*")))
        (with-current-buffer buffer (erase-buffer))
        (message (lispm-desktop-tr "Downloading lispm-desktop-term…"))
        (setq lispm-desktop-term--downloading
              (make-process
               :name "lispm-desktop-term download" :buffer buffer :noquery t
               :command (list "curl" "--fail" "--silent" "--show-error" "--location" "--retry" "2"
                              "--output" library url)
               :sentinel
               (lambda (process _event)
                 (unless (process-live-p process)
                   (setq lispm-desktop-term--downloading nil)
                   (let* ((refused nil)
                          (installed
                           (and (= (process-exit-status process) 0)
                                (condition-case error
                                    (lispm-desktop-term--install-prebuilt library sha256 file)
                                  (error
                                   (setq refused (error-message-string error))
                                   (when (buffer-live-p buffer)
                                     (with-current-buffer buffer
                                       (insert refused "\n")))
                                   nil)))))
                     (delete-directory directory t)
                     (cond (refused (message "%s" refused))
                           ((not installed)
                            (message (lispm-desktop-tr "lispm-desktop-term could not be downloaded: see %s")
                                     "*lispm-desktop-term download*"))
                           ((featurep 'lispm-desktop-term-module)
                            (message (lispm-desktop-tr "lispm-desktop-term is downloaded: restart Emacs to use it")))
                           ((lispm-desktop-term-load)
                            (message (lispm-desktop-tr "lispm-desktop-term is downloaded"))))
                     (when (and installed callback)
                       (funcall callback)))))))))))

(defun lispm-desktop-term-batch-download ()
  "Download the module, unless a library current for its sources is there,
for an installer running Emacs in batch: Emacs then exits with 0 once the
module loads, else 1, having said what went wrong."
  (unless (lispm-desktop-term--current-file)
    (condition-case error
        (progn
          (lispm-desktop-term-download)
          (while lispm-desktop-term--downloading
            (accept-process-output nil 0.1))
          (with-current-buffer "*lispm-desktop-term download*"
            (unless (= (buffer-size) 0)
              (message "%s" (string-trim-right (buffer-string))))))
      (user-error (message "%s" (error-message-string error)))))
  (kill-emacs (if (lispm-desktop-term-load) 0 1)))

(provide 'lispm-desktop-term-loader)
;;; lispm-desktop-term-loader.el ends here
