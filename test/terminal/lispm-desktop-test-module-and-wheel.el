;;; lispm-desktop-test-module-and-wheel.el --- Module and wheel tests  -*- lexical-binding: t; -*-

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

(ert-deftest lispm-desktop-test-term-module-stale-after-source-change ()
  "The module counts as stale once a source is newer than its library."
  (let* ((root (make-temp-file "lispm-desktop-term-src" t))
         (lispm-desktop-term-source-directory root)
         (lispm-desktop-term-module-source 'build)
         (library (expand-file-name "target/release/liblispm_desktop_term.dylib" root))
         (source (expand-file-name "src/lib.rs" root)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory library) t)
          (make-directory (file-name-directory source) t)
          (dolist (file (list source (expand-file-name "Cargo.toml" root)
                              (expand-file-name "Cargo.lock" root)))
            (write-region "" nil file)
            (set-file-times file (time-subtract nil 60)))
          (write-region "" nil library)
          (should (equal (lispm-desktop-term--module-file) library))
          (should-not (lispm-desktop-term--stale-p))
          (set-file-times source (time-add nil 60))
          (should (lispm-desktop-term--stale-p)))
      (delete-directory root t))))

(defmacro lispm-desktop-test--with-term-sources (&rest body)
  "Run BODY with the module's sources in a fresh directory, a minute old,
`root' bound to it, nothing built, downloaded, pinned or loaded, and the
module downloaded as by default: it counts as not loaded, even after a
test loaded the one built here."
  (declare (indent 0))
  `(let* ((root (make-temp-file "lispm-desktop-term-src" t))
          (lispm-desktop-term-source-directory root)
          (lispm-desktop-term-sums-file (expand-file-name "sums.eld" root))
          (lispm-desktop-term-module-source 'download)
          (lispm-desktop-term-download-enabled t)
          (lispm-desktop-term--building nil)
          (lispm-desktop-term--downloading nil)
          (lispm-desktop-term--load-failure nil)
          (featurep (symbol-function 'featurep)))
     (unwind-protect
         (cl-letf (((symbol-function 'featurep)
                    (lambda (feature &rest subfeatures)
                      (and (not (eq feature 'lispm-desktop-term-module))
                           (apply featurep feature subfeatures)))))
           (dolist (name '("Cargo.toml" "Cargo.lock" "src/lib.rs" "src/pty.rs"))
             (let ((file (expand-file-name name root)))
               (make-directory (file-name-directory file) t)
               (write-region name nil file)
               (set-file-times file (time-subtract nil 60))))
           ,@body)
       (delete-directory root t))))

(defun lispm-desktop-test--term-file (file &optional age contents)
  "Write CONTENTS, by default \"library\", to FILE, AGE seconds old (by
default new), and return it."
  (make-directory (file-name-directory file) t)
  (write-region (or contents "library") nil file)
  (set-file-times file (time-subtract nil (or age 0)))
  file)

(defun lispm-desktop-test--term-pin (modules &optional version)
  "Pin MODULES, an alist (TARGET . CONTENTS), for VERSION, by default the
sources', as scripts/pin-term-module.py writes the pins."
  (write-region
   (format ";; Pins.\n(:version %S\n :modules %S)\n"
           (or version (lispm-desktop-term-source-version))
           (mapcar (lambda (module) (cons (car module) (secure-hash 'sha256 (cdr module)))) modules))
   nil lispm-desktop-term-sums-file))

(ert-deftest lispm-desktop-test-term-target ()
  "A prebuilt module is chosen by the processor and system Emacs was built
for, and none is published for the others."
  (should (equal (lispm-desktop-term--target "aarch64-apple-darwin24.1.0") "aarch64-apple-darwin"))
  (should (equal (lispm-desktop-term--target "arm64-apple-darwin23.0.0") "aarch64-apple-darwin"))
  (should-not (lispm-desktop-term--target "x86_64-apple-darwin21.6.0"))
  (should (equal (lispm-desktop-term--target "x86_64-pc-linux-gnu") "x86_64-unknown-linux-gnu"))
  (should (equal (lispm-desktop-term--target "x86_64-unknown-linux-gnu") "x86_64-unknown-linux-gnu"))
  (should (equal (lispm-desktop-term--target "aarch64-unknown-linux-gnu") "aarch64-unknown-linux-gnu"))
  (should (equal (lispm-desktop-term--target "amd64-portbld-freebsd15.2") "x86_64-unknown-freebsd"))
  (should (equal (lispm-desktop-term--target "x86_64-unknown-freebsd15.2") "x86_64-unknown-freebsd"))
  (should (equal (lispm-desktop-term--target "aarch64-portbld-freebsd15.2") "aarch64-unknown-freebsd"))
  (should (equal (lispm-desktop-term--target "arm64-unknown-freebsd15.2") "aarch64-unknown-freebsd"))
  (should (equal (lispm-desktop-term--target "x86_64--netbsd") "x86_64-unknown-netbsd"))
  (should (equal (lispm-desktop-term--target "amd64-unknown-netbsd10.1") "x86_64-unknown-netbsd"))
  (should (equal (lispm-desktop-term--target "aarch64--netbsd") "aarch64-unknown-netbsd"))
  (should (equal (lispm-desktop-term--target "arm64-unknown-netbsd10.1") "aarch64-unknown-netbsd"))
  (should-not (lispm-desktop-term--target "aarch64-unknown-linux-musl"))
  (should-not (lispm-desktop-term--target "x86_64-pc-linux-musl"))
  (let ((system-configuration-options "--prefix=/ucrt64"))
    (should (equal (lispm-desktop-term--target "x86_64-w64-mingw32") "x86_64-pc-windows-msvc"))
    (should (equal (lispm-desktop-term--target "aarch64-w64-mingw32") "aarch64-pc-windows-msvc")))
  (should (equal (lispm-desktop-term--target "x86_64-pc-windows-msvc") "x86_64-pc-windows-msvc"))
  (let ((system-configuration-options "--prefix=/mingw64")
        (system-configuration-features "NATIVE_COMP"))
    (should-not (lispm-desktop-term--target "x86_64-w64-mingw32")))
  (should-not (lispm-desktop-term--target "sparc64-unknown-netbsd"))
  (should (equal (lispm-desktop-term--asset "aarch64-apple-darwin")
                 "liblispm_desktop_term-aarch64-apple-darwin.dylib"))
  (should (equal (lispm-desktop-term--asset "x86_64-unknown-linux-gnu")
                 "liblispm_desktop_term-x86_64-unknown-linux-gnu.so"))
  (should (equal (lispm-desktop-term--asset "aarch64-unknown-linux-gnu")
                 "liblispm_desktop_term-aarch64-unknown-linux-gnu.so"))
  (should (equal (lispm-desktop-term--asset "x86_64-unknown-freebsd")
                 "liblispm_desktop_term-x86_64-unknown-freebsd.so"))
  (should (equal (lispm-desktop-term--asset "aarch64-unknown-freebsd")
                 "liblispm_desktop_term-aarch64-unknown-freebsd.so"))
  (should (equal (lispm-desktop-term--asset "x86_64-unknown-netbsd")
                 "liblispm_desktop_term-x86_64-unknown-netbsd.so"))
  (should (equal (lispm-desktop-term--asset "aarch64-unknown-netbsd")
                 "liblispm_desktop_term-aarch64-unknown-netbsd.so")))

(ert-deftest lispm-desktop-test-term-freebsd-fallback ()
  "On FreeBSD without a pinned prebuilt module, fall back cleanly to Cargo
when installed (loading a locally built library), or to Eat when Cargo is absent."
  (lispm-desktop-test--with-term-sources
    (let ((system-configuration "amd64-portbld-freebsd15.2"))
      ;; Without Cargo and without a pin: Eat fallback (plan is nil, not unpinned error).
      (cl-letf (((symbol-function 'executable-find) #'ignore))
        (should-not (lispm-desktop-term--plan))
        (should-not (lispm-desktop-term--unpinned-p)))
      ;; With Cargo and no pin: falls back to local build and loads built .so.
      (cl-letf (((symbol-function 'executable-find) (lambda (program &rest _) (equal program "cargo"))))
        (should (eq (lispm-desktop-term--plan) 'build))
        (let ((built (lispm-desktop-test--term-file
                      (expand-file-name "target/release/liblispm_desktop_term.so" root) 30)))
          (should-not (lispm-desktop-term--plan))
          (should (equal (lispm-desktop-term--module-file) built))))
      ;; When a FreeBSD prebuilt is pinned, download takes precedence as usual.
      (lispm-desktop-test--term-pin '(("x86_64-unknown-freebsd" . "library")))
      (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) t)))
        (should (eq (lispm-desktop-term--plan) 'download))))))

(ert-deftest lispm-desktop-test-term-netbsd-fallback ()
  "On NetBSD without a pinned prebuilt module, fall back cleanly to Cargo
when installed (loading a locally built library), or to Eat when Cargo is absent."
  (lispm-desktop-test--with-term-sources
    (let ((system-configuration "x86_64--netbsd"))
      ;; Without Cargo and without a pin: Eat fallback (plan is nil, not unpinned error).
      (cl-letf (((symbol-function 'executable-find) #'ignore))
        (should-not (lispm-desktop-term--plan))
        (should-not (lispm-desktop-term--unpinned-p)))
      ;; With Cargo and no pin: falls back to local build and loads built .so.
      (cl-letf (((symbol-function 'executable-find) (lambda (program &rest _) (equal program "cargo"))))
        (should (eq (lispm-desktop-term--plan) 'build))
        (let ((built (lispm-desktop-test--term-file
                      (expand-file-name "target/release/liblispm_desktop_term.so" root) 30)))
          (should-not (lispm-desktop-term--plan))
          (should (equal (lispm-desktop-term--module-file) built))))
      ;; When a NetBSD prebuilt is pinned, download takes precedence as usual.
      (lispm-desktop-test--term-pin '(("x86_64-unknown-netbsd" . "library")))
      (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) t)))
        (should (eq (lispm-desktop-term--plan) 'download))))))

(ert-deftest lispm-desktop-test-term-source-version ()
  "The sources' version follows their contents, not their times: it is the
digest of the lines sha256sum writes for them."
  (lispm-desktop-test--with-term-sources
    (let ((version (lispm-desktop-term-source-version))
          (lib (expand-file-name "src/lib.rs" root)))
      (should (string-match-p "\\`[0-9a-f]\\{16\\}\\'" version))
      (should (equal (lispm-desktop-term-source-digest)
                     (secure-hash 'sha256
                                  (mapconcat (lambda (name)
                                               (format "%s  %s\n" (secure-hash 'sha256 name) name))
                                             '("Cargo.lock" "Cargo.toml" "src/lib.rs" "src/pty.rs") ""))))
      (set-file-times lib)
      (should (equal (lispm-desktop-term-source-version) version))
      (write-region "changed" nil lib)
      (should-not (equal (lispm-desktop-term-source-version) version))
      (write-region "src/lib.rs" nil lib)
      (should (equal (lispm-desktop-term-source-version) version))
      ;; A new file counts, in a directory of its own too.
      (lispm-desktop-test--term-file (expand-file-name "src/pty/keys.rs" root))
      (should-not (equal (lispm-desktop-term-source-version) version)))))

(ert-deftest lispm-desktop-test-term-pins ()
  "A SHA-256 is pinned for these sources only, and for a target only when
the file names it, well formed."
  (lispm-desktop-test--with-term-sources
    (let ((system-configuration "x86_64-pc-linux-gnu"))
      (should-not (lispm-desktop-term--pinned-sha256))
      (write-region "(:version" nil lispm-desktop-term-sums-file)
      (should-not (lispm-desktop-term--pinned-sha256))
      (lispm-desktop-test--term-pin '(("x86_64-unknown-linux-gnu" . "library")) "0123456789abcdef")
      (should-not (lispm-desktop-term--pinned-sha256))
      (lispm-desktop-test--term-pin '(("x86_64-unknown-linux-gnu" . "library") ("aarch64-apple-darwin" . "other")))
      (should (equal (lispm-desktop-term--pinned-sha256) (secure-hash 'sha256 "library")))
      (should (equal (lispm-desktop-term--pinned-sha256 "aarch64-apple-darwin") (secure-hash 'sha256 "other")))
      (should-not (lispm-desktop-term--pinned-sha256 "x86_64-apple-darwin"))
      (write-region (format "(:version %S :modules ((\"x86_64-unknown-linux-gnu\" . \"not a checksum\")))"
                            (lispm-desktop-term-source-version))
                    nil lispm-desktop-term-sums-file)
      (should-not (lispm-desktop-term--pinned-sha256)))))

(ert-deftest lispm-desktop-test-term-downloads-by-default ()
  "By default the module pinned for the sources is downloaded, Cargo there
or not, and what Cargo built is not loaded.  A download stays current
while its SHA-256 is the one pinned, whatever its time; for changed
sources nothing is pinned, and the one downloaded before is loaded until
a pin for them comes."
  (should (eq (eval (car (get 'lispm-desktop-term-module-source 'standard-value))) 'download))
  (lispm-desktop-test--with-term-sources
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) t)))
      (let ((system-configuration "aarch64-apple-darwin24.1.0"))
        (should-not (lispm-desktop-term--plan))
        (should (lispm-desktop-term--unpinned-p))
        (lispm-desktop-test--term-pin '(("aarch64-apple-darwin" . "library")))
        (should-not (lispm-desktop-term--unpinned-p))
        (should (eq (lispm-desktop-term--plan) 'download))
        (lispm-desktop-test--term-file (expand-file-name "target/release/liblispm_desktop_term.dylib" root))
        (should (eq (lispm-desktop-term--plan) 'download))
        (should-not (lispm-desktop-term--module-file))
        (cl-letf (((symbol-function 'executable-find) (lambda (program &rest _) (not (equal program "curl")))))
          (should-not (lispm-desktop-term--plan)))
        (let ((system-configuration "riscv64-unknown-linux-gnu"))
          (should-not (lispm-desktop-term--plan))
          (should-not (lispm-desktop-term--unpinned-p)))
        (let ((prebuilt (lispm-desktop-test--term-file (lispm-desktop-term--prebuilt-file) 120)))
          (should (string-prefix-p (expand-file-name "prebuilt/" root) prebuilt))
          (should (equal (lispm-desktop-term--current-file) prebuilt))
          (should (equal (lispm-desktop-term--module-file) prebuilt))
          (should-not (lispm-desktop-term--plan))
          ;; Sources newer than the library, as a checkout leaves them.
          (set-file-times (expand-file-name "src/lib.rs" root))
          (should (equal (lispm-desktop-term--current-file) prebuilt))
          ;; Changed where it is kept, it is neither loaded nor current.
          (write-region "changed" nil prebuilt)
          (should-not (lispm-desktop-term--module-file))
          (should (eq (lispm-desktop-term--plan) 'download))
          (write-region "library" nil prebuilt)
          ;; Changed sources are no longer the ones pinned: nothing is
          ;; downloaded, and the library downloaded before is loaded.
          (write-region "changed" nil (expand-file-name "src/lib.rs" root))
          (should-not (lispm-desktop-term--current-file))
          (should-not (lispm-desktop-term--plan))
          (should (equal (lispm-desktop-term--module-file) prebuilt))
          (should-not (lispm-desktop-term--unpinned-p)))))))

(ert-deftest lispm-desktop-test-term-builds-when-asked ()
  "Asked to build, Cargo builds the module whenever its own library is
missing or out of date, and nothing is downloaded, pinned or not; the
obsolete `lispm-desktop-term-download-enabled' set to nil asks it too."
  (lispm-desktop-test--with-term-sources
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) t)))
      (let ((system-configuration "aarch64-apple-darwin24.1.0")
            (lispm-desktop-term-module-source 'build))
        (lispm-desktop-test--term-pin '(("aarch64-apple-darwin" . "library")))
        (lispm-desktop-test--term-file (lispm-desktop-term--prebuilt-file))
        (should (eq (lispm-desktop-term--plan) 'build))
        (should-not (lispm-desktop-term--module-file))
        (let ((built (lispm-desktop-test--term-file
                      (expand-file-name "target/aarch64-apple-darwin/release/liblispm_desktop_term.dylib" root)
                      30)))
          (should-not (lispm-desktop-term--plan))
          (should (equal (lispm-desktop-term--module-file) built))
          (set-file-times (expand-file-name "Cargo.lock" root))
          (should (eq (lispm-desktop-term--plan) 'build))
          (should (equal (lispm-desktop-term--module-file) built)))
        (cl-letf (((symbol-function 'executable-find) #'ignore))
          (should-not (lispm-desktop-term--plan))))
      (let ((lispm-desktop-term-download-enabled nil))
        (should (lispm-desktop-term--building-p))))))

(ert-deftest lispm-desktop-test-term-install-prebuilt ()
  "A downloaded library is kept only when its SHA-256 is the one pinned,
and then replaces those kept for other versions."
  (lispm-desktop-test--with-term-sources
    (let* ((system-configuration "x86_64-pc-linux-gnu")
           (library (lispm-desktop-test--term-file (expand-file-name "download/lib.so" root) 0 "the library"))
           (file (lispm-desktop-term--prebuilt-file))
           (name (file-name-nondirectory file))
           (old (lispm-desktop-test--term-file
                 (expand-file-name (concat "0123456789abcdef/" name) (lispm-desktop-term--prebuilt-directory)))))
      (should-error (lispm-desktop-term--install-prebuilt library (make-string 64 ?0) file))
      (should-not (file-exists-p file))
      (should (file-exists-p old))
      (should (equal (lispm-desktop-term--install-prebuilt library (secure-hash 'sha256 "the library") file) file))
      (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string)) "the library"))
      (should-not (file-exists-p (concat file ".part")))
      (should-not (file-exists-p (file-name-directory old)))
      (should (equal (lispm-desktop-term--prebuilt-files) (list file))))))

(ert-deftest lispm-desktop-test-term-load-failure ()
  "A library that does not load leaves terminals in Eat, and is not tried
again; nothing loads while the module is being downloaded."
  (lispm-desktop-test--with-term-sources
    (let ((system-configuration "aarch64-apple-darwin24.1.0")
          (tries 0))
      (cl-letf (((symbol-function 'module-load)
                 (lambda (_file) (setq tries (1+ tries)) (error "Not a module")))
                (inhibit-message t))
        (should-not (lispm-desktop-term-load))
        (should (= tries 0))
        (lispm-desktop-test--term-pin '(("aarch64-apple-darwin" . "library")))
        (let ((library (lispm-desktop-test--term-file (lispm-desktop-term--prebuilt-file))))
          (let ((lispm-desktop-term--downloading (make-process :name "lispm-desktop-test" :command '("sleep" "5"))))
            (unwind-protect
                (should-not (lispm-desktop-term-load))
              (delete-process lispm-desktop-term--downloading)))
          (should (= tries 0))
          (should-not (lispm-desktop-term-load))
          (should-not (lispm-desktop-term-load))
          (should (= tries 1))
          (should (equal (car lispm-desktop-term--load-failure) library)))))))

(ert-deftest lispm-desktop-test-term-download ()
  "The module is downloaded from where `lispm-desktop-term-prebuilt-url'
says, under the sources' version, kept when its SHA-256 is the one
pinned, then loaded; a library changed on the release is refused, though
the release's own SHA256SUMS vouches for it, and the user is told why.
The release is a local directory: curl reads it as it reads the web."
  (skip-unless (executable-find "curl"))
  (lispm-desktop-test--with-term-sources
    (let* ((system-configuration "aarch64-apple-darwin24.1.0")
           (releases (make-temp-file "lispm-desktop-term-releases" t))
           (lispm-desktop-term-prebuilt-url (concat "file://" releases "/"))
           (release (expand-file-name (concat "term-module-" (lispm-desktop-term-source-version)) releases))
           (asset "liblispm_desktop_term-aarch64-apple-darwin.dylib")
           (file (lispm-desktop-term--prebuilt-file))
           (messages nil)
           loaded called)
      (unwind-protect
          (cl-letf (((symbol-function 'lispm-desktop-term-load) (lambda () (setq loaded t)))
                    ((symbol-function 'message)
                     (lambda (format &rest args) (push (apply #'format-message format args) messages))))
            (should-error (lispm-desktop-term-download) :type 'user-error)
            (lispm-desktop-test--term-pin '(("aarch64-apple-darwin" . "the library")))
            (make-directory release t)
            (write-region "the library" nil (expand-file-name asset release))
            (lispm-desktop-term-download (lambda () (setq called t)))
            (while lispm-desktop-term--downloading
              (accept-process-output nil 0.05))
            (should (file-exists-p file))
            (should (and loaded called))
            (should (equal (lispm-desktop-term--current-file) file))
            ;; Tampered with on the release, its SHA256SUMS along with it.
            (delete-directory (lispm-desktop-term--prebuilt-directory) t)
            (setq loaded nil called nil)
            (write-region "another library" nil (expand-file-name asset release))
            (write-region (format "%s  %s\n" (secure-hash 'sha256 "another library") asset)
                          nil (expand-file-name "SHA256SUMS" release))
            (lispm-desktop-term-download (lambda () (setq called t)))
            (while lispm-desktop-term--downloading
              (accept-process-output nil 0.05))
            (should-not (file-exists-p file))
            (should-not (or loaded called))
            (should (string-search "SHA-256 differs, so it was refused" (car messages)))
            (should (string-search "SHA-256 differs"
                                   (with-current-buffer "*lispm-desktop-term download*" (buffer-string)))))
        (delete-directory releases t)))))

(ert-deftest lispm-desktop-test-term-wheel ()
  "The wheel is reported to a program that asked for the mouse, turned into
cursor keys for one holding the whole screen, and else scrolls the
history, as Alacritty does; with Shift it always scrolls the history."
  (let ((window (selected-window))
        (old (window-buffer (selected-window)))
        sent scrolled)
    (with-temp-buffer
      (setq-local lispm-desktop-term--size '(80 . 24))
      (set-window-buffer window (current-buffer))
      (unwind-protect
          (cl-letf (((symbol-function 'lispm-desktop-term--send) (lambda (string) (push string sent)))
                    ((symbol-function 'lispm-desktop-term-module-scroll)
                     (lambda (_ lines) (push lines scrolled)))
                    ((symbol-function 'lispm-desktop-term--render) #'ignore))
            (let ((event (lambda (type)
                           (list type (list window 1 '(10 . 5) 0 nil 1 '(10 . 5) nil nil '(1 . 1))))))
              (cl-letf (((symbol-function 'lispm-desktop-term-modes) (lambda (&rest _) (logior 4 8 16))))
                (lispm-desktop-term-wheel-up (funcall event 'wheel-up))
                (lispm-desktop-term-wheel-down (funcall event 'wheel-down))
                (should (equal (reverse sent) '("\e[<64;11;6M" "\e[<65;11;6M")))
                (setq sent nil)
                (lispm-desktop-term-wheel-up (funcall event 'S-wheel-up))
                (should-not sent)
                (should (equal scrolled '(3))))
              (cl-letf (((symbol-function 'lispm-desktop-term-modes) (lambda (&rest _) 8)))
                (lispm-desktop-term-wheel-up (funcall event 'wheel-up))
                (should (equal sent '("\e[M`+&"))))
              (setq sent nil scrolled nil)
              (cl-letf (((symbol-function 'lispm-desktop-term-modes) (lambda (&rest _) 4)))
                (lispm-desktop-term-wheel-down (funcall event 'wheel-down))
                (should (equal sent '("\eOB\eOB\eOB"))))
              (cl-letf (((symbol-function 'lispm-desktop-term-modes) (lambda (&rest _) 0)))
                (lispm-desktop-term-wheel-up (funcall event 'wheel-up))
                (should (equal scrolled '(3))))))
        (set-window-buffer window old)))))

(ert-deftest lispm-desktop-test-term-clicks ()
  "A program that takes the mouse is told of a press, of the moves while
the button is held when it asked for them, and of the release; without
mouse reports, and with Shift, clicks stay Emacs's."
  (let ((window (selected-window))
        (old (window-buffer (selected-window)))
        sent)
    (with-temp-buffer
      (setq-local lispm-desktop-term--size '(80 . 24))
      (lispm-desktop-term-keys-mode 1)
      (set-window-buffer window (current-buffer))
      (unwind-protect
          (cl-letf (((symbol-function 'lispm-desktop-term--send) (lambda (string) (push string sent))))
            (let ((posn (lambda (x y) (list window 1 (cons x y) 0 nil 1 (cons x y) nil nil '(1 . 1)))))
              (cl-letf (((symbol-function 'lispm-desktop-term-modes) (lambda (&rest _) (logior 8 16 128))))
                (should (eq (key-binding [down-mouse-1]) #'lispm-desktop-term-mouse-press))
                (should (eq (key-binding [mouse-1]) #'ignore))
                (should (eq (key-binding [S-down-mouse-1]) #'lispm-desktop-term-mouse-emacs))
                (let ((unread-command-events
                       (list (list 'mouse-movement (funcall posn 4 2))
                             (list 'mouse-movement (funcall posn 4 2))
                             (list 'drag-mouse-1 (funcall posn 1 1) (funcall posn 6 3)))))
                  (lispm-desktop-term-mouse-press (list 'down-mouse-1 (funcall posn 1 1)))
                  (should (equal (reverse sent)
                                 '("\e[<0;2;2M" "\e[<32;5;3M" "\e[<0;7;4m")))))
              (setq sent nil)
              (cl-letf (((symbol-function 'lispm-desktop-term-modes) (lambda (&rest _) 8)))
                (let ((unread-command-events
                       (list (list 'mouse-movement (funcall posn 4 2))
                             (list 'mouse-3 (funcall posn 2 0)))))
                  (lispm-desktop-term-mouse-press (list 'down-mouse-3 (funcall posn 2 0)))
                  (should (equal (reverse sent) '("\e[M\"#!" "\e[M##!")))))
              (cl-letf (((symbol-function 'lispm-desktop-term-modes) (lambda (&rest _) 0)))
                (should-not (eq (key-binding [down-mouse-1]) #'lispm-desktop-term-mouse-press))
                (should-not (eq (key-binding [mouse-1]) #'ignore)))))
        (set-window-buffer window old)))))

(defmacro lispm-desktop-test--with-quit (answers documents programs &rest body)
  "Run BODY quitting through alerts answered by ANSWERS in turn, with
DOCUMENTS unsaved and PROGRAMS running.  Bind `asked' to the alerts'
messages and details, `killed', `saved' to what was killed and saved."
  (declare (indent 3))
  `(let ((answers ,answers) (asked nil) (killed nil) (saved nil)
         (kill-emacs-query-functions nil) (save-some-buffers-functions nil)
         (confirm-kill-processes t))
     (cl-letf (((symbol-function 'lispm-ui-popup-available-p) (lambda () t))
               ((symbol-function 'lispm-ui-alert)
                (lambda (_icon message buttons &optional detail)
                  (push (list message detail (mapcar #'car buttons)) asked)
                  (pop answers)))
               ((symbol-function 'lispm-desktop-platinum--unsaved-documents) (lambda () ,documents))
               ((symbol-function 'lispm-desktop-platinum--running-programs) (lambda () ,programs))
               ((symbol-function 'save-buffer) (lambda (&rest _) (push (current-buffer) saved)))
               ((symbol-function 'kill-emacs) (lambda (&rest args) (push args killed))))
       ,@body)))

(ert-deftest lispm-desktop-test-quit-asks-in-alerts ()
  "Quitting asks of each unsaved document and of the programs running in
alerts; Cancel keeps Emacs, Don't Save and Quit end it."
  (with-temp-buffer
    (let ((document (current-buffer))
          (confirm-kill-emacs nil))
      (lispm-desktop-test--with-quit '(cancel) (list document) nil
        (lispm-desktop-platinum--quit #'ignore)
        (should-not killed)
        (should (= (length asked) 1))
        (should (string-match-p "Save changes to the document .* before quitting\\?"
                                (car (car asked)))))
      (lispm-desktop-test--with-quit '(discard quit) (list document) '("claude" "zsh")
        (lispm-desktop-platinum--quit #'ignore)
        (should (equal killed '((nil nil))))
        (should-not saved)
        (should (equal (cadr (car asked)) "Quitting stops “claude” and “zsh”."))
        (should (equal (nth 2 (car asked)) '("Cancel" "Quit"))))
      (lispm-desktop-test--with-quit '(save cancel) (list document) '("zsh")
        (lispm-desktop-platinum--quit #'ignore nil t)
        (should (equal saved (list document)))
        (should-not killed)
        (should (equal (car (car asked)) "Restart Emacs while programs are running?"))))))

(ert-deftest lispm-desktop-test-quit-yes-or-no-questions-are-alerts ()
  "The questions of `kill-emacs-query-functions' and `confirm-kill-emacs'
are alerts too, the latter asked only when nothing else was."
  (lispm-desktop-test--with-quit '(yes no) nil nil
    (let ((confirm-kill-emacs #'y-or-n-p))
      (add-hook 'kill-emacs-query-functions
                (lambda () (yes-or-no-p "This Emacs session has clients; exit anyway? ")))
      (lispm-desktop-platinum--quit #'ignore)
      (should-not killed)
      (should (equal (mapcar #'car (reverse asked))
                     '("This Emacs session has clients; exit anyway?" "Really quit Emacs?")))
      (should (equal (nth 2 (car asked)) '("No" "Yes")))))
  (lispm-desktop-test--with-quit '() nil nil
    (let ((confirm-kill-emacs nil))
      (lispm-desktop-platinum--quit #'ignore)
      (should (equal killed '((nil nil))))
      (should-not asked)))
  (should (equal (lispm-desktop-platinum-quoted-names '("a" "b" "c" "d" "e")) "“a”, “b”, “c” and 2 others"))
  (should (equal (lispm-desktop-platinum-quoted-names '("*shell:a*")) "“shell:a”")))

(ert-deftest lispm-desktop-test-typed-events ()
  "Characters and function keys are typed; mouse events and the area
symbols `read-event' returns before them are not, so a panel dropped
from the menu bar outlives the release of the click that dropped it."
  (should (lispm-desktop-typed-event-p ?a))
  (should (lispm-desktop-typed-event-p 'f1))
  (should (lispm-desktop-typed-event-p 'escape))
  (should-not (lispm-desktop-typed-event-p 'tab-bar))
  (should-not (lispm-desktop-typed-event-p 'mode-line))
  (should-not (lispm-desktop-typed-event-p '(mouse-1 nil)))
  (should-not (lispm-desktop-typed-event-p nil)))

(ert-deftest lispm-desktop-test-term-keys ()
  "Keys send the bytes terminals expect: cursor keys follow the program's
mode, C-c C-c sends C-c, and Escape reaches the program."
  (should (equal (cdr (assoc "C-c C-c" lispm-desktop-term-keys)) "\C-c"))
  (should (equal (cdr (assoc "<escape>" lispm-desktop-term-keys)) "\e"))
  (should (equal (cdr (assoc "S-<return>" lispm-desktop-term-keys)) "\e[13;2u"))
  (cl-letf (((symbol-function 'lispm-desktop-term-modes) (lambda (&rest _) 1)))
    (should (equal (lispm-desktop-term--cursor-key "A") "\eOA")))
  (cl-letf (((symbol-function 'lispm-desktop-term-modes) (lambda (&rest _) 0)))
    (should (equal (lispm-desktop-term--cursor-key "A") "\e[A")))
  (should (eq (lookup-key lispm-desktop-term-keys-mode-map (kbd "C-c C-c")) #'lispm-desktop-term-send-key))
  (should (eq (lookup-key lispm-desktop-term-keys-mode-map (kbd "M-x")) #'execute-extended-command)))

(provide 'lispm-desktop-test-module-and-wheel)
;;; lispm-desktop-test-module-and-wheel.el ends here
