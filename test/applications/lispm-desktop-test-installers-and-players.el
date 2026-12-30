;;; lispm-desktop-test-installers-and-players.el --- Installers and players tests  -*- lexical-binding: t; -*-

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

(defmacro lispm-desktop-test--with-brew (script &rest body)
  "Run BODY with a brew of SCRIPT, a shell script, alone on PATH beside the
programs it installs; BIN is its directory.  A program it installs is a
script it writes into BIN."
  (declare (indent 1))
  `(let* ((bin (make-temp-file "lispm-test-brew" t))
          (exec-path (list bin))
          (process-environment (cons (concat "PATH=" bin ":/bin:/usr/bin") process-environment))
          (lispm-desktop-needs--jobs nil)
          (lispm-desktop-needs--requests nil)
          (lispm-desktop-needs--homebrew nil)
          (lispm-desktop-needs--process nil))
     (ignore bin)
     (with-temp-file (expand-file-name "brew" bin)
       (insert "#!/bin/sh\nBIN=" (shell-quote-argument bin) "\n" ,script))
     (set-file-modes (expand-file-name "brew" bin) #o755)
     (unwind-protect
         (cl-letf (((symbol-function 'lispm-desktop-app-window-close) #'ignore))
           ,@body)
       (when (process-live-p lispm-desktop-needs--process)
         (delete-process lispm-desktop-needs--process))
       (delete-directory bin t))))

(defun lispm-desktop-test--wait (predicate)
  "Wait until PREDICATE returns non-nil, ten seconds at most."
  (let ((deadline (+ (float-time) 10)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))))

(ert-deftest lispm-desktop-test-needs-install-one-at-a-time ()
  "Installs run one at a time, in order, with Homebrew; once they all
end, what waited for them is called back."
  (lispm-desktop-test--with-brew
      "echo \"start $3\" >> $BIN/log; sleep 0.2
printf '#!/bin/sh\\n' > $BIN/$3; chmod +x $BIN/$3; echo \"end $3\" >> $BIN/log; echo \"Pouring $3\"\n"
    (let (answer)
      (lispm-desktop-needs-install lispm-desktop-test--needs "EMMS" (lambda (present) (setq answer (list present))))
      (lispm-desktop-test--wait (lambda () answer))
      (should (equal answer '(t)))
      (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "log" bin))
                                       (split-string (buffer-string) "\n" t))
                     '("start lispm-test-player" "end lispm-test-player"
                       "start lispm-test-tagger" "end lispm-test-tagger")))
      (should (equal (lispm-desktop-needs--status) "Installed lispm-test-player and lispm-test-tagger."))
      (should-not (lispm-desktop-needs-running-p)))))

(ert-deftest lispm-desktop-test-needs-install-waits-for-locks ()
  "An install another brew's lock stops tries again after a while."
  (lispm-desktop-test--with-brew
      "if [ ! -e $BIN/tried ]; then touch $BIN/tried
echo 'Error: A `brew install` process has already locked /opt/homebrew/Cellar/openssl@3.'; exit 1; fi
printf '#!/bin/sh\\n' > $BIN/$3; chmod +x $BIN/$3\n"
    (let ((lispm-desktop-needs-lock-wait 0.1)
          answer)
      (lispm-desktop-needs-install (list (cadr lispm-desktop-test--needs)) "EMMS"
                                   (lambda (present) (setq answer (list present))))
      (lispm-desktop-test--wait (lambda () answer))
      (should (equal answer '(t))))))

(ert-deftest lispm-desktop-test-needs-install-fails-and-retries ()
  "An install that fails says Homebrew's error and answers nil; tried
again, it installs."
  (lispm-desktop-test--with-brew
      "if [ ! -e $BIN/tried ]; then touch $BIN/tried; echo 'Error: No available formula'; exit 1; fi
printf '#!/bin/sh\\n' > $BIN/$3; chmod +x $BIN/$3\n"
    (let (answer)
      (lispm-desktop-needs-install (list (cadr lispm-desktop-test--needs)) "EMMS"
                                   (lambda (present) (setq answer (list present))))
      (lispm-desktop-test--wait (lambda () answer))
      (should (equal answer '(nil)))
      (should (equal (lispm-desktop-needs--job-error (car lispm-desktop-needs--jobs)) "Error: No available formula"))
      (should (equal (lispm-desktop-needs--status) "lispm-test-tagger could not be installed."))
      (lispm-desktop-needs-retry)
      (lispm-desktop-test--wait (lambda () (not (lispm-desktop-needs-running-p))))
      (should (eq (lispm-desktop-needs--job-state (car lispm-desktop-needs--jobs)) 'installed)))))

(ert-deftest lispm-desktop-test-needs-cargo-first ()
  "A program Homebrew lacks Cargo builds, from its crate, as the command
copied says; Cargo comes first, from Homebrew's rust, while it is missing."
  (let ((gateway '(program "lispm-test-gateway" :for "models" :cargo "lispm-test-gateway"))
        (player (car lispm-desktop-test--needs)))
    (should (equal (lispm-desktop-needs-provider gateway) '(cargo "lispm-test-gateway")))
    (should (equal (lispm-desktop-needs-install-command gateway) "cargo install --locked lispm-test-gateway"))
    (should (lispm-desktop-needs-installable-p gateway))
    (should (equal (lispm-desktop-needs-provider (lispm-desktop-needs-cargo)) '(brew "rust")))
    (cl-letf (((symbol-function 'lispm-desktop-needs-present-p) #'ignore))
      (should (equal (mapcar #'lispm-desktop-needs-name (lispm-desktop-needs--with-cargo (list player gateway)))
                     '("lispm-test-player" "cargo" "lispm-test-gateway")))
      (should (equal (mapcar #'lispm-desktop-needs-name (lispm-desktop-needs--with-cargo (list player)))
                     '("lispm-test-player"))))
    (cl-letf (((symbol-function 'lispm-desktop-needs-present-p)
               (lambda (need) (equal (lispm-desktop-needs-name need) "cargo"))))
      (should (equal (mapcar #'lispm-desktop-needs-name (lispm-desktop-needs--with-cargo (list gateway)))
                     '("lispm-test-gateway"))))
    (should (string-match-p "Cargo, Rust's package manager, builds" (lispm-desktop-needs-detail (list gateway))))))

(defun lispm-desktop-test--fake-cargo (bin script)
  "Write a cargo of SCRIPT, a shell script, into BIN."
  (with-temp-file (expand-file-name "cargo" bin)
    (insert "#!/bin/sh\n" script))
  (set-file-modes (expand-file-name "cargo" bin) #o755))

(ert-deftest lispm-desktop-test-needs-cargo-install ()
  "Cargo builds a program into its own directory, off PATH: found there,
the directory goes on PATH, and the program is installed; Cargo failing
says its error."
  (lispm-desktop-test--with-brew ""
    (let* ((home (make-temp-file "lispm-test-cargo" t))
           (process-environment (cons (concat "CARGO_HOME=" home) process-environment))
           (need '(program "lispm-test-gateway" :for "models" :cargo "lispm-test-gateway"))
           answer)
      (unwind-protect
          (progn
            (lispm-desktop-test--fake-cargo
             bin "echo \"$*\" > \"$CARGO_HOME/args\"
echo '   Compiling lispm-test-gateway v1.0.0'
mkdir -p \"$CARGO_HOME/bin\"
printf '#!/bin/sh\\n' > \"$CARGO_HOME/bin/$3\"
chmod +x \"$CARGO_HOME/bin/$3\"\n")
            (should-not (lispm-desktop-needs-present-p need))
            (lispm-desktop-needs-install (list need) "Gateway" (lambda (present) (setq answer (list present))))
            (lispm-desktop-test--wait (lambda () answer))
            (should (equal answer '(t)))
            (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "args" home)) (buffer-string))
                           "install --locked lispm-test-gateway\n"))
            (should (equal (lispm-desktop-needs--status) "Installed lispm-test-gateway."))
            (should (equal (executable-find "lispm-test-gateway")
                           (expand-file-name "bin/lispm-test-gateway" home)))
            (should (string-search (expand-file-name "bin" home) (getenv "PATH")))
            ;; What Cargo built stays when its application goes.
            (should-not (lispm-desktop-needs-brewed-p need))
            (delete-file (expand-file-name "bin/lispm-test-gateway" home))
            (lispm-desktop-test--fake-cargo
             bin "echo '    Updating crates.io index'
echo 'error: could not find `lispm-test-gateway` in registry `crates-io` with version `*`' >&2
exit 101\n")
            (setq answer nil)
            (lispm-desktop-needs-install (list need) "Gateway" (lambda (present) (setq answer (list present))))
            (lispm-desktop-test--wait (lambda () answer))
            (should (equal answer '(nil)))
            (should (equal (lispm-desktop-needs--job-error (car lispm-desktop-needs--jobs))
                           "error: could not find `lispm-test-gateway` in registry `crates-io` with version `*`")))
        (delete-directory home t)))))

(ert-deftest lispm-desktop-test-needs-lisp-install ()
  "What LispM gets itself installs with a function of its own: the
Installer shows what it says and how far it is, and ends as it says;
failed, it tries again; stopped, it stops it, and hears no more of it."
  (let ((lispm-desktop-needs--jobs nil)
        (lispm-desktop-needs--requests nil)
        (lispm-desktop-needs--process nil)
        (there nil)
        (report nil)
        (done nil)
        (stopped nil)
        (answer nil))
    (cl-letf (((symbol-function 'lispm-desktop-app-window-close) #'ignore)
              ((symbol-function 'lispm-desktop-needs-show) #'ignore))
      (let ((need (list 'program "lispm-test-kernel" :for "background work"
                        :present (lambda () there)
                        :install (lambda (r d) (setq report r done d) (lambda () (setq stopped t))))))
        (should (equal (lispm-desktop-needs-provider need) (list 'lisp (lispm-desktop-needs-get need :install))))
        (should (lispm-desktop-needs-installable-p need))
        (should-not (lispm-desktop-needs-install-command need))
        (should-not (lispm-desktop-needs-present-p need))
        (lispm-desktop-needs-install (list need) "LispM" (lambda (present) (setq answer (list present))))
        (should (eq (car (lispm-desktop-needs-job-state need)) 'installing))
        (funcall report "Downloading…" 0.5)
        (should (equal (lispm-desktop-needs-job-state need) '(installing 0.5 nil)))
        (should (equal (lispm-desktop-needs--status) "Installing lispm-test-kernel (1 of 1)…"))
        (when (image-type-available-p 'svg)
          (with-current-buffer (lispm-desktop-needs--buffer)
            (lispm-desktop-needs--render)
            (should (string-search "Downloading… 50%" (buffer-string)))))
        (setq there t)
        (funcall done nil)
        (should (equal answer '(t)))
        (should (eq (car (lispm-desktop-needs-job-state need)) 'installed))
        ;; Failed, it says why; tried again, it runs again, and stops.
        (setq there nil answer nil)
        (lispm-desktop-needs-install (list need) "LispM" (lambda (present) (setq answer (list present))))
        (funcall done "No program for this computer")
        (should (equal answer '(nil)))
        (should (equal (lispm-desktop-needs-job-state need) '(failed nil "No program for this computer")))
        (lispm-desktop-needs-retry)
        (should (eq (car (lispm-desktop-needs-job-state need)) 'installing))
        (lispm-desktop-needs-stop)
        (should stopped)
        (should (eq (car (lispm-desktop-needs-job-state need)) 'cancelled))
        (funcall done nil)
        (should (eq (car (lispm-desktop-needs-job-state need)) 'cancelled))
        ;; One that signals fails, saying what it signalled.
        (setq answer nil)
        (lispm-desktop-needs-install
         (list (list 'program "lispm-test-broken" :for "nothing" :present #'ignore
                     :install (lambda (_r _d) (error "Offline"))))
         "LispM" (lambda (present) (setq answer (list present))))
        (should (equal answer '(nil)))
        (should (equal (nth 2 (lispm-desktop-needs-job-state '(program "lispm-test-broken"))) "Offline"))))))

(ert-deftest lispm-desktop-test-needs-brewed ()
  "What Homebrew installed is found in its Cellar or Caskroom, whoever had
it installed, and a library in its keg, a tap's formula by its own name;
Apple's command line tools never are."
  (let* ((prefix (make-temp-file "lispm-test-prefix" t))
         (exec-path (list (expand-file-name "bin" prefix)))
         (process-environment (copy-sequence process-environment))
         (lispm-desktop-needs-brew-places nil))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "bin" prefix))
          (with-temp-file (expand-file-name "bin/brew" prefix)
            (insert "#!/bin/sh\n"))
          (set-file-modes (expand-file-name "bin/brew" prefix) #o755)
          (make-directory (expand-file-name "Cellar/mpv" prefix) t)
          (make-directory (expand-file-name "Caskroom/1password-cli" prefix) t)
          (make-directory (expand-file-name "Cellar/holon" prefix) t)
          (make-directory (expand-file-name "opt/tdlib/lib" prefix) t)
          (with-temp-file (expand-file-name "opt/tdlib/lib/libtdjson.dylib" prefix))
          (should (lispm-desktop-needs-brewed-p '(program "mpv" :for "playing music" :brew "mpv")))
          (should (lispm-desktop-needs-brewed-p '(program "holon" :for "running agents" :brew "holon-run/tap/holon")))
          (should (lispm-desktop-needs-present-p '(library "TDLib" :for "Telegram" :brew "owner/tap/tdlib"
                                                           :file "lib/libtdjson.dylib")))
          (should (lispm-desktop-needs-brewed-p '(program "op" :for "reading vaults" :cask "1password-cli")))
          (should-not (lispm-desktop-needs-brewed-p '(program "yt-dlp" :for "fetching videos" :brew "yt-dlp")))
          (should-not (lispm-desktop-needs-brewed-p '(program "cc" :for "building" :xcode t))))
      (delete-directory prefix t))))

(ert-deftest lispm-desktop-test-needs-guarded ()
  "A need is in use while a command guarded needs it, unless that command
is one of those set aside."
  (let ((lispm-desktop-needs--guards nil))
    (defalias 'lispm-desktop-test--guarded (lambda () (interactive)))
    (unwind-protect
        (progn
          (lispm-desktop-needs-guard 'lispm-desktop-test--guarded "EMMS" (list (car lispm-desktop-test--needs)))
          (should (lispm-desktop-needs-guarded-p (car lispm-desktop-test--needs)))
          (should-not (lispm-desktop-needs-guarded-p (car lispm-desktop-test--needs) '(lispm-desktop-test--guarded)))
          (should-not (lispm-desktop-needs-guarded-p (cadr lispm-desktop-test--needs))))
      (lispm-desktop-needs-unguard 'lispm-desktop-test--guarded)
      (fmakunbound 'lispm-desktop-test--guarded))))

(ert-deftest lispm-desktop-test-needs-uninstall ()
  "Uninstalling runs Homebrew's uninstall one at a time in the Installer,
for what Homebrew installed only; once all are done, the run says so and
what waited is called back.  One Homebrew refuses fails with its words."
  (lispm-desktop-test--with-brew
      "if [ \"$3\" = lispm-test-kept ]; then echo 'Error: Refusing to uninstall lispm-test-kept'; exit 1; fi
echo \"$1 $2 $3\" >> $BIN/log; rm -f $BIN/$3\n"
    (dolist (name '("lispm-test-player" "lispm-test-tagger" "lispm-test-kept"))
      (with-temp-file (expand-file-name name bin)))
    (cl-letf (((symbol-function 'lispm-desktop-needs-brewed-p)
               (lambda (need) (file-exists-p (expand-file-name (lispm-desktop-needs-name need) bin)))))
      (let ((absent '(program "lispm-test-absent" :for "nothing" :brew "lispm-test-absent"))
            (kept '(program "lispm-test-kept" :for "something else" :brew "lispm-test-kept"))
            answer)
        (lispm-desktop-needs-uninstall (append lispm-desktop-test--needs (list absent)) "EMMS"
                                       (lambda (done) (setq answer (list done))))
        (lispm-desktop-test--wait (lambda () answer))
        (should (equal answer '(t)))
        (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "log" bin))
                                         (split-string (buffer-string) "\n" t))
                       '("uninstall --formula lispm-test-player" "uninstall --formula lispm-test-tagger")))
        (should (equal (lispm-desktop-needs--status) "Uninstalled lispm-test-player and lispm-test-tagger."))
        (should (seq-every-p (lambda (job) (eq (lispm-desktop-needs--job-state job) 'removed))
                             lispm-desktop-needs--jobs))
        (setq answer nil)
        (lispm-desktop-needs-uninstall (list kept) "Other" (lambda (done) (setq answer (list done))))
        (lispm-desktop-test--wait (lambda () answer))
        (should (equal answer '(nil)))
        (should (equal (lispm-desktop-needs--job-error (car lispm-desktop-needs--jobs))
                       "Error: Refusing to uninstall lispm-test-kept"))
        (should (equal (lispm-desktop-needs--status) "lispm-test-kept could not be uninstalled."))))))

(ert-deftest lispm-desktop-test-needs-without-homebrew ()
  "Without Homebrew, installing offers it first; declined, what Homebrew
would install fails, and what waited is answered nil."
  (let ((system-type 'gnu/linux)
        (exec-path nil)
        (lispm-desktop-needs-brew-places nil)
        (lispm-desktop-needs--jobs nil)
        (lispm-desktop-needs--requests nil)
        (lispm-desktop-needs--homebrew nil)
        (asked nil)
        answer)
    (cl-letf (((symbol-function 'lispm-ui-alert)
               (lambda (_icon message &rest _) (push message asked) 'cancel))
              ((symbol-function 'lispm-desktop-app-window-close) #'ignore))
      (lispm-desktop-needs-install lispm-desktop-test--needs "EMMS" (lambda (present) (setq answer (list present))))
      (lispm-desktop-test--wait (lambda () answer))
      (should (equal asked '("Install Homebrew first?")))
      (should (equal answer '(nil)))
      (should (seq-every-p (lambda (job) (equal (lispm-desktop-needs--job-error job) "Homebrew is not installed."))
                           lispm-desktop-needs--jobs)))))

(ert-deftest lispm-desktop-test-app-emms-mdls ()
  "Spotlight's tags, as mdls prints them, are read: strings, the first of
a list, numbers as written, nothing for null."
  (with-temp-buffer
    (insert "kMDItemAlbum            = \"Abbey Road\"\n"
            "kMDItemAudioTrackNumber = 3\n"
            "kMDItemAuthors          = (\n    \"The Beatles\",\n    \"Someone\"\n)\n"
            "kMDItemComposer         = (null)\n"
            "kMDItemTitle            = \"Say \\\"Something\\\"\"\n")
    (should (equal (lispm-desktop-app-emms--mdls-value "kMDItemAlbum") "Abbey Road"))
    (should (equal (lispm-desktop-app-emms--mdls-value "kMDItemAudioTrackNumber") "3"))
    (should (equal (lispm-desktop-app-emms--mdls-value "kMDItemAuthors") "The Beatles"))
    (should-not (lispm-desktop-app-emms--mdls-value "kMDItemComposer"))
    (should (equal (lispm-desktop-app-emms--mdls-value "kMDItemTitle") "Say \"Something\""))
    (should-not (lispm-desktop-app-emms--mdls-value "kMDItemGenre"))))

(ert-deftest lispm-desktop-test-app-emms-import-music ()
  "The Music library's songs kept as files are cached with Music's tags,
its playlists kept of them; songs without a file, or protected, are
counted as left to Music."
  (let* ((file (make-temp-file "lispm-music-playlists"))
         (lispm-desktop-app-emms-music-playlists-file file)
         (lispm-desktop-app-emms--music-playlists 'unread)
         (cache nil)
         (emms-cache-dirty nil))
    (unwind-protect
        (cl-letf (((symbol-function 'emms-track) (lambda (type name) (list type name)))
                  ((symbol-function 'emms-track-set)
                   (lambda (track field value) (nconc track (list (cons field value)))))
                  ((symbol-function 'emms-cache-set) (lambda (_type path track) (push (cons path track) cache)))
                  ((symbol-function 'emms-cache-save) #'ignore))
          (let ((result (lispm-desktop-app-emms--import
                         '(:total 5
                           :tracks ((:id "A" :path "/m/a.m4a" :name "Song A" :artist "Band" :trackNumber 2
                                     :year 0 :duration 181.6 :kind "AAC audio file")
                                    (:id "B" :path "/m/b.m4p" :name "Song B" :kind "Protected AAC audio file")
                                    (:id "C" :path nil :name "Song C" :kind "MPEG audio file")
                                    (:id "D" :path "/m/d.mp3" :name "Song D" :kind "MPEG audio file")
                                    (:id "E" :path "/m/e.m4a" :name "Song E" :kind "AAC audio file"
                                     :protected t))
                           :playlists ((:name "Mix" :ids ("D" "B" "A")) (:name "Gone" :ids ("C")))))))
            (should (equal (take 3 result) '(2 1 3)))
            (should (equal (sort (copy-sequence (nth 3 result)) #'string<) '("/m/a.m4a" "/m/d.mp3"))))
          (let ((a (cdr (assoc "/m/a.m4a" cache))))
            (should (equal (alist-get 'info-title (cddr a)) "Song A"))
            (should (equal (alist-get 'info-tracknumber (cddr a)) "2"))
            (should (= (alist-get 'info-playing-time (cddr a)) 182))
            (should-not (assq 'info-year (cddr a))))
          (should (equal (lispm-desktop-app-emms-music-playlists) '(("Mix" "/m/d.mp3" "/m/a.m4a"))))
          (setq lispm-desktop-app-emms--music-playlists 'unread)
          (should (equal (lispm-desktop-app-emms-music-playlists) '(("Mix" "/m/d.mp3" "/m/a.m4a")))))
      (delete-file file))))

(ert-deftest lispm-desktop-test-app-emms-reader-rebuilt ()
  "The reader of the Music library is built once, and again only when its
sources change."
  (let ((lispm-desktop-app-emms-reader-directory (make-temp-file "lispm-music-library" t)))
    (unwind-protect
        (let ((stamp (lispm-desktop-app-emms--reader-stamp)))
          (should-not (lispm-desktop-app-emms--reader-built-p))
          (make-directory (file-name-directory stamp) t)
          (with-temp-file stamp (insert (lispm-desktop-app-emms--reader-sources-hash)))
          (should (lispm-desktop-app-emms--reader-built-p))
          (with-temp-file stamp (insert "sources of before"))
          (should-not (lispm-desktop-app-emms--reader-built-p)))
      (delete-directory lispm-desktop-app-emms-reader-directory t))))

(ert-deftest lispm-desktop-test-app-emms-not-read ()
  "When the Music library could not be read, the alert says why and its
Open Privacy Settings opens Media & Apple Music in System Settings."
  (let ((asked nil) (opened nil))
    (cl-letf (((symbol-function 'lispm-ui-alert)
               (lambda (_icon message buttons &optional detail)
                 (setq asked (list message (mapcar #'car buttons) detail))
                 'settings))
              ((symbol-function 'call-process)
               (lambda (program &rest arguments) (setq opened (cons program (last arguments))) 0)))
      (lispm-desktop-app-emms--not-read '(:error "Access denied.")))
    (should (equal (car asked) "The Music library could not be read."))
    (should (equal (nth 1 asked) '("Open Privacy Settings" "OK")))
    (should (string-prefix-p "Access denied." (nth 2 asked)))
    (should (equal opened (list "open" lispm-desktop-app-emms-media-settings)))))

(ert-deftest lispm-desktop-test-app-emms-readable ()
  "Emacs may read the files imported, or macOS keeps them from it, as it
keeps ~/Music from an application not let read the media library, or
none of them is there."
  (let ((file (make-temp-file "lispm-song")))
    (unwind-protect
        (progn
          (should (eq (lispm-desktop-app-emms-readable-p (list "/no/such/song.m4a" file)) t))
          (should-not (lispm-desktop-app-emms-readable-p (list "/no/such/song.m4a")))
          (cl-letf (((symbol-function 'insert-file-contents-literally)
                     (lambda (name &rest _)
                       (signal 'file-error (list "Opening input file" "Operation not permitted" name)))))
            (should (eq (lispm-desktop-app-emms-readable-p (list file)) 'denied))))
      (delete-file file)))
  (should (equal (lispm-desktop-app-emms--application "/Applications/LispM.app/Contents/MacOS/") "LispM"))
  (should (equal (lispm-desktop-app-emms--application "/usr/local/bin/") "Emacs")))

(ert-deftest lispm-desktop-test-app-emms-imported-unreadable ()
  "Songs imported that Emacs may not read are said so, naming the
application to let read the media library, and Open Privacy Settings
opens Media & Apple Music; songs it may read are counted."
  (let ((asked nil) (opened nil) (readable 'denied))
    (cl-letf (((symbol-function 'lispm-desktop-app-emms-readable-p) (lambda (_) readable))
              ((symbol-function 'lispm-desktop-app-emms--application) (lambda (&rest _) "LispM"))
              ((symbol-function 'lispm-ui-alert)
               (lambda (_icon message buttons &optional detail)
                 (setq asked (list message (mapcar #'car buttons) detail))
                 'settings))
              ((symbol-function 'call-process)
               (lambda (program &rest arguments) (setq opened (cons program (last arguments))) 0)))
      (lispm-desktop-app-emms--imported nil '(426 9 31 ("/m/a.m4a")))
      (should (equal (car asked) "426 songs and 9 playlists came from Music, but LispM may not read them."))
      (should (equal (nth 1 asked) '("Open Privacy Settings" "OK")))
      (should (string-search "Turn LispM on in Privacy & Security, Media & Apple Music" (nth 2 asked)))
      (should (equal opened (list "open" lispm-desktop-app-emms-media-settings)))
      (setq readable t opened nil)
      (lispm-desktop-app-emms--imported nil '(426 9 31 ("/m/a.m4a")))
      (should (equal (car asked) "426 songs and 9 playlists came from Music."))
      (should (equal (nth 1 asked) '("OK"))))))

(ert-deftest lispm-desktop-test-app-emms-players ()
  "EMMS plays with its default players whose programs are installed, mpv
only when it is, then macOS's afplay where it is."
  (skip-unless (locate-library "emms-setup"))
  (require 'emms-setup)
  (cl-letf (((symbol-function 'executable-find) (lambda (name &rest _) (equal name "afplay"))))
    (let ((players (lispm-desktop-app-emms-players)))
      (should-not (memq 'emms-player-mpv players))
      (should (eq (car (last players)) 'emms-player-afplay))
      (should (fboundp 'emms-player-afplay-playable-p))))
  (cl-letf (((symbol-function 'executable-find) (lambda (name &rest _) (equal name "mpv"))))
    (should (memq 'emms-player-mpv (lispm-desktop-app-emms-players)))
    (should-not (memq 'emms-player-afplay (lispm-desktop-app-emms-players)))))

(ert-deftest lispm-desktop-test-store-archive-updates ()
  "An item from the package archives can be updated when the archives, as
last read, hold a newer package than installed; one pinned, when its
catalog pins another commit; one built in, never."
  (lispm-desktop-test--with-store
    (let ((package-alist (list (list 'emms (package-desc-create :name 'emms :version '(20260414 1505)))))
          (package-archive-contents
           (list (list 'emms (package-desc-create :name 'emms :version '(20261001 900)))))
          (lispm-desktop-store-installed
           '((emms :kind app :name "EMMS" :command emms-browser :package emms :installed "20260414.1505")
             (elfeed :kind app :name "Elfeed" :command elfeed :installed "aaa"
                     :package (elfeed :url "https://example.org/elfeed" :rev "aaa"))
             (calculator :kind app :name "Calculator" :command calc :installed "built-in"))))
      (should (lispm-desktop-store-update-available-p 'emms))
      (should-not (lispm-desktop-store-update-available-p 'elfeed))
      (should-not (lispm-desktop-store-update-available-p 'calculator))
      (should (equal (lispm-desktop-store-updates) '(emms)))
      (should (string-search "to the package archives' newest, 20261001.900"
                             (lispm-desktop-store--changes (lispm-desktop-store--installed 'emms)
                                                           (lispm-desktop-store--installed 'emms))))
      (setq package-archive-contents
            (list (list 'emms (package-desc-create :name 'emms :version '(20260414 1505)))))
      (should-not (lispm-desktop-store-update-available-p 'emms)))))

(ert-deftest lispm-desktop-test-store-updates-quietly ()
  "An update installing by itself asks nothing: a pinned package goes to
the commit its catalog pins now, and is kept as installed so."
  (lispm-desktop-test--with-store
    (let ((repinned nil))
      (setq lispm-desktop-store-installed
            '((elfeed :kind app :name "Elfeed" :command elfeed :installed "aaa"
                      :package (elfeed :url "https://example.org/elfeed" :rev "aaa")))
            lispm-desktop-store--catalogs
            '((:url "https://example.org/store"
               :items ((elfeed :kind app :name "Elfeed" :command elfeed
                               :package (elfeed :url "https://example.org/elfeed" :rev "bbb"))))))
      (cl-letf (((symbol-function 'lispm-desktop-store--confirm)
                 (lambda (&rest _) (error "Asked")))
                ((symbol-function 'lispm-desktop-store-installer--update)
                 (lambda (name rev _former &optional _assets) (setq repinned (list name rev)) rev))
                ((symbol-function 'lispm-desktop-store--register) #'ignore))
        (lispm-desktop-store-update 'elfeed t))
      (should (equal repinned '(elfeed "bbb")))
      (should (equal (plist-get (lispm-desktop-store--installed 'elfeed) :installed) "bbb"))
      (should-not (lispm-desktop-store-update-available-p 'elfeed)))))

(ert-deftest lispm-desktop-test-store-updates-install-by-themselves ()
  "Updates found install by themselves once LispM is idle, quietly, but an
application open waits for its window to close; told not to, nothing
installs and the updates wait."
  (lispm-desktop-test--with-store
    (let ((updated nil) (scheduled nil) (lispm-desktop-store--update-timer nil)
          (lispm-desktop-store-update-automatically t))
      (cl-letf (((symbol-function 'lispm-desktop-store-updates) (lambda () '(elfeed emms hermes)))
                ((symbol-function 'lispm-desktop-app-window-open-p) (lambda (id) (eq id 'elfeed)))
                ((symbol-function 'lispm-desktop-store-update)
                 (lambda (id &optional quietly) (push (cons id quietly) updated)))
                ((symbol-function 'run-with-idle-timer)
                 (lambda (seconds _repeat function) (setq scheduled (list seconds function)) 'timer)))
        (lispm-desktop-store--checked-updates)
        (should (equal scheduled '(60 lispm-desktop-store--install-updates)))
        (setq scheduled nil)
        (lispm-desktop-store--install-updates)
        (should (equal (nreverse updated) '((emms . t) (hermes . t))))
        (should (equal scheduled '(60 lispm-desktop-store--install-updates)))
        (setq updated nil scheduled nil lispm-desktop-store--update-timer nil
              lispm-desktop-store-update-automatically nil)
        (lispm-desktop-store--checked-updates)
        (lispm-desktop-store--install-updates)
        (should-not updated)
        (should-not scheduled)))))

(ert-deftest lispm-desktop-test-store-updates-wait-another-idle-minute ()
  "Updates waiting for an application's window, looked at again while
LispM has been idle a while, wait another idle minute rather than being
looked at again at once, round and round."
  (lispm-desktop-test--with-store
    (let ((scheduled nil) (lispm-desktop-store--update-timer nil)
          (lispm-desktop-store-update-automatically t))
      (cl-letf (((symbol-function 'lispm-desktop-store-updates) (lambda () '(elfeed)))
                ((symbol-function 'lispm-desktop-app-window-open-p) (lambda (_id) t))
                ((symbol-function 'current-idle-time) (lambda () (seconds-to-time 300)))
                ((symbol-function 'run-with-idle-timer)
                 (lambda (seconds _repeat function) (setq scheduled (list seconds function)) 'timer)))
        (lispm-desktop-store--install-updates)
        (should (equal scheduled '(360.0 lispm-desktop-store--install-updates)))))))

(ert-deftest lispm-desktop-test-store-checks-along-software-update ()
  "The App Store looks for updates whenever Software Update checks, unless
it is checking already."
  (lispm-desktop-test--with-update
    (let ((checked 0)
          (lispm-desktop-update-check-hook (list #'lispm-desktop-store--check-along))
          (lispm-desktop-store--checking nil))
      (cl-letf (((symbol-function 'lispm-desktop-update-checkouts)
                 (lambda (&optional callback) (when callback (funcall callback nil))))
                ((symbol-function 'lispm-desktop-store-check-for-updates)
                 (lambda (&rest _) (setq checked (1+ checked)))))
        (lispm-desktop-update-check)
        (should (= checked 1))
        (setq lispm-desktop-store--checking t)
        (lispm-desktop-update-check)
        (should (= checked 1))))))

(ert-deftest lispm-desktop-test-settings-applications-updates ()
  "Software Update's panel says whether the App Store's applications update
by themselves, with a check box saving the choice, and which can be
updated, with a button showing them in the App Store."
  ;; Drawn as SVG: an Emacs without librsvg cannot.
  (skip-unless (image-type-available-p 'svg))
  (lispm-desktop-test--with-store
    (let ((saved nil) (lispm-desktop-store-update-automatically t))
      (setq lispm-desktop-store-installed '((elfeed :kind app :name "Elfeed" :command elfeed)))
      (cl-letf (((symbol-function 'lispm-desktop-store-updates) (lambda () '(elfeed)))
                ((symbol-function 'customize-save-variable)
                 (lambda (variable value) (push (cons variable value) saved))))
        (with-temp-buffer
          (lispm-desktop-settings--applications)
          (let ((text (concat (buffer-string)
                              (mapconcat #'identity
                                         (delq nil (mapcar (lambda (position)
                                                             (get-text-property position 'lispm-ui-label))
                                                           (number-sequence (point-min) (1- (point-max)))))
                                         " "))))
            (dolist (label '("Update applications automatically" "Elfeed" "can be updated" "Show Updates"))
              (should (string-search label text)))))))))

(provide 'lispm-desktop-test-installers-and-players)
;;; lispm-desktop-test-installers-and-players.el ends here
