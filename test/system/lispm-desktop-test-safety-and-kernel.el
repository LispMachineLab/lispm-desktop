;;; lispm-desktop-test-safety-and-kernel.el --- Safety and kernel tests  -*- lexical-binding: t; -*-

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

;;;; CVE-2026-131959 (.dir-locals.el auto-mode-alist)

(defvar lispm-desktop-test--cve-2026-131959-ran nil
  "Flag set if a crafted `.dir-locals.el' mode function ever runs.")

(ert-deftest lispm-desktop-test-dir-locals-mend-blocks-cve-2026-131959 ()
  "Visiting a file under a crafted `.dir-locals.el' never runs an invalid
`auto-mode-alist' function, while valid modes still apply."
  (lispm-desktop-dir-locals-mend)
  (let ((dir (make-temp-file "lispm-desktop-cve-2026-131959-" t))
        (buffers nil))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name ".dir-locals.el" dir)
            (insert "((auto-mode-alist . ((\"\" . fundamental-mode)\n"
                    "                     (\"\\\\.txt\\\\'\" . text-mode)\n"
                    "                     (\"\\\\.md\\\\'\" (lambda () (setq lispm-desktop-test--cve-2026-131959-ran 'lambda)) t)\n"
                    "                     (\"\\\\.org\\\\'\" eval-buffer t))))\n"))
          (with-temp-file (expand-file-name "README.md" dir)
            (insert "# Readme\n"))
          (with-temp-file (expand-file-name "note.org" dir)
            (insert "(setq lispm-desktop-test--cve-2026-131959-ran 'eval-buffer)\n"))
          (with-temp-file (expand-file-name "plain.txt" dir)
            (insert "plain\n"))
          (setq lispm-desktop-test--cve-2026-131959-ran nil)
          (let ((md (find-file-noselect (expand-file-name "README.md" dir) t))
                (org (find-file-noselect (expand-file-name "note.org" dir) t))
                (txt (find-file-noselect (expand-file-name "plain.txt" dir) t)))
            (setq buffers (list md org txt))
            (should-not lispm-desktop-test--cve-2026-131959-ran)
            (should (eq (buffer-local-value 'major-mode md) 'fundamental-mode))
            (should (eq (buffer-local-value 'major-mode org) 'fundamental-mode))
            (should (eq (buffer-local-value 'major-mode txt) 'text-mode))))
      (dolist (buf buffers)
        (when (buffer-live-p buf)
          (kill-buffer buf)))
      (delete-directory dir t))))

(ert-deftest lispm-desktop-test-linux-cve-2026-131959-patch-wired ()
  "The GNU/Linux Emacs builder applies `linux/cve-2026-131959.patch'."
  (let ((patch (expand-file-name "linux/cve-2026-131959.patch" lispm-desktop-directory))
        (script (expand-file-name "linux/build-emacs.sh" lispm-desktop-directory)))
    (should (file-readable-p patch))
    (with-temp-buffer
      (insert-file-contents patch)
      (should (search-forward "set-auto-mode--from-matching-alist-entry" nil t)))
    (with-temp-buffer
      (insert-file-contents script)
      (should (search-forward "cve-2026-131959.patch" nil t)))))

;;;; Frame-Synced FRP & Generational CSP Kernel Architecture (#223)

(ert-deftest lispm-desktop-test-frame-tick-batches-frp-effects ()
  "A frame tick runs all due clients inside a single `lispm-ui-frp-batch'
transaction so diamond signal updates made across clients trigger downstream
effects at most once at the end of the frame slice."
  (lispm-desktop-test--with-frame-clock
    (let* ((sig-a (lispm-ui-signal 1))
           (sig-b (lispm-ui-signal 10))
           (sum-sig (lispm-ui-signal-combine #'+ (list sig-a sig-b)))
           (effect-runs 0)
           (observed nil)
           (eff (lispm-ui-effect sum-sig
                                 (lambda (val)
                                   (setq effect-runs (1+ effect-runs))
                                   (push val observed)))))
      (unwind-protect
          (progn
            (lispm-desktop-frame-add-client
             'client-1 (lambda (_) (lispm-ui-signal-set sig-a 2) nil) 0)
            (lispm-desktop-frame-add-client
             'client-2 (lambda (_) (lispm-ui-signal-set sig-b 20) nil) 10)
            (lispm-desktop-frame-request 'client-1)
            (lispm-desktop-frame-request 'client-2)
            (cl-letf (((symbol-function 'input-pending-p) #'ignore))
              (lispm-desktop-frame--tick))
            (should (= (lispm-ui-signal-get sum-sig) 22))
            (should (= effect-runs 1))
            (should (equal observed '(22))))
        (lispm-ui-effect-dispose eff)))))

(ert-deftest lispm-desktop-test-kernel-csp-generation-supersede-and-effect-signal ()
  "Generational `lispm-desktop-kernel-exec' and `lispm-desktop-kernel-effect-signal'
supersede stale in-flight requests per subsystem owner."
  (lispm-desktop-test--with-exec ran
    (let ((results nil))
      ;; Even when the first request did not pass `:supersede t', a subsequent
      ;; `:supersede t' request for the same owner invalidates the earlier generation:
      (lispm-desktop-kernel-exec
       "git" '("status" "--short")
       (lambda (exit output _) (push (list 'first exit output) results))
       :owner 'update :priority -20)
      (lispm-desktop-kernel-exec
       "git" '("rev-parse" "HEAD")
       (lambda (exit output _) (push (list 'second exit output) results))
       :owner 'update :supersede t :priority 20)
      (should (= (length ran) 2))
      ;; When the stale first request finishes after being superseded, its callback is dropped:
      (funcall (nth 2 (cadr ran)) 0 "stale" "")
      (should-not results)
      ;; The current generation's callback is delivered:
      (funcall (nth 2 (car ran)) 0 "abc1234" "")
      (should (equal results '((second 0 "abc1234"))))))
  ;; Streaming `on-output' callbacks of superseded requests are also dropped:
  (let* ((chunks nil)
         (outputs nil)
         (lispm-exec-function
          (lambda (_program _args _callback &rest keys)
            (push (plist-get keys :on-output) outputs))))
    (lispm-desktop-kernel-exec
     "git" '("log") #'ignore
     :owner 'update :on-output (lambda (c) (push (cons 'first c) chunks)))
    (lispm-desktop-kernel-exec
     "git" '("log") #'ignore
     :owner 'update :supersede t :on-output (lambda (c) (push (cons 'second c) chunks)))
    (funcall (cadr outputs) "old-chunk")
    (should-not chunks)
    (funcall (car outputs) "new-chunk")
    (should (equal chunks '((second . "new-chunk")))))
  ;; Synchronous completion in `lispm-desktop-kernel-effect-signal' is never overwritten by `pending':
  (let* ((lispm-exec-function
          (lambda (_program _args callback &rest _)
            (funcall callback 0 "sync-done\n" "")))
         (req-sig (lispm-ui-signal '(:program "echo" :args ("ok"))))
         (pair (lispm-desktop-kernel-effect-signal
                req-sig :owner 'buffer-manager :transform #'string-trim))
         (state-sig (car pair))
         (eff (cdr pair)))
    (unwind-protect
        (progn
          (should (eq (plist-get (lispm-ui-signal-get state-sig) :status) 'ready))
          (should (equal (plist-get (lispm-ui-signal-get state-sig) :value) "sync-done")))
      (lispm-ui-effect-dispose eff)))
  ;; Reactive `lispm-desktop-kernel-effect-signal' pipeline:
  (lispm-desktop-test--with-exec ran
    (let* ((req-sig (lispm-ui-signal nil))
           (pair (lispm-desktop-kernel-effect-signal
                  req-sig
                  :owner 'buffer-manager
                  :priority 10
                  :transform #'string-trim
                  :initial "none"))
           (state-sig (car pair))
           (eff (cdr pair)))
      (unwind-protect
          (progn
            (should (eq (plist-get (lispm-ui-signal-get state-sig) :status) 'idle))
            (lispm-ui-signal-set req-sig '(:program "ps" :args ("-axo" "pid=")))
            (should (eq (plist-get (lispm-ui-signal-get state-sig) :status) 'pending))
            (should (= (length ran) 1))
            (funcall (nth 2 (car ran)) 0 "  42 \n" "")
            (should (eq (plist-get (lispm-ui-signal-get state-sig) :status) 'ready))
            (should (equal (plist-get (lispm-ui-signal-get state-sig) :value) "42")))
        (lispm-ui-effect-dispose eff)))))

(ert-deftest lispm-desktop-test-appearance-and-console-frp-dag ()
  "Appearance signals (`lispm-desktop-look-signal', `lispm-desktop-glass-gain-signal')
and Console reactive list derivation (`lispm-desktop-console-shown-signal')
propagate deterministically."
  (let ((saved-glass lispm-desktop-glass)
        (saved-look lispm-desktop-look))
    (unwind-protect
        (progn
          (lispm-ui-frp-batch
            (lispm-ui-signal-set lispm-desktop-glass-signal t)
            (lispm-ui-signal-set lispm-desktop-look-signal 'platinum))
          (should-not (lispm-ui-signal-get lispm-desktop-glass-gain-signal))
          (lispm-ui-signal-set lispm-desktop-look-signal 'phosphor)
          (should (numberp (lispm-ui-signal-get lispm-desktop-glass-gain-signal)))
          (lispm-ui-signal-set lispm-desktop-glass-signal nil)
          (should-not (lispm-ui-signal-get lispm-desktop-glass-gain-signal)))
      (lispm-ui-frp-batch
        (lispm-ui-signal-set lispm-desktop-glass-signal saved-glass)
        (lispm-ui-signal-set lispm-desktop-look-signal saved-look))))
  ;; Console reactive stream and list derivation:
  (let ((lispm-desktop-console--events nil)
        (lispm-desktop-console--next-id 0)
        (lispm-desktop-console--severity nil)
        (lispm-desktop-console--source nil)
        (emitted nil))
    (let ((unsub (lispm-ui-stream-subscribe
                  lispm-desktop-console-event-stream
                  (lambda (ev) (push (lispm-desktop-console-event-message ev) emitted)))))
      (unwind-protect
          (progn
            (lispm-desktop-console-report 'error "Kernel" "boom")
            (lispm-desktop-console-report 'note "Store" "installed")
            (should (equal emitted '("installed" "boom")))
            (setq lispm-desktop-console--severity 'error)
            (should (equal (mapcar #'lispm-desktop-console-event-message
                                   (lispm-desktop-console--events-shown))
                           '("boom"))))
        (funcall unsub)))))

(ert-deftest lispm-desktop-test-frp-csp-benchmark-harness ()
  "The FRP + CSP benchmark harness (`bench/frp-csp-benchmark.el') runs
all three paired suites and verifies work-unit reductions."
  (let ((lispm-desktop-bench-inhibit-autorun t))
    (load (expand-file-name "bench/frp-csp-benchmark.el" lispm-desktop-directory) nil t))
  (let ((unbatched (funcall (intern "lispm-desktop-bench--run-frame-case") 10 nil))
        (batched (funcall (intern "lispm-desktop-bench--run-frame-case") 10 t))
        (imperative (funcall (intern "lispm-desktop-bench--run-list-case") 20 nil))
        (reactive (funcall (intern "lispm-desktop-bench--run-list-case") 20 t))
        (unsuperseded (funcall (intern "lispm-desktop-bench--run-csp-case") 5 nil))
        (superseded (funcall (intern "lispm-desktop-bench--run-csp-case") 5 t))
        (win-recreate (funcall (intern "lispm-desktop-bench--run-window-case") 5 nil))
        (win-pooled (funcall (intern "lispm-desktop-bench--run-window-case") 5 t)))
    (should (= (plist-get batched :work_units) 10))
    (should (> (plist-get unbatched :work_units) (plist-get batched :work_units)))
    (should (= (plist-get imperative :rows) (plist-get reactive :rows)))
    (should (< (plist-get reactive :work_units) (plist-get imperative :work_units)))
    (should (= (plist-get unsuperseded :work_units) 5))
    (should (= (plist-get superseded :work_units) 1))
    (should (> (plist-get win-recreate :work_units) (plist-get win-pooled :work_units)))
    (should (= (plist-get win-pooled :frame_allocs) 0))
    (should (= (plist-get win-pooled :render_rebuilds) 1))))

(ert-deftest lispm-desktop-test-app-window-frame-pool ()
  "Verify floating windows closed on a graphic display park in `lispm-desktop-app-window--pool',
reuse the pooled frame on reopen without `make-frame', exclude pooled frames from
`lispm-desktop-apps-windows', and destroy them on `lispm-desktop-app-window-kill'."
  (lispm-desktop-test--with-window-kinds lispm-desktop-test--window-kinds
    (let ((lispm-desktop-app-window-pool t)
          (make-frame-calls 0))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _f) t))
                ((symbol-function 'lispm-desktop-apps-window-screen) (lambda (_f) 'screen))
                ((symbol-function 'lispm-desktop-apps--put) #'ignore)
                ((symbol-function 'set-face-attribute) #'ignore)
                ((symbol-function 'make-frame)
                 (lambda (_params)
                   (setq make-frame-calls (1+ make-frame-calls))
                   'created)))
        ;; Close store: it is retired from `--frames' and parked in `--pool'
        (lispm-desktop-app-window-close 'store)
        (should-not (lispm-desktop-app-window-open-p 'store))
        (should (eq (alist-get 'store lispm-desktop-app-window--pool) 'store))
        (should (frame-parameter 'store 'lispm-desktop-pooled))
        (should-not (frame-visible-p 'store))
        ;; Reopen store: reuses pooled frame without calling `make-frame'
        (let ((reopened (lispm-desktop-app-window-make-frame 'store 'screen)))
          (should (eq reopened 'store))
          (should (= make-frame-calls 0))
          (should (lispm-desktop-app-window-open-p 'store))
          (should-not (alist-get 'store lispm-desktop-app-window--pool))
          (should-not (frame-parameter 'store 'lispm-desktop-pooled)))
        ;; Close and kill: destroys the pooled frame
        (lispm-desktop-app-window-close 'store)
        (should (eq (alist-get 'store lispm-desktop-app-window--pool) 'store))
        (cl-letf (((symbol-function 'window-list) (lambda (&rest _) nil)))
          (lispm-desktop-app-window-kill 'store))
        (should-not (alist-get 'store lispm-desktop-app-window--pool))
        (should-not (frame-live-p 'store))))))

(ert-deftest lispm-desktop-test-apps-and-store-prompts-use-lispm-ui ()
  "Desktop EMMS, ERC, Slack, App Store and ComfyUI close prompts use `lispm-ui'."
  (let ((chooses nil)
        (file-picks nil)
        (prompts nil)
        (modals nil)
        (alerts nil))
    (let ((lispm-ui-choose-function
           (lambda (choices &rest opts)
             (push (list choices opts) chooses)
             (list (caar choices))))
          (lispm-ui-choose-file-function
           (lambda (&rest opts)
             (push opts file-picks)
             (if (plist-get opts :predicate) "/tmp/music-dir" "/tmp/song.mp3")))
          (lispm-ui-form-prompt-function
           (lambda (prompt &rest opts)
             (push (list prompt opts) prompts)
             (cond ((plist-get opts :password)
                    (copy-sequence (if (string-search "Token" prompt) "xoxc-tok" "xoxd-cook")))
                   ((string-search "URL" prompt) "https://example.org/repo.git")
                   (t "#lisp"))))
          (lispm-ui-form-modal-function
           (lambda (title fields &rest _)
             (push (list title (mapcar #'car fields)) modals)
             (if (string-search "IRC" title)
                 '((server . "irc.libera.chat") (port . "6697") (nick . "ada"))
               '((name . "acme.slack.com") (user . "ada@example.com")))))
          (lispm-ui-alert-function
           (lambda (_icon msg buttons _detail)
             (push (list msg (mapcar #'car buttons)) alerts)
             'cancel)))
      ;; EMMS playlist chooser and folder/file pickers
      (let ((added nil)
            (lispm-desktop-app-emms--music-playlists '(("Mix" "/tmp/a.mp3"))))
        (cl-letf (((symbol-function 'lispm-desktop-app-emms-setup) #'ignore)
                  ((symbol-function 'lispm-desktop-app-emms--browse-later) #'ignore)
                  ((symbol-function 'emms-stop) #'ignore)
                  ((symbol-function 'emms-playlist-current-clear) #'ignore)
                  ((symbol-function 'emms-playlist-current-select-first) #'ignore)
                  ((symbol-function 'emms-start) #'ignore)
                  ((symbol-function 'emms-add-directory-tree) (lambda (d) (push (list 'dir d) added)))
                  ((symbol-function 'emms-add-file) (lambda (f) (push (list 'file f) added))))
          (dlet ((emms-playlist-buffer (generate-new-buffer " *emms playlist test*")))
            (unwind-protect
                (cl-letf (((symbol-function 'emms-track) #'list)
                          ((symbol-function 'emms-playlist-insert-track) (lambda (tr) (push tr added))))
                  (call-interactively #'lispm-desktop-app-emms-play-music-playlist))
              (kill-buffer emms-playlist-buffer)))
          (lispm-desktop-app-emms-add-folder)
          (lispm-desktop-app-emms-add-file))
        (should (equal added '((file "/tmp/song.mp3") (dir "/tmp/music-dir") (file "/tmp/a.mp3")))))
      ;; ERC connect modal, server chooser, channel join, forget confirm
      (with-temp-buffer
        (let ((joined nil)
              (lispm-desktop-app-erc-networks nil))
          (cl-letf (((symbol-function 'lispm-desktop-app-erc--server-here) (lambda () (current-buffer)))
                    ((symbol-function 'erc-server-process-alive) #'always)
                    ((symbol-function 'erc-cmd-JOIN) (lambda (ch) (setq joined ch)))
                    ((symbol-function 'lispm-desktop-app-erc-network-name) (lambda (_) "Libera"))
                    ((symbol-function 'erc-session-server) #'ignore))
            (should (equal (lispm-desktop-app-erc--read-connect)
                           '("irc.libera.chat" 6697 "ada")))
            (call-interactively #'lispm-desktop-app-erc-join)
            (should (equal joined "#lisp"))
            (dlet ((erc-session-server "irc.libera.chat"))
              (lispm-desktop-app-erc-forget))))
        (cl-letf (((symbol-function 'lispm-desktop-app-erc--server-here) #'ignore)
                  ((symbol-function 'lispm-desktop-app-erc--live-servers) (lambda () (list (current-buffer))))
                  ((symbol-function 'lispm-desktop-app-erc-network-name) (lambda (_) "Libera")))
          (should (eq (lispm-desktop-app-erc--read-server "Network: ") (current-buffer)))))
      ;; Slack modal read-workspace, token/cookie password prompts, and sign-out confirm
      (should (equal (lispm-desktop-app-slack--read-workspace) '("acme" "ada@example.com")))
      (let ((kept-secrets nil)
            (lispm-desktop-app-slack-workspaces nil))
        (cl-letf (((symbol-function 'require)
                   (let ((orig (symbol-function 'require)))
                     (lambda (feat &rest args) (or (eq feat 'slack) (apply orig feat args)))))
                  ((symbol-function 'lispm-desktop-app-chat-set-options) #'ignore)
                  ((symbol-function 'lispm-desktop-app-slack--secret) #'ignore)
                  ((symbol-function 'lispm-desktop-app-slack--keep-secret)
                   (lambda (_h k v) (push (list k v) kept-secrets)))
                  ((symbol-function 'customize-save-variable) #'ignore)
                  ((symbol-function 'lispm-desktop-app-slack--team) (lambda (_) 'team))
                  ((symbol-function 'lispm-desktop-app-slack--start) #'ignore)
                  ((symbol-function 'lispm-desktop-app-slack-list) #'ignore)
                  ((symbol-function 'lispm-desktop-app-chat-refresh) #'ignore))
          (lispm-desktop-app-slack-add-workspace "acme" "ada@example.com"))
        (should (equal kept-secrets
                       '(("ada@example.com" "xoxc-tok")
                         ("ada@example.com^cookie" "xoxd-cook")))))
      (cl-letf (((symbol-function 'lispm-desktop-app-slack--team-here) (lambda () 'team))
                ((symbol-function 'slack-team-name) (lambda (_) "acme")))
        (lispm-desktop-app-slack-sign-out))
      ;; ComfyUI unsaved close confirmation
      (with-temp-buffer
        (dlet ((lispm-comfyui--modified t)
               (lispm-comfyui--name "Flow"))
          (save-window-excursion
            (switch-to-buffer (current-buffer))
            (cl-letf (((symbol-function 'lispm-desktop-app-ui-app) (lambda (&optional _) 'comfyui))
                      ((symbol-function 'lispm-desktop-app-ui--default-buffer-p) #'ignore))
              (lispm-desktop-app-ui-close-window (selected-window))))))
      ;; App Store prompts and choosers
      (lispm-desktop-test--with-store
        (lispm-desktop-test--store-games 2)
        (let ((checked-dir nil)
              (cloned-url nil))
          (cl-letf (((symbol-function 'lispm-desktop-catalog-read)
                     (lambda (dir) (setq checked-dir dir) '(:name "t" :items nil)))
                    ((symbol-function 'lispm-desktop-catalog-problems) (lambda (&rest _) nil))
                    ((symbol-function 'make-temp-file) (lambda (&rest _) "/tmp/nope"))
                    ((symbol-function 'lispm-desktop-loading-start) #'ignore)
                    ((symbol-function 'lispm-desktop-store--status) #'ignore)
                    ((symbol-function 'lispm-desktop-store--git-steps)
                     (lambda (steps _cb) (setq cloned-url (nth 5 (car steps)))))
                    ((symbol-function 'lispm-desktop-store--open-url) #'ignore))
            (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
              (call-interactively #'lispm-desktop-store-check-catalog))
            (call-interactively #'lispm-desktop-store-install-from-url)
            (should (equal checked-dir "/tmp/music-dir"))
            (should (equal cloned-url "https://example.org/repo.git"))
            (with-current-buffer (lispm-desktop-store--buffer)
              (call-interactively #'lispm-desktop-store-show-category)
              (should (memq lispm-desktop-store--category
                            (mapcar #'car lispm-desktop-store-categories)))
              (should (eq (lispm-desktop-store--read-item "Item: ") 'calculator))
              (let ((lispm-desktop-store--selected 'calculator))
                (cl-letf (((symbol-function 'lispm-desktop-store--page-links)
                           (lambda () '(("Home" . "https://a.example") ("Docs" . "https://b.example")))))
                  (lispm-desktop-store-open-link))))))))
    (should (>= (length chooses) 5))
    (should (= (length file-picks) 3))
    (should (= (length prompts) 4))
    (should (= (length modals) 2))
    (should (= (length alerts) 3))))

(ert-deftest lispm-desktop-test-lispm-chat-status-caches-model-status ()
  "Chat status placards cache `lispm-model-status' within TTL and invalidate on hooks."
  (require 'lispm-desktop-lispm)
  (let ((lispm-desktop-lispm--status-cache nil)
        (lispm-desktop-lispm-status-cache-ttl 10.0)
        (calls 0)
        (status '(:backend openai :model "gpt-5" :message "Ready")))
    (cl-letf (((symbol-function 'lispm-model-status)
               (lambda ()
                 (cl-incf calls)
                 status)))
      (should (equal '("openai · gpt-5" "Ready")
                     (lispm-desktop-lispm-chat-status)))
      (should (= calls 1))
      (should (equal '("openai · gpt-5" "Ready")
                     (lispm-desktop-lispm-chat-status)))
      (should (= calls 1))
      (setq status '(:backend anthropic :model "claude" :message "Updated"))
      (lispm-desktop-lispm--invalidate-status-cache)
      (should (equal '("anthropic · claude" "Updated")
                     (lispm-desktop-lispm-chat-status)))
      (should (= calls 2))
      (setcar lispm-desktop-lispm--status-cache
              (- (car lispm-desktop-lispm--status-cache)
                 (+ lispm-desktop-lispm-status-cache-ttl 1.0)))
      (should (equal '("anthropic · claude" "Updated")
                     (lispm-desktop-lispm-chat-status)))
      (should (= calls 3)))))

(ert-deftest lispm-desktop-test-lispm-submit-and-region-actions ()
  "`lispm-desktop-lispm-submit' and region hooks route source selections to LispM."
  (require 'lispm-desktop-lispm)
  (let* ((agent (make-symbol "fake-agent"))
         (stopped nil)
         (told nil)
         (scheduled nil)
         (buf (generate-new-buffer "*lispm-submit-test*")))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'lispm-desktop-lispm--buffer-agent) (lambda () agent))
                    ((symbol-function 'lispm-stop-at-condition) (lambda (ag) (push ag stopped)))
                    ((symbol-function 'lispm-tell) (lambda (ag text &rest _) (setq told (list ag text))))
                    ((symbol-function 'lispm-chat-schedule) (lambda (ag) (push ag scheduled))))
            (lispm-desktop-lispm-submit buf "Explain\n```elisp\n(+ 1 2)\n```\n")
            (should (equal stopped (list agent)))
            (should (equal told (list agent "Explain\n```elisp\n(+ 1 2)\n```\n")))
            (should (equal scheduled (list agent))))
          (let ((sent nil))
            (cl-letf (((symbol-function 'lispm-desktop-lispm--buffer-agent) (lambda () nil))
                      ((symbol-function 'lispm-desktop-lispm-send)
                       (lambda (target text) (setq sent (list target text)))))
              (lispm-desktop-lispm-submit buf "fallback")
              (should (equal sent (list buf "fallback"))))))
      (when (buffer-live-p buf) (kill-buffer buf))))
  ;; Prepare and display hooks switch away from Files/Shells and preserve point.
  (let ((selected nil)
        (shown nil)
        (main-calls nil)
        (src (generate-new-buffer "region-src.el"))
        (ag (generate-new-buffer "*region-agent*")))
    (unwind-protect
        (with-current-buffer src
          (insert "line1\nline2\nline3\n")
          (cl-letf (((symbol-function 'lispm-terminal-p) (lambda (&optional _) nil))
                    ((symbol-function 'lispm-desktop-sidebar-current-view) (lambda () 'files))
                    ((symbol-function 'lispm-desktop-sidebar-select)
                     (lambda (view) (push view selected)))
                    ((symbol-function 'lispm-agents-show)
                     (lambda (b) (push b shown)))
                    ((symbol-function 'lispm-desktop-main-area-display-file)
                     (lambda (b alist) (push (list b alist) main-calls) (selected-window))))
            (lispm-desktop-agent--prepare-region-action src)
            (should (equal selected '(agents)))
            (save-window-excursion
              (set-window-buffer (selected-window) src)
              (lispm-desktop-agent--display-region-action ag src 7)
              (should (equal shown (list ag)))
              (should (equal main-calls (list (list src nil))))
              (should (= (window-point (selected-window)) 7)))))
      (when (buffer-live-p src) (kill-buffer src))
      (when (buffer-live-p ag) (kill-buffer ag)))))

(ert-deftest lispm-desktop-test-popup-context-items-does-not-mutate-keymap ()
  "Context menu building copies KEYMAP before adding region agent entries."
  (let ((orig (make-sparse-keymap))
        (seen-menu nil)
        (lispm-agents-actions-mode t))
    (keymap-set orig "x" #'ignore)
    (cl-letf (((symbol-function 'lispm-agents-populate-region-menu)
               (lambda (menu &optional _buf _beg _end)
                 (setq seen-menu menu)
                 (define-key-after menu [lispm-agents-explain]
                   '(menu-item "Explain" ignore))
                 menu))
              ((symbol-function 'lispm-desktop-popup-keymap-items)
               (lambda (km) (and (lookup-key km [lispm-agents-explain])
                                 '((:label "Explain" :action ignore)))))
              ((symbol-function 'lispm-desktop-popup-augment-items)
               (lambda (items &optional _win) items)))
      (let ((items (lispm-desktop-popup-context-items orig nil)))
        (should items)
        (should seen-menu)
        (should-not (eq seen-menu orig))
        (should-not (lookup-key orig [lispm-agents-explain]))))))

(ert-deftest lispm-desktop-test-packages-disables-yas-menu ()
  "`lispm-desktop-setup-common-packages' disables `yas-use-menu' before activating yasnippet."
  (let ((stub-dir (make-temp-file "lispm-desktop-yas-stub-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "yasnippet.el" stub-dir)
            (insert ";;; yasnippet.el --- test stub -*- lexical-binding: t; -*-\n"
                    "(defvar lispm-desktop-test--yas-menu-at-init 'unset)\n"
                    "(defgroup yasnippet nil \"Stub.\" :group 'editing)\n"
                    "(defcustom yas-use-menu 'abbreviate \"Stub.\" :type 'symbol :group 'yasnippet)\n"
                    "(defun yas-global-mode (&optional _arg)\n"
                    "  (setq lispm-desktop-test--yas-menu-at-init yas-use-menu))\n"
                    "(provide 'yasnippet)\n"))
          (let* ((form
                  (prin1-to-string
                   `(progn
                      (require 'cl-lib)
                      (setq use-package-always-ensure nil)
                      (autoload 'yas-global-mode "yasnippet" nil t)
                      (require 'lispm-desktop-packages)
                      (cl-letf (((symbol-function 'lispm-desktop-packages--refresh-missing) #'ignore)
                                ((symbol-function 'lispm-desktop-gui-p) #'ignore)
                                ((symbol-function 'which-key-mode) #'ignore)
                                ((symbol-function 'vertico-mode) #'ignore)
                                ((symbol-function 'savehist-mode) #'ignore)
                                ((symbol-function 'marginalia-mode) #'ignore)
                                ((symbol-function 'lispm-desktop-setup-completion-packages) #'ignore)
                                ((symbol-function 'recentf-mode) #'ignore)
                                ((symbol-function 'save-place-mode) #'ignore)
                                ((symbol-function 'lispm-desktop-load-theme) #'ignore)
                                ((symbol-function 'lispm-desktop-setup-evil-package) #'ignore))
                        (lispm-desktop-setup-common-packages))
                      (prin1 (list lispm-desktop-test--yas-menu-at-init yas-use-menu)))))
                 (out (with-temp-buffer
                        (should
                         (= 0 (call-process
                               (expand-file-name invocation-name invocation-directory)
                               nil t nil
                               "-Q" "--batch"
                               "-L" stub-dir
                               "-L" (expand-file-name "lisp" lispm-desktop-directory)
                               "-L" (file-name-directory (locate-library "lispm-kit-i18n"))
                               "--eval" form)))
                        (goto-char (point-max))
                        (backward-sexp)
                        (read (current-buffer)))))
            (should (equal out '(nil nil)))))
      (delete-directory stub-dir t))))

(provide 'lispm-desktop-test-safety-and-kernel)
;;; lispm-desktop-test-safety-and-kernel.el ends here
