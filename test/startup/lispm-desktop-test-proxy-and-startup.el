;;; lispm-desktop-test-proxy-and-startup.el --- Proxy and startup tests  -*- lexical-binding: t; -*-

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

;;;; The proxy

(ert-deftest lispm-desktop-test-proxy-server-and-url ()
  "The proxy's address is HOST:PORT, a scheme before it passed over, an IPv6
host in brackets; its URL tells programs its kind, a SOCKS5 proxy looking
names up."
  (should (equal (lispm-desktop-proxy-parse-server "127.0.0.1:7890") '("127.0.0.1" . 7890)))
  (should (equal (lispm-desktop-proxy-parse-server " http://proxy.example:8080/ ") '("proxy.example" . 8080)))
  (should (equal (lispm-desktop-proxy-parse-server "[::1]:1080") '("::1" . 1080)))
  (dolist (bad '(nil "" "127.0.0.1" "127.0.0.1:" ":7890" "host:0" "host:65536" "a b:1" "::1:1080"))
    (should-not (lispm-desktop-proxy-parse-server bad)))
  (should (equal (lispm-desktop-proxy--url 'http "127.0.0.1:7890") "http://127.0.0.1:7890"))
  (should (equal (lispm-desktop-proxy--url 'socks5 "[::1]:1080") "socks5h://[::1]:1080"))
  (should-not (lispm-desktop-proxy--url nil "127.0.0.1:7890"))
  (should-not (lispm-desktop-proxy--url 'http nil)))

(ert-deftest lispm-desktop-test-proxy-direct-hosts ()
  "This computer is always reached directly, and so are the exceptions and
the hosts below them; \"*\" is every host."
  (let ((lispm-desktop-proxy-exceptions '("example.com" ".intranet" "*.corp.example")))
    (dolist (host '("localhost" "127.0.0.1" "127.0.0.2" "::1" "[::1]" "example.com" "www.Example.com"
                    "wiki.intranet" "a.corp.example"))
      (should (lispm-desktop-proxy-direct-p host)))
    (dolist (host '("notexample.com" "example.org" "intranet.example" "github.com"))
      (should-not (lispm-desktop-proxy-direct-p host)))
    (should (equal (lispm-desktop-proxy-direct-hosts)
                   '("localhost" "127.0.0.1" "::1" "example.com" ".intranet" "*.corp.example"))))
  (let ((lispm-desktop-proxy-exceptions '("*")))
    (should (lispm-desktop-proxy-direct-p "github.com"))))

(defmacro lispm-desktop-test--with-proxy-environment (&rest body)
  "Run BODY with an environment of its own, set with no proxy of LispM's."
  (declare (indent 0))
  `(let ((process-environment (copy-sequence process-environment))
         (lispm-desktop-proxy--original-environment nil)
         (lispm-desktop-proxy-change-functions nil))
     (dolist (variable (append lispm-desktop-proxy-variables lispm-desktop-proxy-exception-variables))
       (setenv variable nil))
     ,@body))

(ert-deftest lispm-desktop-test-proxy-environment ()
  "The programs Emacs starts are told the proxy, and the hosts reached
directly, those the environment named before kept; without a proxy, the
environment is as it was."
  (lispm-desktop-test--with-proxy-environment
    (setenv "https_proxy" "http://old:1")
    (setenv "NO_PROXY" "corp.example")
    (lispm-desktop-proxy--apply 'socks5 "127.0.0.1:7890" '("intranet"))
    (dolist (variable lispm-desktop-proxy-variables)
      (should (equal (getenv variable) "socks5h://127.0.0.1:7890")))
    (should (equal (getenv "no_proxy") "localhost,127.0.0.1,::1,intranet"))
    (should (equal (getenv "NO_PROXY") "localhost,127.0.0.1,::1,intranet,corp.example"))
    ;; Another proxy, then none: what was there before is back.
    (lispm-desktop-proxy--apply 'http "proxy.example:8080" nil)
    (should (equal (getenv "https_proxy") "http://proxy.example:8080"))
    (should (equal (getenv "NO_PROXY") "localhost,127.0.0.1,::1,corp.example"))
    (lispm-desktop-proxy--apply nil "proxy.example:8080" nil)
    (should (equal (getenv "https_proxy") "http://old:1"))
    (should (equal (getenv "NO_PROXY") "corp.example"))
    (should-not (getenv "ALL_PROXY"))
    (should-not (getenv "no_proxy"))
    ;; No proxy, nothing was set: nothing is touched.
    (setenv "ALL_PROXY" "socks5://mine:1")
    (lispm-desktop-proxy--apply nil nil nil)
    (should (equal (getenv "ALL_PROXY") "socks5://mine:1"))))

(ert-deftest lispm-desktop-test-proxy-follows-its-settings ()
  "A setting changed, by the panel, Customize or `setq', is followed at
once, and the browser is told; a binding with `let' changes nothing."
  (lispm-desktop-test--with-proxy-environment
    (let ((lispm-desktop-proxy-type nil)
          (lispm-desktop-proxy-server "127.0.0.1:7890")
          (lispm-desktop-proxy-exceptions nil)
          (told nil))
      (add-hook 'lispm-desktop-proxy-change-functions (lambda (url hosts) (push (list url hosts) told)))
      (lispm-desktop-proxy--changed 'lispm-desktop-proxy-type 'http 'set nil)
      (should (equal (car told) '("http://127.0.0.1:7890" ("localhost" "127.0.0.1" "::1"))))
      (should (equal (getenv "http_proxy") "http://127.0.0.1:7890"))
      (lispm-desktop-proxy--changed 'lispm-desktop-proxy-type 'socks5 'let nil)
      (lispm-desktop-proxy--changed 'lispm-desktop-proxy-type 'socks5 'set (current-buffer))
      (should (= (length told) 1))
      (lispm-desktop-proxy--changed 'lispm-desktop-proxy-type nil 'set nil)
      (should (equal (car told) '(nil ("localhost" "127.0.0.1" "::1"))))
      (should-not (getenv "http_proxy")))))

(ert-deftest lispm-desktop-test-proxy-url-locator ()
  "url.el goes through an HTTP proxy, but not to a host reached directly;
under a SOCKS5 proxy its streams go through socks.el, and without one,
url.el finds proxies as it did."
  (let ((lispm-desktop-proxy-type 'http)
        (lispm-desktop-proxy-server "127.0.0.1:7890")
        (lispm-desktop-proxy-exceptions nil)
        (lispm-desktop-proxy--url-locator (lambda (_ host) (concat "BEFORE " host)))
        (url (url-generic-parse-url "https://example.com/")))
    (should (equal (lispm-desktop-proxy-find-for-url url "example.com") "PROXY 127.0.0.1:7890"))
    (should (equal (lispm-desktop-proxy-find-for-url url "localhost") "DIRECT"))
    (let ((lispm-desktop-proxy-type 'socks5))
      (should (equal (lispm-desktop-proxy-find-for-url url "example.com") "DIRECT")))
    (let ((lispm-desktop-proxy-type nil))
      (should (equal (lispm-desktop-proxy-find-for-url url "example.com") "BEFORE example.com")))))

(ert-deftest lispm-desktop-test-proxy-socks-streams ()
  "Under a SOCKS5 proxy, url.el's streams are opened through it, HTTPS's
negotiated over it and its certificate checked; others open as before."
  ;; Loaded before they are stubbed, as opening a stream loads them.
  (mapc #'require '(socks gnutls nsm puny))
  (let ((lispm-desktop-proxy-type 'socks5)
        (lispm-desktop-proxy-server "127.0.0.1:1080")
        (lispm-desktop-proxy-exceptions nil)
        (url-gateway-unplugged nil)
        (url-gateway-method 'native)
        (calls nil))
    (cl-letf (((symbol-function 'socks-open-network-stream)
               (lambda (_name _buffer host service)
                 (push (list 'socks socks-server host service) calls)
                 'stream))
              ((symbol-function 'gnutls-negotiate)
               (lambda (&rest spec) (push (list 'tls (plist-get spec :hostname)) calls) 'tls-stream))
              ((symbol-function 'nsm-verify-connection)
               (lambda (stream host port) (push (list 'check stream host port) calls) stream)))
      (let ((open (lambda (&rest args) (push (cons 'direct args) calls) 'direct-stream)))
        (should (eq (lispm-desktop-proxy--url-open-stream open "n" nil "example.com" 80) 'stream))
        (should (equal (car calls) '(socks ("LispM" "127.0.0.1" 1080 5) "example.com" 80)))
        (setq calls nil)
        (should (eq (lispm-desktop-proxy--url-open-stream open "n" nil "example.com" 443 'tls) 'tls-stream))
        (should (equal (reverse calls) '((socks ("LispM" "127.0.0.1" 1080 5) "example.com" 443)
                                         (tls "example.com")
                                         (check tls-stream "example.com" 443))))
        (setq calls nil)
        (should (eq (lispm-desktop-proxy--url-open-stream open "n" nil "127.0.0.1" 8080) 'direct-stream))
        (let ((lispm-desktop-proxy-type 'http))
          (should (eq (lispm-desktop-proxy--url-open-stream open "n" nil "example.com" 80 'tls)
                      'direct-stream)))
        (should (equal (mapcar #'car calls) '(direct direct)))))))

(defun lispm-desktop-test--proxy-server (kind)
  "Start a proxy of KIND, `http' or `socks5', on a free loopback port; return
its process.  It answers each request itself, with a page naming the host
asked for, and keeps the hosts in its `hosts' property."
  (let ((server
         (make-network-process
          :name "lispm-desktop-test-proxy" :server t :host 'local :service t
          :coding 'binary :noquery t
          :filter
          (lambda (connection string)
            (let* ((server (process-get connection 'server))
                   (input (concat (or (process-get connection 'input) "") string))
                   (state (or (process-get connection 'state) (if (eq kind 'socks5) 'greeting 'request)))
                   (answer (lambda (host)
                             (process-put server 'hosts (cons host (process-get server 'hosts)))
                             (let ((body (format "proxied %s" host)))
                               (process-send-string
                                connection
                                (format "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                                        (length body) body))))))
              (pcase state
                ((and 'greeting (guard (>= (length input) 3)))
                 (process-send-string connection (unibyte-string 5 0))
                 (setq input "" state 'connect))
                ((and 'connect (guard (and (>= (length input) 5)
                                           (>= (length input) (+ 7 (aref input 4))))))
                 (process-put connection 'host (substring input 5 (+ 5 (aref input 4))))
                 (process-send-string connection (unibyte-string 5 0 0 1 0 0 0 0 0 0))
                 (setq input "" state 'request))
                ((and 'request (guard (string-search "\r\n\r\n" input)))
                 (funcall answer (or (process-get connection 'host)
                                     (and (string-match "\\`GET http://\\([^/:]+\\)" input)
                                          (match-string 1 input))))
                 (setq input "" state 'answered)))
              (process-put connection 'input input)
              (process-put connection 'state state)))
          :log (lambda (server connection _message)
                 (process-put connection 'server server)))))
    server))

(ert-deftest lispm-desktop-test-proxy-url-retrieves-through-it ()
  "url.el retrieves through an HTTP proxy and through a SOCKS5 one."
  (dolist (kind '(http socks5))
    (let* ((server (lispm-desktop-test--proxy-server kind))
           (lispm-desktop-proxy-type kind)
           (lispm-desktop-proxy-server (format "127.0.0.1:%d" (process-contact server :service)))
           (lispm-desktop-proxy-exceptions nil)
           (url-proxy-locator #'lispm-desktop-proxy-find-for-url)
           (url-request-noninteractive t))
      (advice-add 'url-open-stream :around #'lispm-desktop-proxy--url-open-stream)
      (unwind-protect
          (let ((buffer (url-retrieve-synchronously "http://lispm-test.invalid/page" t t 10)))
            (should buffer)
            (with-current-buffer buffer
              (goto-char (point-min))
              (should (search-forward "proxied lispm-test.invalid" nil t)))
            (kill-buffer buffer)
            (should (equal (process-get server 'hosts) '("lispm-test.invalid"))))
        (advice-remove 'url-open-stream #'lispm-desktop-proxy--url-open-stream)
        (delete-process server)))))

;;;; Startup

(ert-deftest lispm-desktop-test-startup-login-command ()
  "LispM opens at login as it runs now: its application through open(1)
where it runs in one, else its Emacs, with its init directory either way."
  (let ((user-emacs-directory "/Users/u/.lispm/lispm-desktop/")
        (invocation-name "Emacs"))
    (let ((system-type 'darwin)
          (invocation-directory "/Applications/LispM.app/Contents/MacOS/"))
      (should (equal (lispm-desktop-startup-login-command)
                     '("/usr/bin/open" "-a" "/Applications/LispM.app"
                       "--args" "--init-directory=/Users/u/.lispm/lispm-desktop/"))))
    (let ((system-type 'gnu/linux)
          (invocation-name "emacs")
          (invocation-directory "/usr/local/bin/"))
      (should (equal (lispm-desktop-startup-login-command)
                     '("/usr/local/bin/emacs" "--init-directory=/Users/u/.lispm/lispm-desktop/"))))))

(ert-deftest lispm-desktop-test-startup-login-files ()
  "The launch agent is a property list running the command at load,
naming the application it opens; the autostart entry quotes and escapes
the command as the desktop entry specification asks."
  (let* ((agent (lispm-desktop-startup--launch-agent
                 '("/usr/bin/open" "-a" "/Applications/A & B.app" "--args" "--init-directory=/x/")
                 "org.lispmachinelab.lispm"))
         (plist (with-temp-buffer
                  (insert agent)
                  (car (xml-parse-region (point-min) (point-max)))))
         (dict (car (xml-get-children plist 'dict)))
         (strings (mapcar (lambda (node) (car (xml-node-children node)))
                          (xml-get-children (car (xml-get-children dict 'array)) 'string))))
    (should (eq (xml-node-name plist) 'plist))
    (should (equal strings '("/usr/bin/open" "-a" "/Applications/A & B.app" "--args" "--init-directory=/x/")))
    (should (string-search (concat "<string>" lispm-desktop-startup-login-label "</string>") agent))
    (should (string-search "<key>RunAtLoad</key>\n  <true/>" agent))
    (should (string-search "<string>org.lispmachinelab.lispm</string>" agent))
    (should-not (string-search "AssociatedBundleIdentifiers"
                               (lispm-desktop-startup--launch-agent '("/usr/bin/open" "-a" "/x.app")))))
  (let ((entry (lispm-desktop-startup--autostart-entry
                '("/usr/bin/emacs" "--init-directory=/home/u/my dir/" "100%" "a$b\\c"))))
    (should (string-search "[Desktop Entry]\nType=Application\n" entry))
    (should (string-search "Exec=/usr/bin/emacs \"--init-directory=/home/u/my dir/\" 100%% \"a\\\\$b\\\\\\\\c\"\n"
                           entry))))

(ert-deftest lispm-desktop-test-startup-open-at-login ()
  "Opening at login writes the login file, only when it changed, and
turning it off deletes it; where there is none, it cannot be turned on."
  (let* ((directory (make-temp-file "lispm-desktop-test-login" t))
         (file (expand-file-name "LaunchAgents/lispm.plist" directory))
         (text "first"))
    (cl-letf (((symbol-function 'lispm-desktop-startup-login-file) (lambda () file))
              ((symbol-function 'lispm-desktop-startup--login-text) (lambda () text)))
      (unwind-protect
          (progn
            (should-not (lispm-desktop-startup-login-p))
            (lispm-desktop-open-at-login t)
            (should (lispm-desktop-startup-login-p))
            (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string)) "first"))
            ;; The same again: left as it is.
            (set-file-times file 0)
            (lispm-desktop-open-at-login t)
            (should (time-equal-p (file-attribute-modification-time (file-attributes file)) 0))
            (setq text "second")
            (lispm-desktop-open-at-login t)
            (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string)) "second"))
            (lispm-desktop-open-at-login nil)
            (should-not (file-exists-p file))
            (should-not (lispm-desktop-startup-login-p))
            (lispm-desktop-open-at-login nil))
        (delete-directory directory t))
      (cl-letf (((symbol-function 'lispm-desktop-startup-login-file) #'ignore))
        (should-not (lispm-desktop-startup-login-p))
        (should-error (lispm-desktop-open-at-login t) :type 'user-error)))))

(ert-deftest lispm-desktop-test-startup-item-names ()
  "A startup item is named by its :name, else after what it opens; a copy
with a key changed leaves the item as it was."
  (let ((lispm-desktop-apps '((browser :name "Browser"))))
    (pcase-dolist (`(,item ,kind ,name)
                   '(((:app browser) app "Browser")
                     ((:app stickies) app "Stickies")
                     ((:file "~/notes/todo.org") file "todo.org")
                     ((:file "~/projects/") file "projects")
                     ((:program "OLLAMA_HOST=0.0.0.0 /opt/bin/ollama serve") program "ollama")
                     ((:program "ollama serve" :name "Models") program "Models")
                     ((:command magit-status) command "magit-status")
                     ((:name "Odd") nil "Odd")))
      (should (eq (lispm-desktop-startup-item-kind item) kind))
      (should (equal (lispm-desktop-startup-item-name item) name))))
  (let ((item (list :program "a" :disabled t)))
    (should (equal (lispm-desktop-startup-item-with item :disabled nil) '(:program "a")))
    (should (equal (lispm-desktop-startup-item-with item :name "A") '(:program "a" :disabled t :name "A")))
    (should (equal item '(:program "a" :disabled t)))))

(defvar lispm-desktop-test--startup-opened nil
  "What the startup items opened in a test, last first.")

(defun lispm-desktop-test-startup-command ()
  "Note that a startup item called this command."
  (interactive)
  (push 'command lispm-desktop-test--startup-opened))

(ert-deftest lispm-desktop-test-startup-items-open ()
  "The startup items open in their order: applications, documents in the
editor, folders in the Finder window, commands; those turned off do not,
and one that cannot open is told of, the others opening still.  As
LispM's terminal, only programs and commands open."
  (let* ((directory (make-temp-file "lispm-desktop-test-startup" t))
         (document (expand-file-name "todo.org" directory))
         (lispm-desktop-test--startup-opened nil)
         (lispm-desktop-started-as 'desktop)
         (terminal nil)
         (lispm-desktop-apps '((browser :name "Browser")))
         (told nil)
         (lispm-desktop-startup-items
          `((:app browser)
            (:file ,document)
            (:app nowhere)
            (:file ,directory :disabled t)
            (:file ,directory)
            (:command lispm-desktop-test-startup-command)
            (:command lispm-desktop-test-startup-command :disabled t))))
    (write-region "" nil document nil 'silent)
    (cl-letf (((symbol-function 'lispm-desktop-apps-activate)
               (lambda (app) (push (list 'app app) lispm-desktop-test--startup-opened)))
              ((symbol-function 'lispm-desktop-editor-open-file)
               (lambda (file) (push (list 'file file) lispm-desktop-test--startup-opened)))
              ((symbol-function 'lispm-desktop-finder-open-directory)
               (lambda (folder) (push (list 'folder folder) lispm-desktop-test--startup-opened)))
              ((symbol-function 'message)
               (lambda (format &rest args) (setq told (apply #'format-message format args)))))
      (unwind-protect
          (progn
            (lispm-desktop-startup-open-items)
            (let ((lispm-desktop-test--startup-opened nil)
                  (lispm-desktop-started-as 'terminal))
              (lispm-desktop-startup-open-items)
              (setq terminal lispm-desktop-test--startup-opened)))
        (delete-directory directory t)))
    (should (equal (reverse lispm-desktop-test--startup-opened)
                   `((app browser) (file ,document) (folder ,directory) command)))
    (should (string-search "nowhere" told))
    (should (equal terminal '(command)))))

(ert-deftest lispm-desktop-test-startup-program ()
  "A program runs in the background, in its directory, its output in its
own buffer; quitting does not ask about it, a second open leaves it
running alone, and its stop is noted with its exit code."
  (let* ((directory (make-temp-file "lispm-desktop-test-program" t))
         (item `(:program "pwd; echo started; read line; exit 3" :name "lispm-test-service"
                          :directory ,directory))
         (changes 0)
         (lispm-desktop-startup-changed-hook (list (lambda () (setq changes (1+ changes))))))
    (unwind-protect
        (let ((process (progn (lispm-desktop-startup-open-item item)
                              (lispm-desktop-startup-program-process item))))
          (should (process-live-p process))
          (should-not (process-query-on-exit-flag process))
          (should (eq (lispm-desktop-startup-program-status item) 'running))
          (lispm-desktop-startup-open-item item)
          (should (eq (lispm-desktop-startup-program-process item) process))
          (process-send-string process "go\n")
          ;; Until its sentinel has noted the stop: Emacs may see a
          ;; process gone before it runs its sentinel.
          (with-timeout (10 (error "The program's stop was never noted"))
            (while (not (equal (lispm-desktop-startup-program-status item) '(exited . 3)))
              (accept-process-output nil 0.05)))
          (with-current-buffer (lispm-desktop-startup-program-buffer-name item)
            (should (string-search (directory-file-name (file-truename directory))
                                   (file-truename (buffer-string))))
            (should (string-search "started" (buffer-string)))
            (should (string-search "exit code 3" (buffer-string))))
          (should (equal (lispm-desktop-startup-program-status item) '(exited . 3)))
          (should (>= changes 2)))
      (when-let* ((buffer (get-buffer (lispm-desktop-startup-program-buffer-name item))))
        (let ((kill-buffer-query-functions nil))
          (kill-buffer buffer)))
      (delete-directory directory t))))

(ert-deftest lispm-desktop-test-startup-service ()
  "A service an installed package offers is a startup item: named as the
service, run as LispM Agent runs it, its output in its own buffer, told of
by the Startup panel with its sandbox level, and opened as LispM's
terminal too.  One no package offers is not installed."
  (skip-unless (require 'lispm-services nil t))
  (let* ((lispm-services nil)
         (lispm-service-levels '((lispm-desktop-test-echo . none)))
         (lispm-service--processes nil)
         (lispm-service--ended nil)
         (changes 0)
         (lispm-services-changed-hook (list #'lispm-desktop-startup--services-changed))
         (lispm-desktop-startup-changed-hook (list (lambda () (setq changes (1+ changes)))))
         (item '(:service lispm-desktop-test-echo)))
    (lispm-define-service 'lispm-desktop-test-echo
			  :name "Echo" :description "Says it is up, then waits."
			  :command '("sh" "-c" "echo up; exec sleep 30"))
    (unwind-protect
        (progn
          (should (eq (lispm-desktop-startup-item-kind item) 'service))
          (should (equal (lispm-desktop-startup-item-name item) "Echo"))
          (should (equal (lispm-desktop-settings--startup-item-note item)
                         "service, no sandbox: Says it is up, then waits."))
          (lispm-desktop-startup-open-item item)
          (should (eq (lispm-desktop-startup-service-status item) 'running))
          (should (> changes 0))
          (should (equal (lispm-desktop-settings--startup-item-note item)
                         "running, no sandbox: Says it is up, then waits."))
          (let ((lispm-service-levels '((lispm-desktop-test-echo . middle))))
            (should (equal (lispm-desktop-settings--startup-item-note item)
                           "running, sandbox Middle: Says it is up, then waits.")))
          (cl-flet ((up () (with-current-buffer (lispm-service-buffer-name 'lispm-desktop-test-echo)
                             (string-search "\nup\n" (buffer-string)))))
            (lispm-desktop-test--wait #'up)
            (should (up)))
          (lispm-service-stop 'lispm-desktop-test-echo)
          ;; The process may already be dead while its sentinel is still
          ;; queued.  The panel gets the exit code from that sentinel.
          (lispm-desktop-test--wait
           (lambda () (eq (car-safe (lispm-desktop-startup-service-status item)) 'exited)))
          (should (string-prefix-p "stopped, exit" (lispm-desktop-settings--startup-item-note item)))
          (let ((lispm-desktop-started-as 'terminal))
            (should (lispm-desktop-startup-opens-p item)))
          (let ((gone '(:service lispm-desktop-test-gone)))
            (should (equal (lispm-desktop-settings--startup-item-note gone) "service, not installed"))
            (should-error (lispm-desktop-startup-open-item gone))))
      (lispm-service-stop 'lispm-desktop-test-echo)
      (when-let* ((buffer (get-buffer (lispm-service-buffer-name 'lispm-desktop-test-echo))))
        (kill-buffer buffer)))))

(defun lispm-desktop-test--popup-choosing (label)
  "Return a stand-in for `lispm-desktop-settings--popup-under-button' that
chooses the item LABEL, following submenus, and runs it."
  (lambda (items) (lispm-ui-menu--run (funcall (lispm-desktop-test--choose label) items))))

(ert-deftest lispm-desktop-test-startup-add-service ()
  "Add… pops up a menu of what can open at startup; its Service submenu
lists the services packages offer, each with the sandbox levels.  The
one chosen is added, its level kept as the service's own, and it is
offered no more, the level it has checked."
  (skip-unless (require 'lispm-services nil t))
  (let ((lispm-services nil)
        (lispm-service-levels nil)
        (lispm-desktop-startup-items nil)
        (shown nil))
    (lispm-define-service 'lispm-desktop-test-echo :name "Echo" :command '("true"))
    (cl-letf (((symbol-function 'lispm-desktop-settings--popup-under-button)
               (lambda (items)
                 (setq shown items)
                 (funcall (lispm-desktop-test--popup-choosing "Middle") items)))
              ((symbol-function 'customize-save-variable)
               (lambda (variable value) (set variable value))))
      (lispm-desktop-settings--startup-add))
    (should (equal (mapcar (lambda (item) (and (consp item) (plist-get item :label))) shown)
                   '("Application" "Document or Folder…" "Program, Run in the Background…"
                     "Service, in the Sandbox" nil "Emacs Command…")))
    (should (equal lispm-desktop-startup-items '((:service lispm-desktop-test-echo))))
    (should (equal lispm-service-levels '((lispm-desktop-test-echo . middle))))
    (let ((echo (car (lispm-desktop-settings--startup-service-items))))
      (should-not (lispm-ui-menu--enabled-p echo))
      (should (plist-get echo :checked))
      (should (plist-get (seq-find (lambda (item) (equal (plist-get item :label) "Middle"))
                                   (lispm-ui-menu--submenu echo))
                         :checked)))))

(ert-deftest lispm-desktop-test-startup-add-app ()
  "Add…'s Application submenu lists the applications by name; one among
the startup items already is checked and not offered again."
  (let* ((lispm-desktop-apps '((stickies :name "Stickies") (browser :name "Browser")))
         (lispm-desktop-startup-items '((:app browser)))
         (items (lispm-desktop-settings--startup-app-items)))
    (should (equal (mapcar (lambda (item) (plist-get item :label)) items) '("Browser" "Stickies")))
    (should (plist-get (car items) :checked))
    (should-not (lispm-ui-menu--enabled-p (car items)))
    (cl-letf (((symbol-function 'customize-save-variable)
               (lambda (variable value) (set variable value))))
      (lispm-ui-menu--run (cadr items)))
    (should (equal lispm-desktop-startup-items '((:app browser) (:app stickies))))))

(ert-deftest lispm-desktop-test-startup-after-start ()
  "The startup items open once Emacs waits for input, never in a batch
Emacs."
  (let ((scheduled nil))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_time _repeat function &rest _) (setq scheduled function))))
      (lispm-desktop-startup--after-start)
      (should-not scheduled)
      (let ((noninteractive nil))
        (lispm-desktop-startup--after-start))
      (should (eq scheduled #'lispm-desktop-startup-open-items)))))

(ert-deftest lispm-desktop-test-settings-startup-panel ()
  "The Startup panel shows what LispM starts as, saved as chosen, whether
LispM opens at login and the startup items, each turned on or off by its
check box, and adds and removes them."
  ;; Drawn as SVG: an Emacs without librsvg cannot.
  (skip-unless (image-type-available-p 'svg))
  (let ((saved nil)
        (login nil)
        (answers nil)
        (choice nil)
        (lispm-desktop-start-as 'desktop)
        (lispm-desktop-startup-items '((:app browser) (:program "ollama serve" :disabled t))))
    (cl-letf (((symbol-function 'lispm-desktop-startup-login-file) (lambda () "/nowhere/lispm.plist"))
              ((symbol-function 'lispm-desktop-open-at-login) (lambda (open) (setq login (list open))))
              ((symbol-function 'lispm-desktop-settings--popup-under-button)
               (lambda (items) (funcall (lispm-desktop-test--popup-choosing choice) items)))
              ((symbol-function 'customize-save-variable)
               (lambda (variable value) (push (cons variable value) saved) (set variable value)))
              ((symbol-function 'completing-read) (lambda (&rest _) (pop answers)))
              ((symbol-function 'read-string) (lambda (&rest _) (pop answers)))
              ((symbol-function 'read-directory-name) (lambda (&rest _) (pop answers))))
      (with-current-buffer (lispm-desktop-settings-select 'startup)
        (let ((text (concat (buffer-string)
                            (mapconcat #'identity
                                       (delq nil (mapcar (lambda (position)
                                                           (get-text-property position 'lispm-ui-label))
                                                         (number-sequence (point-min) (1- (point-max)))))
                                       " ")))
              (press (lambda (label)
                       ;; A push button draws its label in its image.
                       (let ((button (next-button (point-min))))
                         (while (and button
                                     (not (string-search label (button-label button)))
                                     (not (equal label (get-text-property (button-start button)
                                                                          'lispm-ui-label))))
                           (setq button (next-button (button-end button))))
                         (should button)
                         (button-activate button)))))
          (dolist (label '("Start As" "Desktop" "Focus Mode" "Login" "Open LispM when you log in"
                           "Startup Items" "Browser" "ollama" "ollama serve" "Add…" "Remove…" "Open…"))
            (should (string-search label text)))
          (should (equal (lispm-desktop-platinum-title-text) "General"))
          ;; What LispM starts as, saved for the next start.
          (funcall press "Focus Mode")
          (should (eq lispm-desktop-start-as 'terminal))
          (funcall press "Open LispM when you log in")
          (should (equal login '(t)))
          ;; The program's check box turns it on.
          (funcall press "ollama")
          (should (equal lispm-desktop-startup-items '((:app browser) (:program "ollama serve"))))
          ;; Add… and Remove… pop up menus.
          (setq choice "Program, Run in the Background…"
                answers '("make serve" "~/site/" "Site"))
          (funcall press "Add…")
          (should (equal (car (last lispm-desktop-startup-items))
                         '(:program "make serve" :directory "~/site/" :name "Site")))
          (setq answers '("make serve" "~/" "Site"))
          (should-error (funcall press "Add…") :type 'user-error)
          (setq choice "Browser")
          (funcall press "Remove…")
          (should (equal (mapcar #'lispm-desktop-startup-item-name lispm-desktop-startup-items)
                         '("ollama" "Site")))
          (should (= (length saved) 4)))))))

(provide 'lispm-desktop-test-proxy-and-startup)
;;; lispm-desktop-test-proxy-and-startup.el ends here
