;;; lispm-desktop-settings-sandbox.el --- Sandbox for Settings  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-settings.el.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-core)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-settings-models "settings/lispm-desktop-settings-models")
(require 'lispm-desktop-settings-preferences "settings/lispm-desktop-settings-preferences")

(declare-function lispm-desktop-settings--truncate "settings/lispm-desktop-settings-updates" (text width))
(defvar lispm-sandbox-level)
(defvar lispm-sandbox-levels)
(defvar lispm-sandbox-allowed-domains)
(defvar lispm-sandbox-srt-program)
(defvar lispm-sandbox-srt-version)
(defvar lispm-sandbox-custom)
(defvar lispm-security-guard)
(defvar lispm-security-toxic-flows)
(declare-function lispm-sandbox-set-level "lispm-sandbox" (level &optional save))
(declare-function lispm-sandbox-level-name "lispm-sandbox" (level))
(declare-function lispm-sandbox-level-description "lispm-sandbox" (&optional level))
(declare-function lispm-sandbox-rules "lispm-sandbox" (&optional level))
(declare-function lispm-sandbox-settings "lispm-sandbox" (&optional level extra))
(declare-function lispm-sandbox-customize "lispm-sandbox" (&optional from))
(declare-function lispm-sandbox-srt-status "lispm-sandbox" ())
(declare-function lispm-sandbox-install "lispm-sandbox" ())
(declare-function lispm-security-guard-active-p "lispm-security-guard" ())
(declare-function lispm-desktop-lispm-security "lispm-desktop-lispm" ())
(declare-function lispm-security "lispm-security" ())
(declare-function lispm-auth-app-requires-password-p "lispm-auth" (app))
(declare-function lispm-auth-set-app-requires-password "lispm-auth" (app required))
(declare-function lispm-auth-locked-p "lispm-auth" ())
(declare-function lispm-auth-store-exists-p "lispm-auth" ())
(declare-function lispm-auth-change-password "lispm-auth" (&optional new-password))
(declare-function lispm-auth-lock "lispm-auth" ())
(declare-function lispm-auth-set-auto-lock "lispm-auth" (minutes))
(declare-function lispm-auth-reset-store "lispm-auth" (&optional confirm))
(declare-function lispm-desktop-auth-change-password "lispm-desktop-auth" ())
(declare-function lispm-desktop-auth-lock "lispm-desktop-auth" ())
(declare-function lispm-desktop-auth-reset-store "lispm-desktop-auth" ())
(declare-function lispm-desktop-auth-status "lispm-desktop-auth" ())

(defun lispm-desktop-settings--sandbox-level (level)
  "Run agents' shell commands and MCP servers at sandbox LEVEL, now and at
every later start."
  (lispm-sandbox-set-level level t))

(defun lispm-desktop-settings--sandbox-domain-p (domain)
  "Return non-nil when srt can let commands reach DOMAIN: a name such as
example.com, *.example.com for its subdomains, or example.com:443."
  (or (equal domain "localhost")
      (string-match-p "\\`\\(?:\\*\\.\\)?[[:alnum:]-]+\\(?:\\.[[:alnum:]-]+\\)+\\(?::[0-9]+\\)?\\'"
                      domain)))

(defun lispm-desktop-settings--sandbox-read-domains (prompt domains &optional deny)
  "Ask with PROMPT for domains, separated by commas, DOMAINS first; return
them.  Those srt cannot allow are refused, or deny when DENY: it may
deny every domain, *."
  (let* ((domains (split-string (read-string prompt (string-join domains ", ")) "[, ]+" t))
         (wrong (seq-remove (lambda (domain)
                              (or (lispm-desktop-settings--sandbox-domain-p domain)
                                  (and deny (equal domain "*"))))
                            domains)))
    (when wrong
      (user-error (if deny
                      (lispm-desktop-tr "srt cannot deny %s: write a domain as example.com, *.example.com or example.com:443")
                    (lispm-desktop-tr "srt cannot allow %s: write a domain as example.com, *.example.com or example.com:443"))
                  (string-join wrong ", ")))
    domains))

(defun lispm-desktop-settings--sandbox-domains ()
  "Ask for the domains sandboxed commands may reach at Low and Middle, and
keep them."
  (lispm-desktop-settings--save
   'lispm-sandbox-allowed-domains
   (lispm-desktop-settings--sandbox-read-domains
    (lispm-desktop-tr "Domains sandboxed commands may reach (separated by commas): ")
    lispm-sandbox-allowed-domains)))

(defun lispm-desktop-settings--sandbox-custom-p ()
  "Return non-nil when LispM Agent has the sandbox level Custom, of rules
of the user's own: LispM Agent 0.4.0 or later."
  (and (assq 'custom lispm-sandbox-levels) (fboundp 'lispm-sandbox-rules)))

(defun lispm-desktop-settings--sandbox-description (level)
  "Return what LEVEL allows, as a sentence; Custom's is said from its rules."
  (let ((description (if (fboundp 'lispm-sandbox-level-description)
                         (lispm-sandbox-level-description level)
                       (alist-get level lispm-sandbox-levels))))
    (lispm-desktop-tr "%s." (concat (upcase (substring description 0 1)) (substring description 1)))))

(defconst lispm-desktop-settings--sandbox-lists
  `((:deny-read ,(lispm-desktop-tr-noop "Not readable") file
                ,(lispm-desktop-tr-noop "Change the files and directories commands may not read"))
    (:allow-read ,(lispm-desktop-tr-noop "Readable after all") file
                 ,(lispm-desktop-tr-noop "Change the places inside those that commands may read after all"))
    (:allow-write ,(lispm-desktop-tr-noop "Writable") file
                  ,(lispm-desktop-tr-noop "Change where commands may write, and nowhere else"))
    (:deny-write ,(lispm-desktop-tr-noop "Not writable") file
                 ,(lispm-desktop-tr-noop "Change the places inside those that commands may not write"))
    (:allowed-domains ,(lispm-desktop-tr-noop "Reachable domains") allow
                      ,(lispm-desktop-tr-noop "Change the domains commands may reach, and no others"))
    (:denied-domains ,(lispm-desktop-tr-noop "Refused domains") deny
                     ,(lispm-desktop-tr-noop "Change the domains refused even when allowed"))
    (:unix-sockets ,(lispm-desktop-tr-noop "Unix sockets") file
                   ,(lispm-desktop-tr-noop "Change the Unix sockets commands may connect to")))
  "The Custom level's rules that are lists, as the Sandbox panel shows them:
\(KEY LABEL KIND HELP), LABEL and HELP in English, translated where shown.
KIND is `file' for file names, `allow' or `deny' for domains to allow or
deny.  See `lispm-sandbox-custom'.")

(defconst lispm-desktop-settings--sandbox-switches
  `((:local-binding ,(lispm-desktop-tr-noop "Serve on local ports, and reach this computer's") nil)
    (:pty ,(lispm-desktop-tr-noop "Use pseudo-terminals") darwin)
    (:apple-events ,(lispm-desktop-tr-noop "Send Apple Events and open applications") darwin))
  "The Custom level's rules that are on or off, as the Sandbox panel shows
them: (KEY LABEL SYSTEM), LABEL in English, translated where shown.
SYSTEM, when given, is the only `system-type' the rule means something
on.  See `lispm-sandbox-custom'.")

(defun lispm-desktop-settings--sandbox-rule (key value)
  "Set the Custom level's rule KEY to VALUE, now and for later starts.
The other rules are kept: Middle's while there were none of the user's."
  (let ((rules (copy-tree (lispm-sandbox-rules 'custom))))
    (lispm-desktop-settings--save 'lispm-sandbox-custom (plist-put rules key value))))

(defun lispm-desktop-settings--sandbox-change-list (key)
  "Ask for the entries of the Custom level's rule KEY, a list, and keep
them.  File names are separated by commas, domains by commas or spaces."
  (pcase-let* ((`(,label ,kind . ,_) (alist-get key lispm-desktop-settings--sandbox-lists))
               (entries (plist-get (lispm-sandbox-rules 'custom) key))
               (prompt (lispm-desktop-tr "%s (separated by commas): " (lispm-desktop-tr label))))
    (lispm-desktop-settings--sandbox-rule
     key (if (eq kind 'file)
             (split-string (read-string prompt (string-join entries ", ")) "," t "[ \t\n]+")
           (lispm-desktop-settings--sandbox-read-domains prompt entries (eq kind 'deny))))))

(defun lispm-desktop-settings--sandbox-start-from (level)
  "Make the Custom level's rules those of LEVEL, now and for later starts.
Rules of the user's own are replaced only once the user says so."
  (when (or (null lispm-sandbox-custom)
            (eq t (lispm-ui-alert
                   'caution (lispm-desktop-tr "Replace your Custom rules with %s's?"
                                              (lispm-sandbox-level-name level))
                   `((,(lispm-desktop-tr "Cancel") cancel cancel) (,(lispm-desktop-tr "Replace") t default))
                   (lispm-desktop-tr "The rules you set are lost."))))
    (lispm-desktop-settings--save 'lispm-sandbox-custom (copy-tree (lispm-sandbox-rules level)))))

(defun lispm-desktop-settings--sandbox-entries (entries width)
  "Return ENTRIES, strings, as a list in WIDTH characters at most: the first
few, and how many more there are."
  (if (null entries)
      (lispm-desktop-tr "none")
    (let ((more (lambda (shown)
                  (if (< shown (length entries))
                      (lispm-desktop-tr "%s and %d more" (string-join (seq-take entries shown) ", ")
                                        (- (length entries) shown))
                    (string-join (seq-take entries shown) ", ")))))
      (or (seq-some (lambda (shown)
                      (let ((text (funcall more shown)))
                        (and (<= (length text) width) text)))
                    (number-sequence (length entries) 1 -1))
          (lispm-desktop-settings--truncate (funcall more 1) width)))))

(defun lispm-desktop-settings--sandbox-custom ()
  "Insert the Custom level's rules, each with what changes it: a Change…
button for each list, a check box for each switch."
  (let ((rules (lispm-sandbox-rules 'custom)))
    (lispm-desktop-settings--heading (lispm-desktop-tr "Custom Rules"))
    (insert (lispm-desktop-settings--indent) (propertize (lispm-desktop-tr "Start from: ") 'face 'shadow))
    (dolist (level '(low middle high))
      (let ((name (lispm-sandbox-level-name level)))
        (lispm-desktop-settings--button name (lambda () (lispm-desktop-settings--sandbox-start-from level))
                                        (lispm-desktop-tr "Make the Custom rules %s's" name))
        (insert " ")))
    (insert "\n\n")
    (pcase-dolist (`(,key ,label ,_ ,help) lispm-desktop-settings--sandbox-lists)
      (let ((label (lispm-desktop-tr "%s: " (lispm-desktop-tr label))))
        (insert (lispm-desktop-settings--indent))
        (lispm-desktop-settings--button (lispm-desktop-tr "Change…")
                                        (lambda () (lispm-desktop-settings--sandbox-change-list key))
                                        (lispm-desktop-tr help))
        (insert "  " label
                (propertize (lispm-desktop-settings--sandbox-entries
                             ;; Relative file names are the project's.
                             (mapcar (lambda (entry) (if (equal entry ".") (lispm-desktop-tr "the project") entry))
                                     (plist-get rules key))
                             (max 12 (- 52 (length label))))
                            'face 'shadow)
                "\n")))
    (insert "\n")
    (pcase-dolist (`(,key ,label ,system) lispm-desktop-settings--sandbox-switches)
      (when (or (null system) (eq system system-type))
        (lispm-desktop-settings--check-box
         (lispm-desktop-tr label) (plist-get rules key)
         (lambda () (lispm-desktop-settings--sandbox-rule key (not (plist-get (lispm-sandbox-rules 'custom) key)))))
        (when (eq key :apple-events)
          (lispm-desktop-settings--paragraph
           (lispm-desktop-tr "Caution: the applications they open run outside the sandbox.")
           (lispm-desktop-settings--under-label 'check-box)))))
    (insert "\n")
    (when-let* ((wrong (condition-case error
                           (progn (lispm-sandbox-settings 'custom) nil)
                         (error (error-message-string error)))))
      (lispm-desktop-settings--paragraph (concat wrong "."))
      (insert "\n"))
    (lispm-desktop-settings--paragraph
     (lispm-desktop-tr "Whatever the rules, commands write their temporary directory, and never where Emacs and LispM keep their files."))
    (when (fboundp 'lispm-sandbox-customize)
      (insert (lispm-desktop-settings--indent))
      (lispm-desktop-settings--button (lispm-desktop-tr "Customize…") #'lispm-sandbox-customize
                                      (lispm-desktop-tr "Edit the Custom rules in Customize"))
      (insert "\n"))))

(defun lispm-desktop-settings--sandbox-srt (status)
  "Return what the Sandbox panel says of srt, the program confining
commands, given its STATUS (see `lispm-sandbox-srt-status'): sentences."
  (cons (pcase status
          ('ready (if lispm-sandbox-srt-program
                      (lispm-desktop-tr "srt, Anthropic's sandbox runtime, runs from %s."
                                        (abbreviate-file-name lispm-sandbox-srt-program))
                    (lispm-desktop-tr "srt %s, Anthropic's sandbox runtime, is installed." lispm-sandbox-srt-version)))
          ('installing (lispm-desktop-tr "Installing srt %s, Anthropic's sandbox runtime, with npm…"
                                         lispm-sandbox-srt-version))
          (`(failed . ,why) (lispm-desktop-tr "Sandbox unavailable: %s."
                                              (lispm-desktop-settings--truncate
                                               (string-trim why "[ \t\n]+" "[ \t\n.]+") 240)))
          (_ (lispm-desktop-tr "Any level but None installs srt, Anthropic's sandbox runtime, with npm first.")))
        (unless (or (eq status 'ready) (eq lispm-sandbox-level 'none))
          (list (lispm-desktop-tr "Until it runs, agents' commands fail rather than run unconfined.")))))

(defun lispm-desktop-settings--sandbox-guard-p ()
  "Return non-nil when Security's runtime tool-call guard is installed.
Load `lispm-security-guard' on demand so the Sandbox panel shows its
controls before Security has been opened."
  (and (or (featurep 'lispm-security-guard)
           (and (locate-library "lispm-security-guard")
                (require 'lispm-security-guard nil t)))
       (boundp 'lispm-security-guard)))

(defun lispm-desktop-settings--sandbox-guard-active-p ()
  "Return non-nil when Security's runtime tool-call guard is active now."
  (if (fboundp 'lispm-security-guard-active-p)
      (lispm-security-guard-active-p)
    (and (bound-and-true-p lispm-security-guard) t)))

(defun lispm-desktop-settings--sandbox-toggle-guard ()
  "Toggle Security's runtime tool-call guard for the current sandbox level."
  (let ((active (lispm-desktop-settings--sandbox-guard-active-p)))
    (lispm-desktop-settings--save
     'lispm-security-guard
     (cond
      ((not (fboundp 'lispm-security-guard-active-p))
       (not active))
      ((eq lispm-sandbox-level 'none)
       (if active 'sandbox t))
      (t
       (if active nil 'sandbox))))))

(defun lispm-desktop-settings--sandbox-toggle-toxic-flows ()
  "Toggle Security's outbound toxic-flow check and save the choice."
  (lispm-desktop-settings--save
   'lispm-security-toxic-flows
   (not (bound-and-true-p lispm-security-toxic-flows))))

(defun lispm-desktop-settings--sandbox-guard ()
  "Insert Security's runtime tool-call guard controls under Sandbox Level."
  (when (lispm-desktop-settings--sandbox-guard-p)
    (let ((active (lispm-desktop-settings--sandbox-guard-active-p)))
      (lispm-desktop-settings--heading (lispm-desktop-tr "Tool Call Guard"))
      (lispm-desktop-settings--paragraph
       (lispm-desktop-tr "Off while Sandbox Level is None unless turned on below; at Low, Middle, High and Custom, Security checks tool calls before they run:"))
      (lispm-desktop-settings--check-box
       (lispm-desktop-tr "Check MCP server tool pins and changes")
       active
       #'lispm-desktop-settings--sandbox-toggle-guard)
      (lispm-desktop-settings--sub-check-box
       (lispm-desktop-tr "Ask before outbound calls after reading untrusted and private data")
       (and active (bound-and-true-p lispm-security-toxic-flows))
       #'lispm-desktop-settings--sandbox-toggle-toxic-flows
       (not active)))))

(defun lispm-desktop-settings--sandbox ()
  "Insert the Sandbox panel: how strictly agents' shell commands and MCP
servers are confined, whether srt is there to confine them, Security's
tool-call guard when installed, the rules of the level Custom while it
is chosen, and the domains they may reach.
LispM Agent's lispm-sandbox.el does the rest."
  (lispm-desktop-settings--heading (lispm-desktop-tr "Sandbox Level"))
  (lispm-desktop-settings--paragraph (lispm-desktop-tr "How far agents' shell commands and MCP servers are confined:"))
  (pcase-dolist (`(,level . ,_) lispm-sandbox-levels)
    (lispm-desktop-settings--radio (lispm-sandbox-level-name level) (eq lispm-sandbox-level level)
                                   (lambda () (lispm-desktop-settings--sandbox-level level)))
    (lispm-desktop-settings--paragraph (lispm-desktop-settings--sandbox-description level)
                                       (lispm-desktop-settings--under-label 'radio)))
  (insert "\n")
  (when (fboundp 'lispm-sandbox-srt-status)
    (let ((status (lispm-sandbox-srt-status)))
      (mapc #'lispm-desktop-settings--paragraph (lispm-desktop-settings--sandbox-srt status))
      (when (and (eq (car-safe status) 'failed) (not lispm-sandbox-srt-program))
        (insert (lispm-desktop-settings--indent))
        (lispm-desktop-settings--button (lispm-desktop-tr "Try Again") #'lispm-sandbox-install
                                        (lispm-desktop-tr "Install srt again"))
        (insert "\n"))
      (insert "\n")))
  (lispm-desktop-settings--paragraph
   (lispm-desktop-tr "Running commands take a new level's network rules at once, its file rules when they start again."))
  (lispm-desktop-settings--sandbox-guard)
  (when (and (eq lispm-sandbox-level 'custom) (lispm-desktop-settings--sandbox-custom-p))
    (lispm-desktop-settings--sandbox-custom))
  (lispm-desktop-settings--heading (lispm-desktop-tr "Allowed Domains"))
  (lispm-desktop-settings--note
   (if lispm-sandbox-allowed-domains
       (lispm-desktop-settings--truncate (string-join lispm-sandbox-allowed-domains ", ") 58)
     (lispm-desktop-tr "None.")))
  (insert (lispm-desktop-settings--indent))
  (lispm-desktop-settings--button (lispm-desktop-tr "Change…") #'lispm-desktop-settings--sandbox-domains
                                  (lispm-desktop-tr "Change the domains sandboxed commands may reach"))
  (insert "\n\n")
  (lispm-desktop-settings--paragraph
   (lispm-desktop-tr "Low reaches them besides package registries and code hosts, Middle them alone; High reaches no network.")))

(defun lispm-desktop-settings--security-password ()
  "Ask for a new password in the minibuffer, and change LispM's to it.
The password it has now is asked for first when the store is locked, so
that a password given wrongly changes nothing."
  (lispm-desktop-auth-change-password))

(defun lispm-desktop-settings--security-lock ()
  "Lock the store now, forgetting the keys until the password is given again."
  (lispm-desktop-auth-lock))

(defun lispm-desktop-settings--security-reset ()
  "Reset LispM's encrypted secret store after double confirmation."
  (lispm-desktop-auth-reset-store))

(defun lispm-desktop-settings--security-timeout-set (minutes)
  "Set and persist MINUTES as the Auth store's idle timeout."
  (unless (fboundp 'lispm-auth-set-auto-lock)
    (user-error "%s" (lispm-desktop-tr "A newer LispM Auth client is required to change the timeout")))
  (lispm-auth-set-auto-lock minutes)
  (lispm-desktop-settings--save 'lispm-auth-auto-lock minutes))

(defun lispm-desktop-settings--security-timeout-items ()
  "Return the menu items choosing the Auth store's idle timeout."
  (let ((current (and (boundp 'lispm-auth-auto-lock) lispm-auth-auto-lock)))
    (mapcar (pcase-lambda (`(,label . ,minutes))
              (list :label label
                    :checked (equal current minutes)
                    :action (lambda ()
                              (lispm-desktop-settings--security-timeout-set minutes))))
            (list (cons (lispm-desktop-tr "5 minutes") 5)
                  (cons (lispm-desktop-tr "15 minutes") 15)
                  (cons (lispm-desktop-tr "30 minutes") 30)
                  (cons (lispm-desktop-tr "1 hour") 60)
                  (cons (lispm-desktop-tr "4 hours") 240)
                  (cons (lispm-desktop-tr "24 hours") 1440)
                  (cons (lispm-desktop-tr "Never") nil)))))

(defun lispm-desktop-settings--security-timeout ()
  "Pop up the idle lock timeouts under the button pressed, and save the one chosen."
  (lispm-desktop-settings--popup-under-button
   (lispm-desktop-settings--security-timeout-items)))

(defun lispm-desktop-settings--security-p ()
  "Return non-nil when LispM Auth says how its password stands."
  (and (or (fboundp 'lispm-auth-store-exists-p)
           (and (fboundp 'lispm-desktop-auth-available-p)
                (lispm-desktop-auth-available-p)))
       (fboundp 'lispm-auth-store-exists-p)
       (fboundp 'lispm-auth-locked-p)
       (fboundp 'lispm-auth-change-password)
       (fboundp 'lispm-auth-lock)
       (fboundp 'lispm-auth-app-requires-password-p)
       (fboundp 'lispm-auth-set-app-requires-password)))

(defun lispm-desktop-settings--security ()
  "Insert the Security panel: LispM's password, and who asks for it."
  (let ((store (lispm-auth-store-exists-p))
        (locked (lispm-auth-locked-p)))
    (lispm-desktop-settings--heading (lispm-desktop-tr "Password"))
    (lispm-desktop-settings--paragraph (lispm-desktop-auth-status))
    (insert (lispm-desktop-settings--indent))
    (lispm-desktop-settings--button
     (if store (lispm-desktop-tr "Change Password…") (lispm-desktop-tr "Set Password…"))
     #'lispm-desktop-settings--security-password
     (lispm-desktop-tr "Change the password that opens LispM's keys"))
    (when (and store (not locked))
      (insert " ")
      (lispm-desktop-settings--button
       (lispm-desktop-tr "Lock Now") #'lispm-desktop-settings--security-lock
       (lispm-desktop-tr "Forget the keys until the password is given again")))
    (when (and store (fboundp 'lispm-auth-reset-store))
      (insert " ")
      (lispm-desktop-settings--button
       (lispm-desktop-tr "Reset Store…") #'lispm-desktop-settings--security-reset
       (lispm-desktop-tr "Delete the encrypted secret store so a new password can be set")))
    (insert "\n")
    (lispm-desktop-settings--paragraph
     (lispm-desktop-tr "LispM's keys are kept encrypted, and the password unlocks them."))
    (lispm-desktop-settings--paragraph
     (lispm-desktop-tr "Lock Now forgets this Emacs process's key; it cannot revoke secrets already given to applications."))
    (lispm-desktop-settings--paragraph
     (lispm-desktop-tr "A forgotten password cannot be recovered: the keys it kept would be entered again."))
    (when (boundp 'lispm-auth-auto-lock)
      (lispm-desktop-settings--paragraph
       (if lispm-auth-auto-lock
           (lispm-desktop-tr "Lock after %s minutes of inactivity." lispm-auth-auto-lock)
         (lispm-desktop-tr "Automatic locking is disabled.")))
      (insert (lispm-desktop-settings--indent))
      (lispm-desktop-settings--button (lispm-desktop-tr "Change Timeout…")
                                      #'lispm-desktop-settings--security-timeout
                                      (lispm-desktop-tr "Change the idle lock timeout"))
      (insert "\n"))
    (lispm-desktop-settings--heading (lispm-desktop-tr "Applications"))
    (lispm-desktop-settings--check-box
     (lispm-desktop-tr "Ask for the password when the Desktop starts")
     (lispm-auth-app-requires-password-p 'desktop)
     (lambda () (lispm-auth-set-app-requires-password
                 'desktop (not (lispm-auth-app-requires-password-p 'desktop)))))
    (lispm-desktop-settings--paragraph
     (lispm-desktop-tr "LispM, its agents and the editor always ask for the password. A game that uses no key never does.")
     (lispm-desktop-settings--under-label 'check-box))
    (when (or (fboundp 'lispm-desktop-lispm-security)
              (fboundp 'lispm-security)
              (locate-library "lispm-security"))
      (lispm-desktop-settings--heading (lispm-desktop-tr "Security"))
      (insert (lispm-desktop-settings--indent))
      (lispm-desktop-settings--button
       (lispm-desktop-tr "Security…")
       (lambda ()
         (cond ((fboundp 'lispm-desktop-lispm-security)
                (lispm-desktop-lispm-security))
               ((or (fboundp 'lispm-security) (require 'lispm-security nil t))
                (lispm-security))))
       (lispm-desktop-tr "Security…"))
      (insert "\n"))))

(provide 'lispm-desktop-settings-sandbox)
;;; lispm-desktop-settings-sandbox.el ends here
