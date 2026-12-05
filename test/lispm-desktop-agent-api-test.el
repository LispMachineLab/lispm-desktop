;;; lispm-desktop-agent-api-test.el --- Public Agent API regression tests -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Exercise the real Agent skill reader and bar state without model requests.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-skills)
(require 'lispm-bar)
(require 'lispm-desktop-characters)
(require 'lispm-desktop-genera)

(defvar lispm-bar--asked)

(ert-deftest lispm-desktop-agent-api-character-reads-public-skill-api ()
  "Read a real skill when the former private entry points are absent."
  (let* ((directory (make-temp-file "lispm-desktop-skill-api-" t))
         (file (expand-file-name "desktop-api.org" directory))
         (lispm-skill-directories (list directory))
         (lispm-write-skill-directory nil)
         (lispm-skill-sources nil)
         (lispm-skills--indexed (make-hash-table :test #'equal))
         (character (lispm-character--create :name 'desktop-api :skill "desktop-api")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "#+title: Desktop API\n#+description: Fallback description.\n\n"
                    "Read skills through the public API.\n\n"
                    "* Tools\n#+begin_src emacs-lisp :lispm load\n"
                    "(error \"Reading a skill must not execute its code\")\n"
                    "(lispm-deftool desktop_api_probe () \"Inspect the fixture.\" nil)\n"
                    "#+end_src\n"))
          (cl-letf (((symbol-function 'lispm-skills--find) nil)
                    ((symbol-function 'lispm-skills--index) nil)
                    ((symbol-function 'lispm-skills--text) nil))
            (let ((info (lispm-desktop-characters--skill-info character)))
              (should (equal (plist-get info :file) file))
              (should (equal (plist-get info :summary) "Read skills through the public API."))
              (should (equal (plist-get info :tools) '("desktop_api_probe")))
              (should-not (lispm-get-tool "desktop_api_probe")))))
      (delete-directory directory t))))

(ert-deftest lispm-desktop-agent-api-genera-reads-current-bar-state ()
  "Show the public bar request while queued and after its reply arrives."
  (let ((agent (lispm-agent--create :name 'desktop-api :id "desktop-api"))
        (lispm-bar-asked nil)
        (lispm-bar--asked nil)
        (lispm-bar-reply nil)
        (lispm-bar-evaluated nil)
        (lispm-bar-entrypoint nil)
        (lispm-bar-changed-function nil)
        (lispm-desktop-genera--listener-ai-active t))
    (cl-letf (((symbol-function 'lispm-system-agent) (lambda () agent))
              ((symbol-function 'lispm-tell)
               (lambda (target _request &rest _args)
                 (setf (lispm-agent-inbox target) '((:id "api-request"))))))
      (lispm-bar-ask "API request")
      (should (equal lispm-bar-asked '("API request" . "api-request")))
      (let ((output (lispm-desktop-genera--format-ai-output)))
        (should (string-match-p "λ API request" output))
        (should (string-match-p "queued; sent when the agent is free" output)))
      (setf (lispm-agent-inbox agent) nil)
      (setq lispm-bar-reply "Final reply")
      (should (equal (lispm-desktop-genera--format-ai-output)
                     "λ API request\n⏺ Final reply")))))

(provide 'lispm-desktop-agent-api-test)
;;; lispm-desktop-agent-api-test.el ends here
