;;; lispm-desktop-request-context-test.el --- Request source tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; The request's source controls its scenario, independently of later UI input.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-desktop-lispm)

(defvar lispm-bar-asked nil)
(defvar lispm-desktop-genera--listener-ai-active nil)

(ert-deftest lispm-desktop-request-context-test-listener-origin-survives-later-ask ()
  "A queued Listener request keeps its origin after another Bar submission."
  (let ((lispm-bar-asked '("B" . "entry-b"))
        (lispm-bar-entrypoint 'bar))
    (cl-letf (((symbol-function 'lispm-request-source)
               (lambda (_agent) 'genera-listener)))
      (should (string-prefix-p
               "Active surface: Dynamic Lisp Listener 1"
               (lispm-desktop-lispm--active-surface 'agent t nil nil))))))

(ert-deftest lispm-desktop-request-context-test-bar-origin-survives-look-change ()
  "A queued Bar request stays a Bar request after the Listener becomes active."
  (let ((lispm-bar-asked '("B" . "entry-b"))
        (lispm-bar-entrypoint 'genera-listener)
        (lispm-desktop-genera--listener-ai-active t))
    (cl-letf (((symbol-function 'lispm-request-source) (lambda (_agent) 'bar)))
      (should (string-prefix-p
               "Active surface: LispM Bar"
               (lispm-desktop-lispm--active-surface 'agent t t nil))))))

(ert-deftest lispm-desktop-request-context-test-unspecified-source-does-not-use-global-bar ()
  "A new Agent's unspecified origin cannot inherit mutable Bar state."
  (let ((lispm-bar-asked '("B" . "entry-b"))
        (lispm-bar-entrypoint 'genera-listener))
    (cl-letf (((symbol-function 'lispm-request-source) #'ignore)
              ((symbol-function 'lispm-agent-view) #'ignore)
              ((symbol-function 'lispm-bar-open-p) #'always))
      (should (string-prefix-p
               "Active surface: LispM Agent chat / session buffer"
               (lispm-desktop-lispm--active-surface 'agent t t nil))))))

(ert-deftest lispm-desktop-request-context-test-older-agent-uses-public-bar-state ()
  "Older Agent versions still identify the matching public Bar request."
  (let ((lispm-bar-asked '("A" . "entry-a"))
        (lispm-bar-entrypoint 'genera-listener))
    (cl-letf (((symbol-function 'lispm-request-source) nil)
              ((symbol-function 'lispm-agent-entry) (lambda (_agent) '(:id "entry-a"))))
      (should (string-prefix-p
               "Active surface: Dynamic Lisp Listener 1"
               (lispm-desktop-lispm--active-surface 'agent t t nil))))))

(provide 'lispm-desktop-request-context-test)
;;; lispm-desktop-request-context-test.el ends here
