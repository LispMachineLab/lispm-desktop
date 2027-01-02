;;; lispm-desktop-visual-profile.el --- Private graphical test profile  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Copied only into the temporary HOME created by the visual test launcher.

;;; Code:

(unless (getenv "LISPM_VISUAL_RUN")
  (error "Use make test-visual to create a disposable profile"))

(setq package-enable-at-startup nil
      native-comp-enable-subr-trampolines nil
      inhibit-startup-screen t
      initial-frame-alist
      `((no-accept-focus . t) (no-focus-on-map . t)
        (undecorated . t) (z-group . below)
        (width . ,(string-to-number (getenv "LISPM_VISUAL_COLS")))
        (height . ,(string-to-number (getenv "LISPM_VISUAL_ROWS")))
        (menu-bar-lines . 0) (tool-bar-lines . 0)
        (internal-border-width . 0) (vertical-scroll-bars . nil)))

;; The launcher can time out while a background Cocoa instance still
;; waits for input.  Stop this disposable process as well.
(run-at-time 140 nil #'kill-emacs 2)

(provide 'lispm-desktop-visual-profile)
;;; lispm-desktop-visual-profile.el ends here
