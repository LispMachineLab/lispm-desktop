;;; lispm-desktop-auth-test.el --- Tests of the desktop's opening LispM's secrets  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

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

;; The desktop asks LispM Auth to open the store with the applications it
;; starts, and asks nothing when it starts none that declare secrets.
;; Opening the store itself is LispM Auth's tests': here only what the
;; desktop hands it is checked.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-desktop-deps)
(require 'lispm-desktop-auth)

(defconst lispm-desktop-auth-test--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "The test's directory, for reading the desktop's sources.")

(defun lispm-desktop-auth-test--skip-unless-lispm-auth ()
  "Skip unless LispM Auth is on `load-path', without loading it.
Loading it here would change what the panels of other tests show."
  (unless (locate-library "lispm-auth")
    (ert-skip "lispm-auth is not here")))

;; Preserve the order in which helpers, macros and tests are defined.
(dolist (file '("auth/lispm-desktop-auth-test-startup.el"
                "auth/lispm-desktop-auth-test-dialog-and-service.el"
                "auth/lispm-desktop-auth-test-locking-and-focus.el"))
  (load (expand-file-name file lispm-desktop-auth-test--directory) nil t t))

(provide 'lispm-desktop-auth-test)
;;; lispm-desktop-auth-test.el ends here
