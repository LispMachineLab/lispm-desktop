;;; lispm-desktop-test-ui-migration.el --- UI migration tests  -*- lexical-binding: t; -*-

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

;;;; Moving to LispM UI

(ert-deftest lispm-desktop-test-rename-script ()
  "The script renaming the desktop's names as they move to LispM UI renames
a whole symbol wherever written, or every symbol starting with a prefix,
never a longer name a renamed one starts."
  (load (expand-file-name "scripts/lispm-ui-rename.el" lispm-desktop-directory) nil t)
  (with-temp-buffer
    ;; Names no move renames, so that the table never renames them here.
    (insert "(lispm-desktop-sample-read) (lispm-desktop-sample-role ?a)\n"
            ";; `lispm-desktop-sample-read' reads \"lispm-desktop-example\".\n"
            "(lispm-desktop-example-width x-lispm-desktop-example lispm-desktop-example)\n")
    (should (= (lispm-desktop-rename-buffer '((:prefix "lispm-desktop-sample-" . "lispm-ui-sample-")
                                              ("lispm-desktop-example" . "lispm-ui-example")))
               5))
    (should (equal (buffer-string)
                   (concat "(lispm-ui-sample-read) (lispm-ui-sample-role ?a)\n"
                           ";; `lispm-ui-sample-read' reads \"lispm-ui-example\".\n"
                           "(lispm-desktop-example-width x-lispm-desktop-example lispm-ui-example)\n"))))
  ;; A file renamed keeps its code indented as Emacs Lisp indents it, and
  ;; what was lined up otherwise as it was.
  (let ((file (make-temp-file "lispm-desktop-rename" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "(setq x (lispm-desktop-sample-blend a\n"
                    "                                    b)\n"
                    "      y (lispm-desktop-sample-blend c\n"
                    "              d))\n"))
          (should (= (lispm-desktop-rename-files
                      (list file) '((:prefix "lispm-desktop-sample-" . "lispm-ui-sample-")))
                     2))
          (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                         (concat "(setq x (lispm-ui-sample-blend a\n"
                                 "                               b)\n"
                                 "      y (lispm-ui-sample-blend c\n"
                                 "              d))\n"))))
      (delete-file file)))
  ;; The table reads, and has been applied: none of its old names is left,
  ;; but in the aliases of them.
  (let ((renames (lispm-desktop-rename-read)))
    (should (listp renames))
    (should (lispm-desktop-rename-kept-p "lisp/lispm-desktop-ui-compat.el"))
    (dolist (file (seq-remove #'lispm-desktop-rename-kept-p
                              (append (lispm-desktop-test--source-files)
                                      (lispm-desktop-test--source-files "test"))))
      (with-temp-buffer
        (insert-file-contents file)
        (should-not (and (> (lispm-desktop-rename-buffer renames) 0) file))))))

(ert-deftest lispm-desktop-test-stubs-no-alias ()
  "No test stubs a LispM function by a name that is an alias of another:
code calling the name it stands for would miss the stub.  A name that
moved to LispM UI is stubbed by its new name."
  ;; Check this suite's entry point and every topic it loads.
  (dolist (file (lispm-desktop-test--source-files "test" "\\`lispm-desktop-test\\(?:-.*\\)?\\.el\\'"))
    (with-temp-buffer
      (insert-file-contents file)
      (while (re-search-forward "(symbol-function '\\(lispm-[^ )]+\\))" nil t)
        (let ((symbol (intern-soft (match-string 1))))
          (should-not (and symbol (fboundp symbol) (symbolp (symbol-function symbol))
                           (format "%s:%d stubs the alias %s" file
                                   (line-number-at-pos) symbol))))))))

(ert-deftest lispm-desktop-test-early-files-need-no-ui ()
  "The files that load before anything else, and that install what the
desktop needs, LispM UI included, require none of it."
  (dolist (name '("core" "i18n" "deps" "proxy" "store-installer" "catalog" "markdown" "early"))
    (let* ((pattern (format "\\`lispm-desktop-%s\\(?:-.*\\)?\\.el\\'" name))
           (files (lispm-desktop-test--source-files "lisp" pattern)))
      (should (member (expand-file-name (format "lisp/lispm-desktop-%s.el" name)
                                        lispm-desktop-directory)
                      files))
      (dolist (file files)
        (with-temp-buffer
          (insert-file-contents file)
          (should-not (and (re-search-forward "(require 'lispm-ui" nil t) file)))))))

(ert-deftest lispm-desktop-test-look-methods-match-generics ()
  "A look's method dispatches on the look variable of its generic's own:
a generic of LispM UI's on `lispm-ui-look', one of the desktop's on
`lispm-desktop-look', else the two orders of dispatch would mix.  No
alias of a generic has a generic of its own."
  (dolist (file (lispm-desktop-test--source-files))
    (with-temp-buffer
      (insert-file-contents file)
      (while (re-search-forward "(cl-defmethod \\(lispm-\\(ui\\|desktop\\)-[^ \n]+\\)" nil t)
        (let ((generic (match-string 1))
              (owner (match-string 2))
              (end (save-excursion (goto-char (match-beginning 0)) (forward-sexp) (point))))
          (when (re-search-forward "&context (\\(lispm-\\(ui\\|desktop\\)\\)-look" end t)
            (should (equal (list generic (match-string 2)) (list generic owner))))))))
  (mapatoms (lambda (symbol)
              (when (and (string-prefix-p "lispm-" (symbol-name symbol))
                         (get symbol 'cl--generic)
                         (symbolp (symbol-function symbol)))
                (should-not (list symbol 'is-an-alias-with-a-generic))))))

(ert-deftest lispm-desktop-test-palette-from-lispm-ui ()
  "The chrome is drawn in LispM UI's palette, derived from the theme with
the colours it names outright, the chrome's faces and fonts set in it
before LispM UI draws its forms again, measured in them.  LispM UI draws
in the look chosen, which is the desktop's own variable.  The names the
desktop knew what moved by are aliases of LispM UI's."
  (should (memq #'lispm-desktop-platinum-named-colors lispm-ui-palette-functions))
  (let ((lispm-desktop-platinum-colors '(:chrome "#DDDDDD")))
    (should (equal (lispm-desktop-platinum-named-colors) '(:chrome "#DDDDDD"))))
  (should (memq #'lispm-ui-form-redraw-all
                (memq #'lispm-desktop-platinum-apply-faces lispm-ui-palette-changed-hook)))
  (should (eq (indirect-variable 'lispm-ui-look) 'lispm-desktop-look))
  (let ((lispm-desktop-look 'win3))
    (should (eq lispm-ui-look 'win3)))
  (with-temp-buffer
    (insert-file-contents (expand-file-name "lisp/lispm-desktop-ui-compat.el" lispm-desktop-directory))
    (let ((aliases 0))
      (condition-case nil
          (while t
            (pcase (read (current-buffer))
              (`(defvaralias ',old ',new)
               (should (eq (indirect-variable old) (indirect-variable new)))
               (should (boundp new))
               (cl-incf aliases))
              (`(defalias ',old #',new)
               (should (eq (indirect-function old) (indirect-function new)))
               (should (fboundp new))
               (cl-incf aliases))
              (`(pcase-dolist (,_ ',faces) . ,_)
               (pcase-dolist (`(,old . ,new) faces)
                 (should (eq (get old 'face-alias) new))
                 (should (facep new))
                 (cl-incf aliases)))))
        (end-of-file))
      (should (> aliases 20)))))

(provide 'lispm-desktop-test-ui-migration)
;;; lispm-desktop-test-ui-migration.el ends here
