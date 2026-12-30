;;; lispm-desktop-test-markdown.el --- Markdown tests  -*- lexical-binding: t; -*-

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

;;;; Markdown

(defun lispm-desktop-test--faces-at (text at)
  "Return the faces of TEXT at AT, a list."
  (ensure-list (get-text-property at 'face text)))

(ert-deftest lispm-desktop-test-markdown-blocks ()
  "Markdown is read into blocks: headings of both kinds, paragraphs whose
lines join, broken where a line ends in two spaces or a backslash,
lists nested and numbered from their first, quotes, fenced and indented
code, rules, and an image alone in its paragraph."
  (let ((blocks (lispm-desktop-markdown-parse
                 (concat "A lede\nthat goes on.\n\n## What it does\n\n- one\n- two\n  - nested\n\n"
                         "3. third\n4. fourth\n\n> quoted\nlazily\n\n```lisp\n(foo)\n  (bar)\n```\n\n"
                         "    indented\n\n---\n\nUnderlined\n----------\n\n![The blocks](images/a.svg)\n\n"
                         "Broken  \nhere\\\nand here."))))
    (should (equal (mapcar #'car blocks)
                   '(paragraph heading list list blockquote code code rule heading image paragraph)))
    (should (equal (nth 1 (nth 0 blocks)) "A lede that goes on."))
    (should (equal (cdr (nth 1 blocks)) '(2 "What it does")))
    (pcase-let ((`(list nil (,one ,two)) (nth 2 blocks)))
      (should (equal one '((paragraph "one"))))
      (should (equal two '((paragraph "two") (list nil (((paragraph "nested"))))))))
    (should (equal (nth 1 (nth 3 blocks)) 3))
    (should (equal (nth 4 blocks) '(blockquote ((paragraph "quoted lazily")))))
    (should (equal (nth 5 blocks) '(code "lisp" "(foo)\n  (bar)")))
    (should (equal (nth 6 blocks) '(code nil "indented")))
    (should (equal (cdr (nth 8 blocks)) '(2 "Underlined")))
    (should (equal (nth 9 blocks) '(image "The blocks" "images/a.svg")))
    (should (equal (nth 1 (nth 10 blocks)) "Broken\nhere\nand here."))
    (should (equal (lispm-desktop-markdown-images blocks) '(("The blocks" "images/a.svg"))))
    (should (equal (lispm-desktop-markdown-headings blocks) '(2 2)))
    (should-not (lispm-desktop-markdown-parse ""))
    ;; A rule of bullets is no list; a paragraph's line starting with a
    ;; number past 1 goes on the paragraph.
    (should (equal (mapcar #'car (lispm-desktop-markdown-parse "* * *\n\nIn\n1984. Then.")) '(rule paragraph)))))

(ert-deftest lispm-desktop-test-markdown-inline ()
  "A line's words take faces: strong, emphasis, both, nested, struck and
code; links carry their URL, autolinks too; escapes and entities are
what they stand for; an underscore within a word, and a delimiter with
nothing to close it, stay as written."
  (let ((text (lispm-desktop-markdown-inline
               "**bold *both* bold** *em **strong** em* ~~gone~~ `a *b*` [the site](https://example.org \"Title\") <https://x.org> snake_case_name \\*not\\* &amp; 2 * 3")))
    (should (equal text "bold both bold em strong em gone a *b* the site https://x.org snake_case_name *not* & 2 * 3"))
    (cl-flet ((faces (word) (lispm-desktop-test--faces-at text (string-search word text))))
      (should (equal (faces "bold") '(lispm-desktop-markdown-strong)))
      (should (memq 'lispm-desktop-markdown-emphasis (faces "both")))
      (should (memq 'lispm-desktop-markdown-strong (faces "both")))
      (should (equal (faces "em") '(lispm-desktop-markdown-emphasis)))
      (should (memq 'lispm-desktop-markdown-strong (faces "strong")))
      (should (equal (faces "gone") '(lispm-desktop-markdown-strike)))
      (should (equal (faces "a *b*") '(lispm-desktop-markdown-code)))
      (should (equal (faces "the site") '(lispm-desktop-markdown-link)))
      (should-not (faces "snake_case_name"))
      (should-not (faces "*not*")))
    (should (equal (lispm-desktop-markdown-links (list (list 'paragraph text)))
                   '(("the site" . "https://example.org") ("https://x.org" . "https://x.org"))))
    (should (equal (get-text-property 0 'lispm-desktop-markdown-link (lispm-desktop-markdown-inline "<me@example.org>"))
                   "mailto:me@example.org"))
    (should (equal (lispm-desktop-markdown-inline "[not a link] and [x]") "[not a link] and [x]"))))

(ert-deftest lispm-desktop-test-i18n-words-keep-properties ()
  "A line broken into pieces keeps its words' faces, a blank those of the
blank it stands for."
  (let* ((text (concat "plain " (propertize "bold" 'face 'bold) "  " (propertize "over" 'face 'italic)))
         (pieces (lispm-ui-text-words text)))
    (should (equal pieces '("plain" " bold" " over")))
    (should (eq (get-text-property 1 'face (nth 1 pieces)) 'bold))
    (should-not (get-text-property 0 'face (nth 1 pieces)))
    (should (eq (get-text-property 1 'face (nth 2 pieces)) 'italic))))

(ert-deftest lispm-desktop-test-store-picture-size ()
  "A banner of pixels is drawn at a whole multiple of its pixels, never
smaller than its size unless narrower to fit, at most three times them."
  (let ((file (make-temp-file "lispm-desktop-test-banner" nil ".svg")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"480\" height=\"160\" viewBox=\"0 0 240 80\"/>"))
          (skip-unless (lispm-ui-svg-dom file))
          (should (equal (lispm-desktop-store--picture-size file 480) '(480 . 160)))
          (should (equal (lispm-desktop-store--picture-size file 700) '(480 . 160)))
          (should (equal (lispm-desktop-store--picture-size file 900) '(720 . 240)))
          (should (equal (lispm-desktop-store--picture-size file 300) '(300 . 100))))
      (delete-file file))))

(ert-deftest lispm-desktop-test-store-introduction-page ()
  "An item's page shows its introduction, Markdown: headings, its links
where they stand, which a click opens, a list's markers, quotes' bars,
code on a band; the introduction in the language spoken where its
catalog has it; on a text terminal, the same in lines, its links for the
mouse; o opens a link from the keyboard."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--store-catalog
     "https://example.org/store"
     '((ai :kind app :name "AI" :command ignore :category classic-ai :about "ai"))
     '(("about/ai.md" . "Talk to [the doctor](https://example.org/doctor).\n\n## Keys\n\n- `RET` says it\n\n> A quote.\n\n```\n(doctor)\n```\n")
       ("about/ai.fr.md" . "Parlez au docteur.\n")))
    (let* ((rows (lispm-desktop-store--page-rows 'ai 640))
           (link (seq-find (lambda (row) (plist-get row :links)) rows)))
      (should (equal (plist-get link :text) "Talk to the doctor."))
      (pcase-let ((`((,from ,to ,url)) (plist-get link :links)))
        (should (< (plist-get link :x) from to))
        (should (equal url "https://example.org/doctor")))
      (should (seq-find (lambda (row) (and (equal (plist-get row :text) "Keys")
                                           (eq (car (last (lispm-desktop-test--faces-at (plist-get row :text) 0)))
                                               'lispm-desktop-markdown-heading-2)))
                        rows))
      (should (seq-find (lambda (row) (and (equal (plist-get row :marker) "•") (equal (plist-get row :text) "RET says it")))
                        rows))
      (should (seq-find (lambda (row) (and (plist-get row :bars) (equal (plist-get row :text) "A quote."))) rows))
      (should (seq-find (lambda (row) (and (plist-get row :code) (equal (plist-get row :text) "(doctor)"))) rows))
      (should (eq (lispm-desktop-store--category-of (cdr (assq 'ai (lispm-desktop-store-items)))) 'classic-ai))
      (should (assq 'classic-ai (lispm-desktop-store--categories)))
      (let ((lispm-desktop-language 'fr))
        (should (seq-find (lambda (row) (equal (plist-get row :text) "Parlez au docteur."))
                          (lispm-desktop-store--page-rows 'ai 640)))))
    (let ((lines (lispm-desktop-store--markdown-lines
                  (lispm-desktop-store--about (cdr (assq 'ai (lispm-desktop-store-items)))) 60 'shadow)))
      (should (member "Talk to the doctor." lines))
      (should (member "• RET says it" lines))
      (should (member "│ A quote." lines))
      (should (member "  (doctor)" lines))
      (let ((line (lispm-desktop-store--hits (car lines) '(item . ai))))
        (should (equal (get-text-property 0 'lispm-desktop-store-hit line) '(item . ai)))
        (should (equal (get-text-property (string-search "doctor" line) 'lispm-desktop-store-hit line)
                       '(link . "https://example.org/doctor")))))
    (let ((opened nil))
      (cl-letf (((symbol-function 'browse-url) (lambda (url &rest _) (push url opened))))
        (with-current-buffer (lispm-desktop-store--buffer)
          (lispm-desktop-store-show-item 'ai)
          (should (eq (key-binding (kbd "o")) 'lispm-desktop-store-open-link))
          (lispm-desktop-store-open-link)
          (should (equal opened '("https://example.org/doctor")))
          (should-error (lispm-desktop-store--open-url "javascript:alert(1)") :type 'user-error)
          (should (equal opened '("https://example.org/doctor"))))))))

(ert-deftest lispm-desktop-test-app-games-doctor-one-return ()
  "In its window, the Doctor hears what is typed at one Return, its
greeting saying so; Return with nothing typed says nothing."
  (require 'doctor)
  (with-temp-buffer
    (let ((inhibit-message t))
      (doctor-mode)
      (lispm-desktop-app-games--doctor-setup)
      (should (eq (key-binding (kbd "RET")) 'lispm-desktop-app-games-doctor-say))
      (should (string-search "press Return" (buffer-string)))
      (should-not (string-search "twice" (buffer-string)))
      (let ((before (buffer-string)))
        (lispm-desktop-app-games-doctor-say)
        (should (equal (buffer-string) before)))
      (goto-char (point-max))
      (insert "I feel tired")
      (let ((length (buffer-size)))
        (lispm-desktop-app-games-doctor-say)
        (should (> (buffer-size) (+ length 10)))))))

(provide 'lispm-desktop-test-markdown)
;;; lispm-desktop-test-markdown.el ends here
