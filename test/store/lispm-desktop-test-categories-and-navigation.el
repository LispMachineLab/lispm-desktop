;;; lispm-desktop-test-categories-and-navigation.el --- Categories and navigation tests  -*- lexical-binding: t; -*-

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

(ert-deftest lispm-desktop-test-store-categories ()
  "The categories down the left are All, those holding an item, in their
order, and Updates, each with its count; an extension is in Extensions,
or in AI Harness when it names it, never in an application's category;
a search keeps the items it matches."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--store-catalog
     "https://example.org/store"
     '((tetris :kind app :name "Tetris" :command tetris :category games :subtitle "Falling blocks")
       (snake :kind app :name "Snake" :command snake :category games)
       (calculator :kind app :name "Calculator" :command calc :category utilities)
       (ext :kind extension :name "Ext" :feature ext :package ext :category games)
       (agent :kind extension :name "Agent" :feature agent :package agent :category ai-harness)))
    (should (equal (lispm-desktop-store--categories)
                   '((all "All" 5) (utilities "Utilities" 1) (games "Games" 2) (ai-harness "AI Harness" 1)
                     (extensions "Extensions" 1) (updates "Updates" 0))))
    (with-temp-buffer
      (setq lispm-desktop-store--category 'games)
      (should (equal (mapcar #'car (lispm-desktop-store--shown)) '(snake tetris)))
      (setq lispm-desktop-store--category 'ai-harness)
      (should (equal (mapcar #'car (lispm-desktop-store--shown)) '(agent)))
      (setq lispm-desktop-store--category 'extensions)
      (should (equal (mapcar #'car (lispm-desktop-store--shown)) '(ext)))
      (setq lispm-desktop-store--category 'all
            lispm-desktop-store--filter "BLOCK")
      (should (equal (mapcar #'car (lispm-desktop-store--shown)) '(tetris)))
      (setq lispm-desktop-store--filter "nothing")
      (should (equal (lispm-desktop-store--empty-text) "Nothing matches “nothing”."))
      (setq lispm-desktop-store--filter nil
            lispm-desktop-store--category 'updates)
      (should (equal (lispm-desktop-store--empty-text) "Everything is up to date.")))))

(ert-deftest lispm-desktop-test-store-buttons ()
  "An item's button reads Get until it is installed, then Open for an
application and Installed, doing nothing, for an extension; Update while
an update is ready."
  (let ((lispm-desktop-store--catalogs
         '((:url "c" :items ((elfeed :kind app :name "Elfeed" :command elfeed :package (elfeed :url "u" :rev "new"))
                             (calendar :kind app :name "Calendar" :command calendar)
                             (ext :kind extension :name "Ext" :feature ext :package ext)))))
        (lispm-desktop-store-installed
         '((elfeed :kind app :name "Elfeed" :command elfeed :package (elfeed :url "u" :rev "old") :installed "old")
           (ext :kind extension :name "Ext" :feature ext :package ext :installed "1"))))
    (cl-flet ((action (id) (lispm-desktop-store--action id (cdr (assq id (lispm-desktop-store-items))))))
      (should (equal (action 'calendar) '("Get" . install)))
      (should (equal (action 'elfeed) '("Update" . update)))
      (should (equal (action 'ext) '("Installed")))
      (push '(calendar :kind app :name "Calendar" :command calendar :installed "built-in")
            lispm-desktop-store-installed)
      (should (equal (action 'calendar) '("Open" . open))))))

(ert-deftest lispm-desktop-test-store-grid-hits ()
  "A click on the grid lands on a category of the list at its left, on an
item, or on the item's button; the list goes on down the grid's lines."
  (let* ((width 640)
         (categories '((all "All" 5) (games "Games" 5) (updates "Updates" 0)))
         (items (mapcar (lambda (n) (list (intern (format "game%d" n)) :kind 'app :name (format "Game %d" n)
                                          :command 'ignore))
                        (number-sequence 1 5)))
         (lispm-desktop-store-installed nil)
         (lispm-desktop-store--catalogs nil))
    (pcase-let ((`(,gx ,columns ,tw) (lispm-desktop-store--grid width)))
      (should (= columns 4))
      (should (= (lispm-desktop-store--page-lines 600 3) 4))
      (should (= (lispm-desktop-store--page-lines 100 3) 1))
      (should (= (lispm-desktop-store--page-lines 100 9) 2))
      (should (= (lispm-desktop-store--pages 17 16) 2))
      (should (= (lispm-desktop-store--pages 0 16) 1))
      (should (equal (lispm-desktop-store--hit width 0 20 25 categories items) '(category . games)))
      (should (equal (lispm-desktop-store--hit width 0 20 60 categories items) '(category . updates)))
      (should-not (lispm-desktop-store--hit width 0 20 90 categories items))
      (should (equal (lispm-desktop-store--hit width 0 (+ gx 10) 20 categories items) '(item . game1)))
      (should (equal (lispm-desktop-store--hit width 1 (+ gx 10) 20 categories items) '(item . game5)))
      (should-not (lispm-desktop-store--hit width 1 (+ gx tw 10) 20 categories items))
      (pcase-let ((`(,bx ,by ,_) (lispm-desktop-store--button-box (+ gx tw) tw "Get")))
        (should (equal (lispm-desktop-store--hit width 0 (+ bx 2) (+ by 2) categories items)
                       '(button . game2)))))))

(ert-deftest lispm-desktop-test-store-in-menus-and-folder ()
  "The λ menu opens the App Store and lists the applications installed; the
Applications folder holds the App Store and each application, not the
extensions."
  (let ((lispm-desktop-store-installed
         '((calculator :kind app :name "Calculator" :command calc)
           (ext :kind extension :name "Ext" :feature ext :package ext))))
    (let ((items (lispm-desktop-lambda-items)))
      (should (seq-find (lambda (item) (and (consp item) (equal (plist-get item :label) "App Store")))
                        items))
      (should (seq-find (lambda (item) (and (consp item) (equal (plist-get item :label) "Applications")))
                        items)))
    (should (equal (mapcar #'car (lispm-desktop-store--folder-items)) '("App Store" "Calculator")))))

(ert-deftest lispm-desktop-test-store-window-keys ()
  "The App Store's window shows its categories and items, the push
buttons over and under them; the keyboard goes from item to item and
category to category, and Space presses the selected item's button."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--store-catalog
     "https://example.org/store"
     (append '((calculator :kind app :name "Calculator" :command calc :category utilities)
               (ext :kind extension :name "Ext" :feature ext :package ext))
             (mapcar (lambda (n) (list (intern (format "game%d" n)) :kind 'app :name (format "Game %d" n)
                                       :command 'ignore :category 'games))
                     (number-sequence 1 5))))
    (let ((pressed nil))
      (cl-letf (((symbol-function 'lispm-desktop-store-install) (lambda (id) (setq pressed id))))
        (with-current-buffer (lispm-desktop-store--buffer)
          (lispm-desktop-store--render)
          (let ((labels (delq nil (mapcar (lambda (position)
                                            (get-text-property position 'lispm-ui-label))
                                          (number-sequence (point-min) (1- (point-max)))))))
            (dolist (label '("Check for Updates" "Install from URL…"))
              (should (member label labels)))
            (dolist (label '("Uninstall…" "Get" "Previous" "Next"))
              (should-not (member label labels))))
          (should (equal (lispm-desktop-store--placard) "7 items, 0 installed"))
          (should (eq lispm-desktop-store--category 'all))
          (should-not lispm-desktop-store--selected)
          (lispm-desktop-store-forward)
          (should (eq lispm-desktop-store--selected 'calculator))
          (lispm-desktop-store-forward)
          (should (eq lispm-desktop-store--selected 'ext))
          (lispm-desktop-store-down)
          (should (eq lispm-desktop-store--selected 'game4))
          (lispm-desktop-store-down)
          (should (eq lispm-desktop-store--selected 'game5))
          (lispm-desktop-store-up)
          (should (eq lispm-desktop-store--selected 'game1))
          (lispm-desktop-store-next-category)
          (should (eq lispm-desktop-store--category 'utilities))
          (should-not lispm-desktop-store--selected)
          (lispm-desktop-store-next-category)
          (should (eq lispm-desktop-store--category 'games))
          (should-not lispm-desktop-store--selected)
          (lispm-desktop-store-previous-category)
          (lispm-desktop-store-previous-category)
          (lispm-desktop-store-previous-category)
          (should (eq lispm-desktop-store--category 'updates))
          (should-not lispm-desktop-store--selected)
          (lispm-desktop-store-show-category 'games)
          (should-not lispm-desktop-store--selected)
          (lispm-desktop-store-forward)
          (should (eq lispm-desktop-store--selected 'game1))
          (should (eq (key-binding (kbd "SPC")) 'lispm-desktop-store-act-selected))
          (lispm-desktop-store-act-selected)
          (should (eq pressed 'game1)))))))

;; A catalog of N games and an app or two, for the window's tests.
(defun lispm-desktop-test--store-games (n)
  "Put a catalog holding N games, Game 1 to Game N, a calculator and
Tetris, listed and read."
  (lispm-desktop-test--store-catalog
   "https://example.org/store"
   (append '((calculator :kind app :name "Calculator" :command calc :category utilities
                         :subtitle "Arithmetic")
             (tetris :kind app :name "Tetris" :command tetris :category games :subtitle "Falling blocks"))
           (mapcar (lambda (n) (list (intern (format "game%02d" n)) :kind 'app :name (format "Game %02d" n)
                                     :command 'ignore :category 'games
                                     :description (if (= n 3) "Stack the tetrominoes." "A game.")))
                   (number-sequence 1 n)))))

(ert-deftest lispm-desktop-test-store-search-field ()
  "The search field over the categories takes what is typed, the window's
letter keys aside, the text around it read-only; what it holds is looked
for in every category as typing pauses, a name starting with it first,
and the field keeps its text and point as the window is drawn again.
Return leaves it for the grid; C-g empties it."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--store-games 3)
    (with-current-buffer (lispm-desktop-store--buffer)
      (setq lispm-desktop-store--category 'utilities)
      (lispm-desktop-store--render)
      (pcase-let ((`(,start . ,end) (lispm-desktop-store--field-bounds)))
        (should (= start end))
        (should-not (lispm-desktop-store--in-field-p (point-min)))
        (should (eq (key-binding "n") 'lispm-desktop-store-forward))
        (goto-char start)
        (should (eq (key-binding "n") 'self-insert-command))
        (should (eq (key-binding (kbd "RET")) 'lispm-desktop-store-search-done))
        (should (eq (key-binding (kbd "M-v")) 'lispm-desktop-paste))
        (dolist (char (string-to-list "tet"))
          (let ((last-command-event char))
            (self-insert-command 1)))
        (should (equal lispm-desktop-store--filter "tet"))
        (should (timerp lispm-desktop-store--search-timer))
        (should-not (text-properties-at (1- (point))))
        (should-error (save-excursion (goto-char (point-min)) (insert "x")) :type 'text-read-only)
        (should-error (save-excursion (goto-char (1- start)) (insert "x")) :type 'text-read-only))
      (lispm-desktop-store--searched)
      (should (equal (mapcar #'car (lispm-desktop-store--shown)) '(tetris game03)))
      (should-not lispm-desktop-store--selected)
      (should-not (lispm-desktop-store--current-category))
      (should (equal (lispm-desktop-store--title) "Search Results"))
      (pcase-let ((`(,start . ,end) (lispm-desktop-store--field-bounds)))
        (should (equal (buffer-substring-no-properties start end) "tet"))
        (should (= (point) end)))
      (lispm-desktop-store-search-done)
      (should-not (lispm-desktop-store--in-field-p))
      (should (equal lispm-desktop-store--filter "tet"))
      (goto-char (car (lispm-desktop-store--field-bounds)))
      (lispm-desktop-store-search-cancel)
      (should-not lispm-desktop-store--filter)
      (should (eq lispm-desktop-store--category 'utilities))
      (should (equal (mapcar #'car (lispm-desktop-store--shown)) '(calculator)))
      (should (lispm-desktop-store--in-field-p))
      (lispm-desktop-store-search-cancel)
      (should-not (lispm-desktop-store--in-field-p))
      (lispm-desktop-store-search "game 0")
      (should (equal (mapcar #'car (lispm-desktop-store--shown)) '(game01 game02 game03)))
      (lispm-desktop-store-show-category 'games)
      (should-not lispm-desktop-store--filter))))

(ert-deftest lispm-desktop-test-store-pages ()
  "The grid shows the items in pages, as many as fit; the page holding the
item selected shows, so that moving past its end turns it, and C-v and
M-v turn it, the first item of the page selected.  Previous and Next,
with the page between, show when there are pages."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--store-games 20)
    (with-current-buffer (lispm-desktop-store--buffer)
      (lispm-desktop-store--render)
      (should (= (lispm-desktop-store--page-size) 16))
      (cl-flet ((labels ()
                  (delq nil (mapcar (lambda (position) (get-text-property position 'lispm-ui-label))
                                    (number-sequence (point-min) (1- (point-max))))))
                (page () (mapcar #'car (lispm-desktop-store--page-items))))
        (should (equal (car (page)) 'calculator))
        (should (= (length (page)) 16))
        (should (= (seq-count (lambda (position) (get-text-property position 'lispm-desktop-store-line))
                              (number-sequence (point-min) (1- (point-max))))
                   4))
        (should (member "Previous" (labels)))
        (should (member "Next" (labels)))
        (should (string-search "Page 1 of 2" (buffer-string)))
        (should (eq (key-binding (kbd "C-v")) 'lispm-desktop-store-next-page))
        (lispm-desktop-store-next-page)
        (should-not lispm-desktop-store--selected)
        (should (equal (page) '(game16 game17 game18 game19 game20 tetris)))
        (should (string-search "Page 2 of 2" (buffer-string)))
        (lispm-desktop-store-next-page)
        (should-not lispm-desktop-store--selected)
        (lispm-desktop-store-forward)
        (should (eq lispm-desktop-store--selected 'game16))
        (lispm-desktop-store-up)
        (should (eq lispm-desktop-store--selected 'game12))
        (should (equal (car (page)) 'calculator))
        (lispm-desktop-store-previous-page)
        (should (eq lispm-desktop-store--selected 'game12))
        (lispm-desktop-store-show-category 'utilities)
        (should-not (member "Next" (labels)))))))

(ert-deftest lispm-desktop-test-store-item-page ()
  "An item opens its page in place of the grid, from RET, i or a click:
the categories still at its left, its head, its description and its
information, its push buttons under them, the item's own the default;
the page ends where the grid's would.  Go Back, DEL or M-[, goes back to
the grid on the page holding it; C-f goes to the next item's page and
RET presses the item's button.  The click after the one opening it does
nothing."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--store-games 20)
    (let ((pressed nil))
      (cl-letf (((symbol-function 'lispm-desktop-store-install) (lambda (id) (setq pressed id))))
        (with-current-buffer (lispm-desktop-store--buffer)
          (lispm-desktop-store--render)
          (lispm-desktop-store-next-page)
          (lispm-desktop-store-forward)
          (should (eq (key-binding (kbd "RET")) 'lispm-desktop-store-enter))
          (lispm-desktop-store-enter)
          (should (eq lispm-desktop-store--view 'item))
          (should (eq lispm-desktop-store--selected 'game16))
          (let* ((rows (lispm-desktop-store--page-rows 'game16 640))
                 (labels (delq nil (mapcar (lambda (position) (get-text-property position 'lispm-ui-label))
                                           (number-sequence (point-min) (1- (point-max)))))))
            (should (plist-get (car rows) :head))
            (should (equal (plist-get (plist-get (car rows) :head) :name) "Game 16"))
            ;; Its banner, twice its pixels in a window of the default width.
            (should (string-suffix-p "banners/test.svg" (plist-get (nth 1 rows) :banner)))
            (should (equal (plist-get (nth 1 rows) :size) '(480 . 160)))
            (should (plist-get (nth 2 rows) :rule))
            ;; Its introduction, in place of its description.
            (should (equal (plist-get (nth 3 rows) :text) "An item of the tests."))
            (should (seq-find (lambda (row) (equal (plist-get row :text) "Information")) rows))
            (dolist (label '("Version:" "Developer:" "Licence:"))
              (should (seq-find (lambda (row) (equal (plist-get row :label) label)) rows)))
            ;; A page, which ends where the grid's would.
            (pcase-let ((`(,page . ,more) (lispm-desktop-store--item-pages 'game16 640 600 4)))
              (should-not more)
              (should (= (apply #'+ (mapcar (lambda (row) (plist-get row :height)) page))
                         (* 4 lispm-desktop-store-tile-height))))
            (dolist (label '("Go Back" "Uninstall…" "Get"))
              (should (member label labels)))
            (dolist (label '("Previous" "Next" "Install from URL…"))
              (should-not (member label labels))))
          (should (eq (lookup-key lispm-desktop-store-page-map [double-mouse-1]) 'ignore))
          (lispm-desktop-store-forward)
          (should (eq lispm-desktop-store--view 'item))
          (should (eq lispm-desktop-store--selected 'game17))
          (lispm-desktop-store-enter)
          (should (eq pressed 'game17))
          (should (eq (key-binding (kbd "DEL")) 'lispm-desktop-store-back))
          (should (eq (key-binding (kbd "M-[")) 'lispm-desktop-store-back))
          (lispm-desktop-store-back)
          (should (eq lispm-desktop-store--view 'grid))
          (should (eq lispm-desktop-store--selected 'game17))
          (should (memq 'game17 (mapcar #'car (lispm-desktop-store--page-items))))
          (lispm-desktop-store-toggle-item)
          (should (eq lispm-desktop-store--view 'item))
          (lispm-desktop-store-show-category 'utilities)
          (should (eq lispm-desktop-store--view 'grid))
          (should-not lispm-desktop-store--selected))))))

(ert-deftest lispm-desktop-test-store-paginate ()
  "An item's page is cut into pages as tall as the grid's page, each ending
in a blank row as tall as it lacks; no page but the first starts with a
space, a heading goes over to the next page with the row it heads, and
a picture taller than a page is drawn smaller.  On a text terminal its
lines are cut into pages the same way."
  (should (equal (lispm-desktop-store--paginate
                  '((:height 50 :text "a") (:height 20 :text "H" :heading t) (:height 4)
                    (:height 40 :text "b") (:height 6) (:height 40 :text "c"))
                  100)
                 '(((:height 50 :text "a") (:height 50))
                   ((:height 20 :text "H" :heading t) (:height 40 :text "b") (:height 40))
                   ((:height 40 :text "c") (:height 60)))))
  ;; A heading alone on its page stays there.
  (should (equal (lispm-desktop-store--paginate '((:height 20 :text "H" :heading t) (:height 90 :text "a")) 100)
                 '(((:height 20 :text "H" :heading t) (:height 80)) ((:height 90 :text "a") (:height 10)))))
  (should (equal (lispm-desktop-store--paginate nil 100) '(((:height 100)))))
  (should (equal (lispm-desktop-store--fit-row '(:height 308 :banner "b" :size (900 . 300)) 158)
                 '(:height 158 :banner "b" :size (450 . 150))))
  (should (equal (lispm-desktop-store--paginate '((:height 120 :picture "p" :size (240 . 120))) 100)
                 '(((:height 100 :picture "p" :size (200 . 100))))))
  (should (equal (lispm-desktop-store--text-pages '("a" "b" "" "c" "d" "e") 2)
                 '(("a" "b") ("c" "d") ("e")))))

(ert-deftest lispm-desktop-test-store-holds-still ()
  "The App Store's window never scrolls: an item's page longer than the
grid's page shows in pages, which C-v and M-v, ] and [, C-n and C-p, or
Previous and Next with the page between, turn, and the View menu too;
another item's page shows from its first.  The wheel turns nothing, the
window has no scroll bar, and what a command scrolled goes back."
  (lispm-desktop-test--with-store
    (lispm-desktop-test--store-catalog
     "https://example.org/store"
     '((long :kind app :name "Long" :command ignore :category utilities :about "long")
       (short :kind app :name "Short" :command ignore :category utilities))
     `(("about/long.md"
        . ,(mapconcat (lambda (n)
                        (format "## Part %d\n\n%s\n" n (string-join (make-list 40 "Words to read.") " ")))
                      (number-sequence 1 16) "\n"))))
    (let ((pages (lispm-desktop-store--item-pages 'long 640 600 4)))
      (should (> (length pages) 2))
      (dolist (page pages)
        (should (= (apply #'+ (mapcar (lambda (row) (plist-get row :height)) page))
                   (* 4 lispm-desktop-store-tile-height)))
        (should-not (plist-get (car (last (seq-remove #'lispm-desktop-store--gap-p page))) :heading)))
      (dolist (page (cdr pages))
        (should-not (lispm-desktop-store--gap-p (car page))))
      ;; Every row shows, once, in its order.
      (should (equal (seq-remove #'lispm-desktop-store--gap-p (apply #'append pages))
                     (seq-remove #'lispm-desktop-store--gap-p (lispm-desktop-store--page-rows 'long 640)))))
    (with-current-buffer (lispm-desktop-store--buffer)
      (cl-flet ((labels ()
                  (delq nil (mapcar (lambda (position) (get-text-property position 'lispm-ui-label))
                                    (number-sequence (point-min) (1- (point-max))))))
                (enabled (label)
                  (plist-get (seq-find (lambda (item) (equal (plist-get item :label) label))
                                       (seq-filter #'consp (lispm-desktop-store--view-items)))
                             :enabled)))
        (lispm-desktop-store-show-item 'long)
        ;; Each row is as tall as its image, however short, so that the
        ;; page ends where the grid's would.
        (let ((at (text-property-not-all (point-min) (point-max) 'lispm-desktop-store-row nil)))
          (should (eql (image-property (get-text-property at 'display) :ascent) 100))
          (should (eq (get-text-property (1+ at) 'line-height) t)))
        (let ((count lispm-desktop-store--page-count))
          (should (> count 2))
          (should (= lispm-desktop-store--page-number 0))
          (should (string-search (format "Page 1 of %d" count) (buffer-string)))
          (dolist (label '("Previous" "Next" "Get"))
            (should (member label (labels))))
          (should-not (enabled "Previous Page"))
          (should (enabled "Next Page"))
          (should (eq (key-binding (kbd "C-v")) 'lispm-desktop-store-next-page))
          (lispm-desktop-store-next-page)
          (should (= lispm-desktop-store--page-number 1))
          (should (string-search (format "Page 2 of %d" count) (buffer-string)))
          (lispm-desktop-store-down)
          (should (= lispm-desktop-store--page-number 2))
          (lispm-desktop-store-up)
          (lispm-desktop-store-previous-page)
          (should (= lispm-desktop-store--page-number 0))
          (lispm-desktop-store-previous-page)
          (should (= lispm-desktop-store--page-number 0))
          (dotimes (_ (1+ count))
            (lispm-desktop-store-next-page))
          (should (= lispm-desktop-store--page-number (1- count)))
          (should (enabled "Previous Page"))
          (should-not (enabled "Next Page")))
        (lispm-desktop-store--select 'short)
        (should (eq lispm-desktop-store--view 'item))
        (should (= lispm-desktop-store--page-number 0))
        (should (= lispm-desktop-store--page-count 1))
        (should-not (member "Next" (labels)))
        (lispm-desktop-store-down)
        (should (= lispm-desktop-store--page-number 0))
        (lispm-desktop-store--select 'long)
        (should (= lispm-desktop-store--page-number 0)))
      (dolist (function '(mwheel-scroll-up-function mwheel-scroll-down-function
                          mwheel-scroll-left-function mwheel-scroll-right-function))
        (should (eq (symbol-value function) #'ignore)))
      (should (eq (lispm-desktop-store--scroll-bar (current-buffer)) 'no))
      (with-temp-buffer
        (should-not (lispm-desktop-store--scroll-bar (current-buffer))))
      (should (memq #'lispm-desktop-store--hold-still post-command-hook))
      (save-window-excursion
        (let ((window (selected-window)))
          (set-window-buffer window (current-buffer))
          (set-window-start window 20)
          (set-window-hscroll window 5)
          (lispm-desktop-store--hold-still)
          (should (= (window-start window) (point-min)))
          (should (= (window-hscroll window) 0)))))))

(provide 'lispm-desktop-test-categories-and-navigation)
;;; lispm-desktop-test-categories-and-navigation.el ends here
