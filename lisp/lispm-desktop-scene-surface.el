;; -*- lexical-binding: t; -*-
;;; lispm-desktop-scene-surface.el --- Freeze the Platinum desktop surface

;; Copyright (C) 2027  Ryan.K
;; Author: Ryan.K
;; Package-Requires: ((emacs "30.1"))
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Freeze the displayed SVG, without looking up the current palette, file
;; names, or coach state.  The default surface paints a background, one
;; icon/box/text triple per hit, and an optional coach path.  Refuse a
;; different layout rather than silently dropping anything from the scene.

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'seq)
(require 'subr-x)
(require 'xml)
(require 'lispm-desktop-scene)

(defun lispm-desktop-scene-surface--parse (svg)
  "Parse one SVG document, keeping namespace prefixes on icon gradients."
  (when (string-match-p "<!DOCTYPE\\|<\\?xml-stylesheet" svg)
    (signal 'lispm-desktop-scene-error '("External SVG declaration")))
  (with-temp-buffer
    (insert svg)
    (pcase (condition-case err (xml-parse-region)
             (error (signal 'lispm-desktop-scene-error (list "Invalid SVG" err))))
      (`((svg ,attrs . ,children))
       `(svg ,attrs ,@(seq-remove (lambda (child)
                                   (and (stringp child) (string-blank-p child)))
                                 children)))
      (_ (signal 'lispm-desktop-scene-error '("Expected one SVG document"))))))

(defun lispm-desktop-scene-surface--convert (node format)
  "Convert the XML tree NODE to FORMAT without a source file."
  (lispm-desktop-scene--convert
   (with-temp-buffer
     (dom-print node nil t)
     (buffer-string))
   format))

(defun lispm-desktop-scene-surface--check (node tag attributes)
  "Require NODE to have TAG and only the supported ATTRIBUTES."
  (unless (and (eq (car-safe node) tag)
               (seq-every-p (lambda (attr)
                              (or (memq (car attr) attributes)
                                  (and (eq tag 'svg)
                                       (string-prefix-p "xmlns:" (symbol-name (car attr))))))
                            (dom-attributes node)))
    (signal 'lispm-desktop-scene-error
            (list "Unsupported surface element" tag (car-safe node))))
  (dolist (key '(fill stroke))
    (when (memq key attributes)
      (lispm-desktop-scene--colour (dom-attr node key)))))

(defun lispm-desktop-scene-surface--number (node key)
  "Read the nonnegative integer attribute KEY of NODE."
  (let ((value (dom-attr node key)))
    (unless (and value (string-match-p "\\`[0-9]+\\'" value))
      (signal 'lispm-desktop-scene-error (list "Invalid geometry" (dom-tag node) key)))
    (string-to-number value)))

(defun lispm-desktop-scene-surface--box (node)
  "Return the position and size of NODE."
  (mapcar (apply-partially #'lispm-desktop-scene-surface--number node) '(x y width height)))

(defun lispm-desktop-scene-surface--check-icon (node)
  "Reject unsupported icon NODE elements and nonlocal paint references."
  (when (consp node)
    (when (string-match-p (rx (or string-start ":")
                              (or "image" "use" "style" "script" "foreignObject" "text" "feImage")
                              string-end)
                          (symbol-name (dom-tag node)))
      (signal 'lispm-desktop-scene-error (list "Dependent icon element" (dom-tag node))))
    (pcase-dolist (`(,name . ,value) (dom-attributes node))
      (when (or (eq name 'xml:base)
                (and (memq name '(href xlink:href)) (not (string-prefix-p "#" value)))
                (string-match-p "url[[:space:]]*("
                                (replace-regexp-in-string "url(#[[:alnum:]_.-]+)" "" value)))
        (signal 'lispm-desktop-scene-error (list "External icon reference" name))))
    (mapc #'lispm-desktop-scene-surface--check-icon (dom-children node))))

(defun lispm-desktop-scene-surface--sprite (icon)
  "Embed ICON alone as a PNG sprite at its original position."
  (lispm-desktop-scene-surface--check-icon icon)
  (unless (seq-some #'consp (dom-children icon))
    (signal 'lispm-desktop-scene-error '("Empty desktop icon")))
  (let* ((attributes (seq-remove (lambda (attr) (memq (car attr) '(x y xmlns xmlns:xlink)))
                                 (dom-attributes icon)))
         (picture `(svg ((xmlns . "http://www.w3.org/2000/svg")
                         (xmlns:xlink . "http://www.w3.org/1999/xlink") ,@attributes)
                        ,@(dom-children icon)))
         (png (lispm-desktop-scene-surface--convert picture "png")))
    `(sprite ,@(lispm-desktop-scene-surface--box icon) ,(base64-encode-string png t))))

(defun lispm-desktop-scene-surface--outline (node)
  "Return the path of glyph NODE relative to its original anchor."
  (unless (and (eq (car-safe node) 'path) (dom-attr node 'd)
               (not (dom-attr node 'transform)) (null (dom-children node)))
    (signal 'lispm-desktop-scene-error '("Missing label path")))
  (mapconcat
   (lambda (command)
     (concat (char-to-string (car command))
             (mapconcat (lambda (v) (format "%.6f" (- v 8192))) (cdr command) " ")))
   (lispm-desktop-scene--commands (dom-attr node 'd)) " "))

(defun lispm-desktop-scene-surface--label (text)
  "Freeze TEXT relative to its anchor before clipping to the desktop.
Allow one maximum scene width on either side of the anchor.  Drawing on
the original viewBox could hide a label that extends past its edge."
  (lispm-desktop-scene-surface--check
   text 'text '(x y font-family font-size font-style text-anchor fill))
  (pcase (dom-children text)
    (`(,(and value (pred stringp)))
     (let* ((attrs (seq-remove (lambda (pair) (memq (car pair) '(x y)))
                               (dom-attributes text)))
            (source `(svg ((xmlns . "http://www.w3.org/2000/svg")
                           (width . "16384") (height . "16384"))
                          (text ((x . "8192") (y . "8192") ,@attrs) ,value)))
            (outlined (lispm-desktop-scene-surface--convert source "svg"))
            (paths (dom-children (lispm-desktop-scene-surface--parse outlined))))
       (unless paths
         (signal 'lispm-desktop-scene-error (list "Empty label outline" value)))
       `(label ,value ,(dom-attr text 'fill)
               ,(lispm-desktop-scene-surface--number text 'x)
               ,(lispm-desktop-scene-surface--number text 'y)
               ,@(mapcar #'lispm-desktop-scene-surface--outline paths))))
    (_ (signal 'lispm-desktop-scene-error '("Expected one icon label")))))

(defun lispm-desktop-scene-surface--group (hit triple)
  "Freeze the icon TRIPLE if its painted bounds agree with HIT."
  (pcase-let ((`(,icon ,box ,text) triple))
    (lispm-desktop-scene-surface--check icon 'svg '(x y width height viewBox shape-rendering))
    (lispm-desktop-scene-surface--check box 'rect '(x y width height fill))
    (pcase-let* ((`(,x ,y ,w ,h) (lispm-desktop-scene-surface--box icon))
                 (`(,left ,top ,width ,height) (lispm-desktop-scene-surface--box box))
                 (bounds (list (min x left) y (max (+ x w) (+ left width)) (+ top height))))
      (unless (and (symbolp (car-safe hit)) (car-safe hit) (equal bounds (cdr hit))
                   (= (+ y h 4) top) (null (dom-children box)) (eq (car-safe text) 'text)
                   (= (lispm-desktop-scene-surface--number text 'x) (+ left (/ width 2)))
                   (< top (lispm-desktop-scene-surface--number text 'y) (+ top height)))
        (signal 'lispm-desktop-scene-error (list "Mismatched icon bounds" hit bounds)))
      `(group ,(symbol-name (car hit)) ,(lispm-desktop-scene-surface--sprite icon)
              (rect ,left ,top ,width ,height ,(dom-attr box 'fill))
              ,(lispm-desktop-scene-surface--label text)))))

(defun lispm-desktop-scene-surface--mark (path)
  "Preserve the actual coach PATH, including its ink and stroke width."
  (lispm-desktop-scene-surface--check
   path 'path '(d fill stroke stroke-width stroke-linecap stroke-linejoin))
  (unless (and (dom-attr path 'd) (equal (dom-attr path 'stroke-linecap) "round")
               (equal (dom-attr path 'stroke-linejoin) "round")
               (null (dom-children path)))
    (signal 'lispm-desktop-scene-error '("Unsupported coach path")))
  `(path ,(dom-attr path 'd) ,(dom-attr path 'fill) ,(dom-attr path 'stroke)
         ,(lispm-desktop-scene-surface--number path 'stroke-width)))

(defun lispm-desktop-scene-surface (svg hits)
  "Freeze the default Platinum desktop SVG and its actual HITS into a scene.
Pass the displayed image data and `lispm-desktop--hits' in buffer order.
The returned data contains no font names, live buffers or file references."
  (let* ((root (lispm-desktop-scene-surface--parse svg))
         (width (lispm-desktop-scene-surface--number root 'width))
         (height (lispm-desktop-scene-surface--number root 'height))
         (background (car (dom-children root)))
         (items (cdr (dom-children root)))
         (count (* 3 (length hits))))
    (lispm-desktop-scene-surface--check root 'svg '(width height xmlns viewBox))
    (lispm-desktop-scene-surface--check background 'rect '(width height fill))
    (unless (and (equal (dom-attr root 'viewBox) (format "0 0 %d %d" width height))
                 (null (dom-children background))
                 (= width (lispm-desktop-scene-surface--number background 'width))
                 (= height (lispm-desktop-scene-surface--number background 'height))
                 (<= count (length items) (1+ count)))
      (signal 'lispm-desktop-scene-error '("Incomplete desktop surface")))
    `(scene 1 ,width ,height (rect 0 0 ,width ,height ,(dom-attr background 'fill))
            ,@(cl-mapcar #'lispm-desktop-scene-surface--group
                         (reverse hits) (seq-partition (seq-take items count) 3))
            ,@(when (nth count items)
                (list (lispm-desktop-scene-surface--mark (nth count items)))))))

(provide 'lispm-desktop-scene-surface)
;;; lispm-desktop-scene-surface.el ends here
