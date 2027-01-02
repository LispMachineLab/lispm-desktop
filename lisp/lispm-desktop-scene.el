;; -*- lexical-binding: t; -*-
;;; lispm-desktop-scene.el --- Replay a closed drawing in a fresh process

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; One plain data form carries coordinates, colours, glyph outlines and sprites.
;; Children paint back to front.  No LispM startup, display, theme, font
;; lookup, file reference or evaluation.  Only PNG needs rsvg-convert.

;;; Code:

(require 'bindat)
(require 'cl-lib)
(require 'subr-x)
(require 'xml)

(define-error 'lispm-desktop-scene-error "Invalid or unsupported LispM scene")

(defun lispm-desktop-scene--convert (svg format)
  "Convert SVG text to FORMAT via stdin, returning the output bytes."
  (let ((program (executable-find "rsvg-convert"))
        (coding-system-for-read 'no-conversion)
        (coding-system-for-write 'no-conversion))
    (unless program (signal 'lispm-desktop-scene-error '(missing rsvg-convert)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert (encode-coding-string svg 'utf-8-unix))
      (let ((status (call-process-region (point-min) (point-max) program t '(t nil) nil
                                         "--format" format)))
        (unless (and (eql status 0) (> (buffer-size) 0))
          (signal 'lispm-desktop-scene-error (list 'conversion format status))))
      (buffer-string))))

(defun lispm-desktop-scene--check (predicate kind value)
  "Return VALUE if PREDICATE holds, otherwise signal a KIND error."
  (unless predicate (signal 'lispm-desktop-scene-error (list kind value)))
  value)

(defun lispm-desktop-scene--dimension (n)
  "Check the pixel dimension N."
  (lispm-desktop-scene--check (and (fixnump n) (<= 1 n 8192)) 'dimension n))

(defun lispm-desktop-scene--coordinate (n)
  "Check the signed pixel coordinate N."
  (lispm-desktop-scene--check (fixnump n) 'coordinate n))

(defun lispm-desktop-scene--colour (colour)
  "Accept only absolute COLOUR values or an absent fill."
  (lispm-desktop-scene--check
   (and (stringp colour)
        (string-match-p "\\`\\(?:none\\|#[0-9a-fA-F]\\{6\\}\\)\\'" colour))
   'colour colour))

(defun lispm-desktop-scene--commands (d)
  "Require a complete path D with explicit, absolute drawing commands.
SVG renderers can silently paint just the valid prefix of a malformed path."
  (let ((case-fold-search nil)
        (pos 0) drawn commands)
    (unless (and (stringp d) (string-prefix-p "M" d))
      (signal 'lispm-desktop-scene-error '(path-start)))
    (while (< pos (length d))
      (unless (and (string-match "\\([MLHVCQZ]\\)\\([-+.0-9 \n\t]*\\)" d pos)
                   (= (match-beginning 0) pos))
        (signal 'lispm-desktop-scene-error (list 'path-command pos)))
      (let* ((op (aref d pos))
             (end (match-end 0))
             (args (split-string (match-string 2 d)))
             (arity (pcase op (?Z 0) ((or ?H ?V) 1) (?C 6) (?Q 4) (_ 2))))
        (unless (and (length= args arity)
                     (cl-every (lambda (n)
                                 (string-match-p "\\`[-+]?[0-9]+\\(?:\\.[0-9]+\\)?\\'" n))
                               args))
          (signal 'lispm-desktop-scene-error (list 'path-arguments pos arity)))
        (unless (memq op '(?M ?Z)) (setq drawn t))
        (push (cons op (mapcar #'string-to-number args)) commands)
        (setq pos end)))
    (lispm-desktop-scene--check drawn 'empty-path d)
    (nreverse commands)))

(defun lispm-desktop-scene--path (d)
  "Return D after validating all drawing commands."
  (lispm-desktop-scene--commands d)
  d)

(defun lispm-desktop-scene--png-p (png width height)
  "Check a complete 8-bit RGB or RGBA sprite PNG of size WIDTH by HEIGHT.
Check the data stream as well as the size.  A truncated PNG can otherwise
leave an invisible sprite without failing SVG rendering."
  (let ((head (concat "\211PNG\r\n\032\n\0\0\0\rIHDR"
                      (bindat-pack (bindat-type (w uint 32) (h uint 32))
                                   (list (cons 'w width) (cons 'h height)))))
        (pos 33) parts)
    (and (>= (length png) 57)
         (string-prefix-p head png)
         (memq (aref png 25) '(2 6))
         (= (aref png 24) 8)
         (equal (substring png 26 29) "\0\0\0")
         (string-suffix-p "\0\0\0\0IEND\256B\140\202" png)
         (progn
           (while (<= (+ pos 24) (length png))
             (let* ((size (alist-get 'size (bindat-unpack (bindat-type (size uint 32)) png pos)))
                    (end (+ pos size 12)))
               (when (and (<= end (- (length png) 12))
                          (equal (substring png (+ pos 4) (+ pos 8)) "IDAT"))
                 (push (substring png (+ pos 8) (- end 4)) parts))
               (setq pos end)))
           (and (= pos (- (length png) 12)) parts))
         (with-temp-buffer
           (set-buffer-multibyte nil)
           (mapc #'insert (nreverse parts))
           (and (ignore-errors (zlib-decompress-region (point-min) (point-max)))
                (= (buffer-size) (* height (1+ (* width (if (= (aref png 25) 2) 3 4))))))))))

(defun lispm-desktop-scene--sprite (data width height)
  "Require inline PNG DATA at its declared WIDTH and HEIGHT."
  (unless (and (stringp data)
               (string-match-p "\\`[a-zA-Z0-9+/]+=\\{0,2\\}\\'" data)
               (lispm-desktop-scene--png-p (ignore-errors (base64-decode-string data))
                                           width height))
    (signal 'lispm-desktop-scene-error (list 'sprite width height)))
  data)

(defun lispm-desktop-scene--box (x y w h)
  "Return the attributes of a box at X Y of size W by H."
  (format "x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\""
          (lispm-desktop-scene--coordinate x) (lispm-desktop-scene--coordinate y)
          (lispm-desktop-scene--dimension w) (lispm-desktop-scene--dimension h)))

(defun lispm-desktop-scene--draw (nodes ids)
  "Render NODES in paint order, rejecting duplicate group names in IDS."
  (mapconcat
   (lambda (node)
     (pcase node
       (`(rect ,x ,y ,w ,h ,fill)
        (format "<rect %s fill=\"%s\"/>" (lispm-desktop-scene--box x y w h)
                (lispm-desktop-scene--colour fill)))
       (`(circle ,x ,y ,radius ,fill)
        (format "<circle cx=\"%d\" cy=\"%d\" r=\"%d\" fill=\"%s\"/>"
                (lispm-desktop-scene--coordinate x) (lispm-desktop-scene--coordinate y)
                (lispm-desktop-scene--dimension radius) (lispm-desktop-scene--colour fill)))
       (`(path ,d ,fill ,stroke ,pen)
        (format (concat "<path d=\"%s\" fill=\"%s\" stroke=\"%s\" stroke-width=\"%d\""
                        " stroke-linecap=\"round\" stroke-linejoin=\"round\"/>")
                (lispm-desktop-scene--path d) (lispm-desktop-scene--colour fill)
                (lispm-desktop-scene--colour stroke) (lispm-desktop-scene--dimension pen)))
       (`(sprite ,x ,y ,w ,h ,data)
        (format "<image %s xlink:href=\"data:image/png;base64,%s\"/>"
                (lispm-desktop-scene--box x y w h) (lispm-desktop-scene--sprite data w h)))
       (`(label ,(and (pred stringp) text) ,ink ,x ,baseline . ,(and (pred consp) outlines))
        (format "<g transform=\"translate(%d %d)\" fill=\"%s\"><title>%s</title>%s</g>"
                (lispm-desktop-scene--coordinate x) (lispm-desktop-scene--coordinate baseline)
                (lispm-desktop-scene--colour ink) (xml-escape-string text)
                (mapconcat (lambda (d) (format "<path d=\"%s\"/>" (lispm-desktop-scene--path d)))
                           outlines)))
       (`(group ,(and (pred stringp) id) . ,(and (pred consp) children))
        (lispm-desktop-scene--check
         (and (string-match-p "\\`[A-Za-z_][-A-Za-z0-9_.]*\\'" id)
              (not (gethash id ids))) 'group id)
        (puthash id t ids)
        (format "<g id=\"%s\">%s</g>" id (lispm-desktop-scene--draw children ids)))
       (_ (signal 'lispm-desktop-scene-error (list 'node (car-safe node))))))
   nodes))

(defun lispm-desktop-scene-svg (scene)
  "Return a self-contained SVG string for the data value SCENE."
  (pcase scene
    (`(scene 1 ,width ,height . ,(and (pred consp) nodes))
     (format (concat "<svg xmlns=\"http://www.w3.org/2000/svg\""
                     " xmlns:xlink=\"http://www.w3.org/1999/xlink\""
                     " width=\"%d\" height=\"%d\" viewBox=\"0 0 %d %d\">%s</svg>")
             (lispm-desktop-scene--dimension width) (lispm-desktop-scene--dimension height)
             width height (lispm-desktop-scene--draw nodes (make-hash-table :test #'equal))))
    (_ (signal 'lispm-desktop-scene-error '(scene-header)))))

(defun lispm-desktop-scene-png (scene)
  "Render SCENE as a unibyte PNG string with no display or live application."
  (lispm-desktop-scene--convert (lispm-desktop-scene-svg scene) "png"))

(defun lispm-desktop-scene-write (scene file)
  "Validate SCENE and write one portable data form to FILE."
  (lispm-desktop-scene-svg scene)
  (let ((coding-system-for-write 'utf-8-unix)
        (print-level nil) (print-length nil) (print-circle nil)
        (print-escape-newlines t) (print-quoted nil))
    (with-temp-file file
      (prin1 scene (current-buffer))
      (insert "\n"))))

(defun lispm-desktop-scene-read (file)
  "Read exactly one data form from UTF-8 FILE.  Never execute it."
  (let ((coding-system-for-read 'utf-8-unix)
        (read-circle nil)
        (read-symbol-shorthands nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (let ((scene (condition-case nil (read (current-buffer))
                     (error (signal 'lispm-desktop-scene-error '(read))))))
        (skip-chars-forward " \n\t\r")
        (unless (eobp) (signal 'lispm-desktop-scene-error '(trailing-data)))
        scene))))

(defun lispm-desktop-scene-render-file (input output)
  "Render INPUT directly to an OUTPUT file ending in .svg or .png."
  (let* ((scene (lispm-desktop-scene-read input))
         (bytes (pcase (file-name-extension output)
                  ("svg" (encode-coding-string (lispm-desktop-scene-svg scene) 'utf-8-unix))
                  ("png" (lispm-desktop-scene-png scene))
                  (_ (signal 'lispm-desktop-scene-error '(output-format)))))
         (coding-system-for-write 'no-conversion))
    (write-region bytes nil output nil 'silent)))

(defun lispm-desktop-scene-batch ()
  "Consume INPUT.sexp and OUTPUT.png or OUTPUT.svg in batch Emacs."
  (unless (and noninteractive (length= command-line-args-left 2))
    (signal 'lispm-desktop-scene-error '(expected-input-and-output)))
  (let ((input (pop command-line-args-left)))
    (lispm-desktop-scene-render-file input (pop command-line-args-left))))

(provide 'lispm-desktop-scene)
;;; lispm-desktop-scene.el ends here
