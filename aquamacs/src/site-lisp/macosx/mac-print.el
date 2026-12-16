; Mac Printing functions  -*- lexical-binding: nil -*-
;; 
;; Author: David Reitter, david.reitter@gmail.com
;; Maintainer: David Reitter
;; Keywords: aquamacs
 
;; Last change: $Id: mac-print.el,v 1.17 2009/02/06 22:57:13 davidswelt Exp $

;; This file is part of Aquamacs Emacs
;; http://aquamacs.org/

;; This package implements export to PDF, export to HTML and
;; printing under Mac OS X.

;; It relies on the htmlize package for HTML conversion.

;; Known caveat: US Letter format only for PDFs and printing.

;; Attribution: Leave this header intact in case you redistribute this file.
;; Attribution must be given in application About dialog or similar,
;; "Contains Aquamacs Mac-Print by D Reitter" does the job.
;; Apart from that, released under the GPL:
;; GNU Emacs is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; GNU Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 59 Temple Place - Suite 330,
;; Boston, MA 02111-1307, USA.
 
;; Copyright (C) 2005, 2006, 2009, 2018, David Reitter

(require 'aquamacs-macros)
 
(defcustom mac-print-font-size-scaling-factor 0.7
  "The factor by which fonts are rescaled during PDF export and printing."
  :type 'float
  :group 'print)

;; Support for monochrome printing
;; Added by Norbert Zeh <nzeh@cs.dal.ca> 2007-09-23

(defcustom mac-print-monochrome-mode nil
  "If non-nil, face colors are ignored when printing.  If nil,
face colors are printed."
  :type 'boolean
  :group 'print)

;; Printing on white paper and monochrome printing.  Aquamacs 3.6
;; patched htmlize for these; htmlize 1.59 is unpatched, so the same
;; rules are applied here by advice on its two color functions.  The
;; advice only acts while the variables below are bound by the
;; functions in this file.

(defvar mac-print--white-background nil
  "Non-nil while rendering for printing or copying.
If the background is dark, the default face is rendered black and
other faces with darkened colors and no background.")

(defvar mac-print--monochrome nil
  "Non-nil while rendering with `mac-print-monochrome-mode'.")

(defvar mac-print--printing nil
  "Non-nil while rendering for printing: no background colors.
WebKit used to leave out backgrounds when printing; with
`print-color-adjust: exact' (see `aquamacs-convert-to-html-buffer')
it prints them, so they are left out of the HTML instead.")

(declare-function htmlize-face-color-internal "htmlize" (face fg))
(declare-function color-darken-name "color" (name percent))
(defvar htmlize-head-tags)
(declare-function color-rgb-to-hex "color" (red green blue &optional digits-per-component))

(defun mac-print--dark-background-p (face)
  "Return non-nil if FACE (or else the default face) has a dark background."
  (let* ((color (or (htmlize-face-color-internal face nil)
                    (htmlize-face-color-internal 'default nil)))
         (rgb (and (stringp color) (color-name-to-rgb color))))
    (and rgb (< (apply #'+ rgb) 1.4))))

(defun mac-print--default-face-p (face)
  "Return non-nil if FACE is `default' or what it is remapped to."
  (or (eq face 'default)
      (let ((remapping (cdr (assq 'default face-remapping-alist))))
        (if (listp remapping)
            (memq face remapping)
          (eq face remapping)))))

(defun mac-print--face-foreground (orig face)
  "Advice for `htmlize-face-foreground'; see `mac-print--white-background'."
  (cond (mac-print--monochrome "black")
        ((and mac-print--white-background
              (mac-print--dark-background-p face))
         (if (mac-print--default-face-p face)
             "black"
           ;; #rrggbb: `color-darken-name' gives 4 digits per channel.
           (apply #'color-rgb-to-hex
                  (append (color-name-to-rgb
                           (color-darken-name (or (funcall orig face) "black")
                                              30))
                          '(2)))))
        (t (funcall orig face))))

(defun mac-print--face-background (orig face)
  "Advice for `htmlize-face-background'; see `mac-print--white-background'."
  (unless (or mac-print--monochrome
              (and mac-print--white-background
                   (mac-print--dark-background-p face)))
    (funcall orig face)))

;; Font sizes and fonts.  As in Aquamacs 3.6, absolute face sizes are
;; scaled.  htmlize 1.59 ignores font families, so they are recorded
;; here for each face htmlize converts and added to its CSS.

(defvar mac-print--font-size-scale nil
  "Factor for absolute font sizes while rendering, or nil.
Printing binds it to `mac-print-font-size-scaling-factor';
otherwise `aquamacs-convert-to-html-buffer' uses 0.83, the
factor of the htmlize version in Aquamacs 3.6.")

(defvar mac-print--families nil
  "While rendering, a hash table of htmlize fstructs and font families.")

(defun mac-print--attribute-family (spec)
  "Return the font family of SPEC, a face name or attribute plist, or nil."
  (let ((value (cond ((and (symbolp spec) (facep spec))
                      (face-attribute spec :family nil t))
                     ((consp spec)
                      (or (plist-get spec :family)
                          (let ((inherit (plist-get spec :inherit)))
                            (and inherit (symbolp inherit) (facep inherit)
                                 (face-attribute inherit :family nil t))))))))
    (and (stringp value) value)))

(defun mac-print--face-family (face)
  "Return the font family of FACE in the current buffer, or nil.
FACE is a face name or attribute plist.  This respects remapping,
as by `buffer-face-mode' or Aquamacs autoface mode.  For the
default face, it falls back to the family of `default'."
  (let* ((remapping (and (symbolp face)
                         (cdr (assq face face-remapping-alist))))
         (specs (cond ((null remapping) (list face))
                      ((or (symbolp remapping) (keywordp (car remapping)))
                       (list remapping))
                      (t remapping))))
    (or (let ((family nil))
          (while (and specs (not family))
            (setq family (mac-print--attribute-family (pop specs))))
          family)
        (and (eq face 'default)
             (mac-print--attribute-family 'default)))))

(defun mac-print--face-to-fstruct (orig face)
  "Advice for `htmlize-face-to-fstruct': record the font family of FACE."
  (let ((fstruct (funcall orig face)))
    (when mac-print--families
      (let ((family (mac-print--face-family face)))
        (when family
          (puthash fstruct family mac-print--families))))
    fstruct))

(defun mac-print--merge-faces (orig fstruct-list)
  "Advice for `htmlize-merge-faces': the last face's font family wins."
  (let ((merged (funcall orig fstruct-list)))
    (when (and mac-print--families (cdr fstruct-list))
      (let ((family nil))
        (dolist (fs fstruct-list)
          (setq family (or (gethash fs mac-print--families) family)))
        (when family
          (puthash merged family mac-print--families))))
    merged))

(defun mac-print--face-size (orig face)
  "Advice for `htmlize-face-size'; see `mac-print--font-size-scale'."
  (let ((size (funcall orig face)))
    (when (and mac-print--font-size-scale
               (null size)
               (mac-print--default-face-p face))
      (setq size (face-attribute 'default :height)))
    (if (and mac-print--font-size-scale (integerp size))
        (round (* mac-print--font-size-scale size))
      size)))

(defun mac-print--css-specs (orig fstruct)
  "Advice for `htmlize-css-specs': add the recorded font family.
When printing, also remove background colors; see `mac-print--printing'."
  (let ((specs (funcall orig fstruct))
        (family (and mac-print--families
                     (gethash fstruct mac-print--families))))
    (when mac-print--printing
      (let ((kept nil))
        (dolist (spec specs)
          (unless (string-prefix-p "background-color:" spec)
            (push spec kept)))
        (setq specs (nreverse kept))))
    (if family
        ;; Single quotes: the inline-css output type puts this
        ;; into a double-quoted style attribute.
        (cons (format "font-family: '%s';"
                      (replace-regexp-in-string "['\"]" "" family))
              specs)
      specs)))

(with-eval-after-load 'htmlize
  (require 'color)
  (advice-add 'htmlize-face-foreground :around #'mac-print--face-foreground)
  (advice-add 'htmlize-face-background :around #'mac-print--face-background)
  (advice-add 'htmlize-face-size :around #'mac-print--face-size)
  (advice-add 'htmlize-face-to-fstruct :around #'mac-print--face-to-fstruct)
  (advice-add 'htmlize-merge-faces :around #'mac-print--merge-faces)
  (advice-add 'htmlize-css-specs :around #'mac-print--css-specs))

(defun aquamacs-delete-temp-files ()
  (with-temp-buffer
    (shell-command "rm -f /tmp/Aquamacs\\ Printing\\ * 2>/dev/null" t nil)))

;;;###autoload
(defun aquamacs-print ()
  "Prints the current buffer or, if the mark is active, the current region.
The document is shown in Preview.app and a printing dialog is opened."
  (interactive)
  
  (message "Rendering text ...")
  
  (require 'htmlize) ;; needs to be loaded before let-bindings
  (let ((htmlize-html-charset 'utf-8)
	(htmlize-use-rgb-txt nil)
	(htmlize-before-hook nil)
	(htmlize-after-hook nil)
	(htmlize-generate-hyperlinks nil)
	(mac-print--white-background t)
	(mac-print--printing t)
	(mac-print--font-size-scale mac-print-font-size-scaling-factor))
    (let ((html-buf (aquamacs-convert-to-html-buffer)))
      (ns-popup-print-panel nil html-buf)
      (kill-buffer html-buf)))
  
  (message nil))

;;;###autoload
(defun aquamacs-page-setup ()
  "Show the page setup dialog."
  (interactive)
  (ns-popup-page-setup-panel))

;;;###autoload
(defun export-to-html (target-file)
  "Saves the current buffer (or region, if mark is active) to a file 
in HTML format."
  (interactive 
   (list 
    (if buffer-file-name
	(read-file-name "Write HTML file: "
			(file-name-directory buffer-file-name)
			(concat
			 (file-name-sans-extension 
			  (file-name-nondirectory buffer-file-name))
			 ".html") nil nil)
      (read-file-name "Write HTML file: " default-directory
		      (expand-file-name
		       (concat
			(file-name-sans-extension 
			 (file-name-nondirectory (buffer-name)))
			".html")
		       default-directory)
		      nil nil))))
  (let ((buf (aquamacs-convert-to-html-buffer)))
    (with-current-buffer buf
      (let ((coding-system-for-write 'utf-8))
	(write-region nil nil target-file nil 'shut-up)))
    (kill-buffer buf)))

;;;###autoload
(defun copy-formatted (beg end)
  "Copies the region formatted into the clipboard.
The region is rendered as RTF and HTML and is
copied into the clipboard for use in another application."
  (interactive "r")
  (aquamacs-copy-formatted-internal beg end '(html rtf text)))

;;;###autoload
(defun copy-as-pdf (beg end)
  "Copies the region formatted into the clipboard.
The region is rendered as PDF and is
copied into the clipboard for use in another application,
together with the HTML and the plain text."
   (interactive "r")
   ;; `pdf' must come first: it replaces the clipboard contents.
   (aquamacs-copy-formatted-internal beg end '(pdf text)))

(defun aquamacs-copy-formatted-internal (beg end formats)
  "Copies the region formatted in FORMATS into the clipboard.
FORMATS is a list of `text', `html', `rtf', or `pdf'."
  (when (or (not transient-mark-mode) mark-active beg)
    (let ((mac-print--white-background t)
	  (htmlize-output-type 'inline-css))
      (let ((text (buffer-substring beg end))
            (select-enable-clipboard t)
            (buf (aquamacs-convert-to-html-buffer beg end)))
	(with-current-buffer buf
	  ;; Put the plain text in the kill ring (not on the clipboard;
	  ;; the formats below go there), so that yanking in Aquamacs
	  ;; gives the text, not the HTML source.
	  (let ((interprogram-cut-function nil))
	    (kill-new text))
	  ;; externally add formats to the pasteboard
          (ns-store-selection-internal 'CLIPBOARD nil nil) ;; delete pasteboard
	  ;; HTML first, then RTF  (MS Word fails to paste otherwise)
          (mapc (lambda (type)
                  (cond ((eq 'text type)
                         ;; `TEXT' is the plain-text pasteboard type;
                         ;; lower-case `text' would be a type named "text".
                         (ns-store-selection-internal 'CLIPBOARD text 'TEXT))
                        ((eq 'html type)
                         (ns-store-selection-internal 'CLIPBOARD (buffer-string) 'html))
                        ((eq 'rtf type)
                         (ns-store-selection-internal 'CLIPBOARD (aquamacs-html-to-rtf (buffer-string)) 'rtf))
                        ((eq 'pdf type)
                         ;; This replaces the clipboard contents with
                         ;; PDF and HTML, so it must come first in
                         ;; FORMATS; later formats are added to it.
                         (aquamacs-render-to-pdf (current-buffer) (window-pixel-width (selected-window)) 100))))
                formats)
	(kill-buffer buf))
      ))))

(defun aquamacs-convert-to-html-buffer (&optional beg end)
  "Creates a buffer containing an HTML rendering of the current buffer."

  (require 'htmlize)
    (require 'mule) ; for coding-system-get

    (let* ((mac-print--monochrome mac-print-monochrome-mode)
	   (mac-print--font-size-scale (or mac-print--font-size-scale 0.83))
	   (mac-print--families (make-hash-table :test 'eq))
	   (htmlize-ignore-face-size nil)
	   (htmlize-pre-style t)
	   ;; WebKit's own `pre' style would override the body's font.
	   ;; Wrap long lines: otherwise WebKit shrinks all pages to fit
	   ;; the longest line when printing.  Print the colors as given:
	   ;; WebKit otherwise lightens or darkens some text colors.
	   (htmlize-head-tags
	    (concat htmlize-head-tags
		    "    <style type=\"text/css\">"
		    "pre { font-family: inherit; white-space: pre-wrap; } "
		    "body { -webkit-print-color-adjust: exact; print-color-adjust: exact; }"
		    "</style>\n"))
	   (htmlize-html-major-mode nil)
	   (htmlize-preformat nil) ;; bug in WebKit: avoid long lines
	   (htmlize-html-charset 
	    (if buffer-file-coding-system
		(coding-system-get buffer-file-coding-system
				   'mime-charset)))
	   (show-paren-mode-save show-paren-mode)
	   (html (unwind-protect
		     (progn
		       (show-paren-mode 0)
		       (if (or mark-active (not transient-mark-mode) beg)
			   (let ((beg (or beg (region-beginning)))
				 (end (or end (region-end)))
				 (mark (if mark-active (mark))))
			     (if mark
				 (deactivate-mark))
			     (unwind-protect
				 (htmlize-region beg
						 end)
			       (if mark (set-mark mark))))
			 (htmlize-buffer (current-buffer))))
		   (show-paren-mode show-paren-mode-save))))
      html))

(provide 'mac-print)
