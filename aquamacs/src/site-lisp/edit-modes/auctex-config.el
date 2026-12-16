;; configuration for AUCTeX on OS X  -*- lexical-binding: nil -*-

;; Maintainer: David Reitter
;; originally authored by Kevin Walzer
;; Keywords: auctex

;; This file is part of Aquamacs Emacs
;; http://www.aquamacs.org/


;; Aquamacs Emacs is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; Aquamacs Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with Aquamacs Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 59 Temple Place - Suite 330,
;; Boston, MA 02111-1307, USA.

;; Copyright (C) 2005, Kevin Walzer
;; Copyright (C) 2008, 2009, 2015, David Reitter


;; set the PATH to typical locations for TeX stuff

(mapc (lambda (path)
	(setenv "PATH"
		(concat (getenv "PATH") ":" path))

	(add-to-list 'exec-path path 'append))
      (append
       ; prefer TeXLive installation
       '("/usr/texbin")
       '("/Library/TeX/texbin")
       ; in case /usr/texbin is missing
       (reverse (sort (file-expand-wildcards
		       "/usr/local/texlive/20*/bin")
		      'string<))
       ; over older teTex.
       (reverse (sort (file-expand-wildcards
		       "/usr/local/teTeX/bin/*-apple-darwin-current")
		      'string<))))

;; AUCTeX itself is bundled as a package (aquamacs/packages/auctex,
;; installed in Contents/Resources/site-lisp/elpa) and set up by
;; package.el before this file is loaded.  A newer AUCTeX installed by
;; the user from ELPA takes its place.  This file only holds Aquamacs
;; defaults and additions.

(aquamacs-set-defaults '(
			 ( TeX-parse-self t)
			 ( TeX-master t) ;; set default
			 ( reftex-plug-into-AUCTeX t)
			 ( reftex-save-parse-info t)
			 ( reftex-use-multiple-selection-buffers t)
			 ( bib-highlight-mouse-t nil)
			 ( bib-cite-use-reftex-view-crossref t)))

(autoload 'bib-cite-minor-mode "bib-cite")
(autoload 'turn-on-bib-cite "bib-cite")
; only load if ghostscript is installed


; (aquamacs-latex-find-style-file-paths)
;; (defun aquamacs-latex-find-style-file-paths ()
;;   "Find TeXLive distribution path."
;;   (let ((latex-executable
;; 	 ;; find out the selected TeXlive distribution
;; 	 ;; or another distribution that has a texmf directory
;; 	 (with-temp-buffer
;; 	   (shell-command "which latex " t)
;; 	   (if (string-match "^no " (buffer-string))
;; 	       (message
;; 		"No latex binary found.")
;; 	     (buffer-substring (point-min) (max 0 (- (point-max) (if (eq (char-before (point-max)) 10) 1 0))))))))

;;     ;; how does one print the search path from tex?
;;     (let ((path (file-name-directory (file-truename latex-executable)))
;; 	  (count 0 ))
;;       (while (and (file-exists-p path)
;; 		  (not (equal path "/"))
;; 		  (< count 5)
;; 		  (not (or (file-directory-p (concat path "/texmf" ))
;; 			   (file-directory-p (concat path "/share/texmf" )))))
;; 	(file-truename latex-executable)
;; 	(setq count (1+ count))
;; 	(setq path (file-truename (concat path "/.."))))
;;       (apply #'nconc
;; 	     (mapcar
;; 	      (lambda (file)
;; 		(if (and (> (length file) 1) (file-exists-p file))
;; 		    (list file)))
;; 	      (append (list (concat path "/texmf/tex")
;; 			    (concat path "/texmf-dist/tex")
;; 			    (concat path "/share/texmf/tex") ; used in older teTeX
;; 			    (concat path "/share/texmf.os/tex")
;; 			    (concat path "/share/texmf.local/tex")
;; 			    "/usr/local/texlive/texmf-local/tex"
;; 			    "~/Library/texmf/tex/")
;; 		      (split-string (getenv "TEXINPUTS") ":")
;; 		      ))))))

(defvar LaTeX-mode-hook nil) ;; make sure it's defined

(add-hook 'LaTeX-mode-hook 'turn-on-reftex)
(add-hook 'LaTeX-mode-hook 'turn-on-bib-cite)
(add-hook 'LaTeX-mode-hook (lambda () (TeX-fold-mode t)))
(add-hook 'TeX-mode-hook 'aquamacs-latex-viewer-support 'append) ;; load reftex first

(aquamacs-set-defaults `((LaTeX-mode-hook ,LaTeX-mode-hook)
			 (TeX-mode-hook ,TeX-mode-hook)))

;; this is much slower
;; (defun fln (&optional buffer-pos)
;;   (unless buffer-pos (setq buffer-pos (point)))
;;   (save-excursion
;;     (goto-char 0)
;;     (let ((count 0))
;;       (while (search-forward "\n" buffer-pos t)
;;         (if (get-text-property (match-beginning 0) 'hard)
;; 	    (setq count (1+ count))))
;;       count)))


(defun aquamacs-latex-crossref (ev)
  "Cross-reference in LaTeX.
Jump to definition of reference clicked on, or, if
no reference is found, execute the LaTeX View command."
  (interactive "e")
  (save-excursion
    (mouse-set-point ev)
    (condition-case nil
	(let ((aquamacs-ring-bell-on-error-flag nil))
	  (reftex-view-crossref current-prefix-arg))
      (error
       (TeX-command  "View" 'TeX-master-file)))
    nil))

(defun aquamacs-skim-running-p ()
  (ignore-errors
    (> (string-to-number
	(with-temp-buffer
	  (shell-command "ps ax | grep --count -e '[Ss]kim.app'" t)
	  (buffer-string)))
       0)))

(defvar aquamacs-skim-timer nil)

(defvar aquamacs-skim-show-info-message t)

(defun aquamacs-check-for-skim ()
"Show help message if Skim.app is running."
  (and (memq major-mode '(LaTeX-mode latex-mode)) (boundp 'TeX-PDF-mode) TeX-PDF-mode
       (file-readable-p (expand-file-name
			 (TeX-master-file (TeX-output-extension))
			 (and buffer-file-name
			      (file-name-directory buffer-file-name))))
     ;; check for running
     (aquamacs-skim-running-p)
     (cancel-timer aquamacs-skim-timer)
     aquamacs-skim-show-info-message
     (message
      (substitute-command-keys
       (format
	"Skim detected. Use \\[aquamacs-latex-crossref]%s to jump to the PDF and back."
	(if (eq 'control mac-emulate-three-button-mouse)
	    " (Shift-Apple-Click)" ""))))))


;; (defun turn-on-TeX-source-correlate-mode ()
;;   "Turn on `TeX-source-correlate-mode'.
;; Note: this is a global minor mode."
;;   (interactive)
;;   (TeX-source-correlate-mode t))

;; (defun turn-off-TeX-source-correlate-mode ()
;;   "Turn off `TeX-source-correlate-mode'.
;; Note: this is a global minor mode."
;;   (interactive)
;;   (TeX-source-correlate-mode nil))

(defvar aquamacs-latex-server-note-shown nil
  "Non-nil once the note about another instance's server has been shown.")

(defun aquamacs-latex-viewer-support ()
  "Support for Skim as LaTeX viewer if present."
  (add-to-list 'TeX-command-list
	     '("Jump to PDF"
	       "%V" TeX-run-discard-or-function nil t :help "Run Viewer") 'append)

  (and (boundp 'reftex-mode-map) reftex-mode-map
       (define-key reftex-mode-map [(shift mouse-2)] nil))

  (and (boundp 'LaTeX-mode-map) LaTeX-mode-map
       (define-key LaTeX-mode-map [(shift mouse-2)]
	 'aquamacs-latex-crossref))
  (unless aquamacs-skim-timer ;; just once per session
    (setq aquamacs-skim-timer
	  (run-with-idle-timer 30 t 'aquamacs-check-for-skim)))
  (TeX-source-correlate-mode 1) ;; FIXME: this is a global mode.  Should start in auctex.el?
  ;; This may start a latex process to determine whether to use synctex.
  ;; Start the server so emacsclient (and Skim's jump to source) work.
  ;; Don't take it over from another running Emacs: `server-start'
  ;; itself removes a stale socket left by an Emacs that crashed.
  (cond ((or server-process (not (eq (server-running-p) t)))
         (unless server-process (server-start)))
        ((not aquamacs-latex-server-note-shown)
         (setq aquamacs-latex-server-note-shown t)
         (message "Another Aquamacs is running the Emacs server; \
Skim's jump to source will open files there"))))

(require 'server)

(aquamacs-set-defaults
 '((TeX-view-program-list
    (("Preview" "open -a Preview.app %o")
     ;;       ("Skim"  "/Applications/Skim.app/Contents/SharedSupport/displayline -b %n %o %b")
     ;;       ("Skim"   "%(Ad)/Contents/MacOS/bin/displayline -b %n %o %b")
     ("Skim" "(lambda () (aquamacs-call-viewer %n \"%b\"))")))
   (TeX-view-predicate-list
    ((output-pdf-skim-running
      (and (string-match "pdf" (TeX-output-extension))
	   (aquamacs-skim-running-p)))))
   (TeX-view-program-selection
    ((output-dvi "open")
     (output-pdf-skim-running "Skim") ; prefer Skim if running
     (output-pdf "open")
     (output-html "open")))

   ;; (LaTeX-command "latex --file-line-error -synctex=1")
   ;; Directories containing the sites TeX macro files and style files
   ;; AucTeX defines its own (TeX-macro-global), which serves the same function
   ;; (TeX-macro-global ,(aquamacs-latex-find-style-file-paths))

;; for TeX-command-list
;; ("XɘLaTeX" "xelatex \"%(mode)\\input{%t}\""
;;      TeX-run-TeX nil (latex-mode context-mode))

; no XDVI on the Mac
; we just use 'open'
; This TeXniscope support requires the option to be specified
; it's unclear whether this should stay that way
   ;; (TeX-output-view-style
   ;;  (("^dvi$" "^xdvi$" "open-x11 %(o?)xdvi %dS %d")  ; %(o?) is 'o' if Omega mode
   ;;   ("^dvi$" "^TeXniscope$" "open -a TeXniscope.app %o")
   ;;   ("^pdf$" "." "open %o")
   ;;   ("^html?$" "." "open %o"))
   ;;  )
   ))


; (setq aquamacs-tex-pdf-viewer "Skim")
(defvar aquamacs-tex-pdf-viewer "Skim"
  "External viewer for `aquamacs-call-viewer' and `aquamacs-latex-crossref'.")
(defvar aquamacs-skim-show-reading-bar t
  "Show Skim's `reading bar' when syncronizing LaTeX/PDF files.
This will increase visibility.
Set to t to unconditionally show it.  Set to nil to never show it.
Otherwise, leave it to Skim.")

(defun aquamacs-call-viewer (line source)
  "Display current output file as PDF at LINE (as in file SOURCE).
Calls `aquamacs-tex-pdf-viewer' to display the PDF file using the
Skim AppleScript protocol."
  (let* ((full-file-name
          (expand-file-name
           ;; as in TeX-view
           ;; C-c C-c view uses %o (from TeX-expand-list), which
           ;; is the same.
           (TeX-active-master (TeX-output-extension))
           default-directory))
         (full-source-name
          (expand-file-name
           source ;; this is relative to the master
           (file-name-directory full-file-name))))
    (do-applescript
     (format
      "
 set theSink to POSIX file \"%s\"
 set theSource to POSIX file \"%s\"
 tell application \"%s\"
     activate
     open theSink
     tell front document to go to TeX line %d from theSource%s
  end tell
"
      full-file-name full-source-name aquamacs-tex-pdf-viewer line
      ;; do not say "showing reading bar false" so users can override in future
      (cond ((eq t aquamacs-skim-show-reading-bar)
	     " with showing reading bar")
	    ((eq nil aquamacs-skim-show-reading-bar)
	     " without showing reading bar")
	    (t ""))))))

(if (boundp 'aquamacs-default-toolbarx-meaning-alist) ;; not on TTY
    (aquamacs-set-defaults
     '((TeX-PDF-mode t)
       ;; Toolbar business
       (TeX-bar-TeX-all-button-alists
	(TeX-bar-TeX-button-alist aquamacs-default-toolbarx-meaning-alist))
       (TeX-bar-LaTeX-all-button-alists
	(TeX-bar-LaTeX-button-alist aquamacs-default-toolbarx-meaning-alist))
       (TeX-bar-TeX-buttons
	(open-file save-buffer write-file [separator nil] cut copy paste undo
		   [separator nil]   tex next-error view bibtex))
       (TeX-bar-LaTeX-buttons
	(open-file save-buffer write-file [separator nil] cut copy paste undo
		   [separator nil]   latex next-error view bibtex)))))

(setq preview-tb-icon-specs
  `((:type tiff :file ,(concat data-directory "images/" "prvtex24.tiff"))))

;;; preview-latex additions (formerly edits in the bundled preview.el)

(aquamacs-set-defaults '((preview-auto-cache-preamble t)))

(defun aquamacs-preview-inherited-face-attribute (face attribute &optional inherit)
  "Like `preview-inherited-face-attribute', respecting `face-remapping-alist'.
Aquamacs's per-mode faces (`aquamacs-autoface-mode') remap the
default face to another face, which `face-attribute' ignores, so
previews would otherwise be sized for the wrong font.  Only
remappings to a single face are followed."
  (let ((remap (lambda (f)
                 (let ((to (cdr (assq f face-remapping-alist))))
                   (if (and to (symbolp to)) to f)))))
    (face-attribute (funcall remap face) attribute nil
                    (if (symbolp inherit) (funcall remap inherit) inherit))))

;; Sharp previews on Retina screens: render bitmap previews at twice
;; the resolution and display them at half size with the standard
;; `:scale' image property.  SVG previews are left alone; Emacs already
;; renders SVG at the screen's backing scale.
(defvar aquamacs-preview-resolution-factor 2
  "Factor by which preview bitmaps are rendered larger, then scaled down.")

(defun aquamacs-preview-get-dpi (dpi)
  "Filter for `preview-get-dpi': multiply DPI by the resolution factor."
  (cons (* aquamacs-preview-resolution-factor (car dpi))
        (* aquamacs-preview-resolution-factor (cdr dpi))))

(defun aquamacs-preview-scale-image (image type)
  "Add `:scale' to IMAGE, an image spec of TYPE, unless TYPE is svg."
  (if (and (eq (car-safe image) 'image) (not (eq type 'svg))
           (not (plist-member (cdr image) :scale)))
      (append image (list :scale (/ 1.0 aquamacs-preview-resolution-factor)))
    image))

(defun aquamacs-preview-create-icon (icon)
  "Filter for `preview-create-icon'; ICON is (IMAGE FILE TYPE ASCENT BORDER)."
  (cons (aquamacs-preview-scale-image (car icon) (nth 2 icon)) (cdr icon)))

(defun aquamacs-preview-import-image (orig image)
  "Around advice for `preview-import-image' (previews restored from saved state)."
  (let ((result (funcall orig image)))
    (if (and (consp image) (not (eq (car image) 'image)))
        (aquamacs-preview-scale-image result (nth 1 image))
      result)))

;; Previews made with Ghostscript (the default in PDF mode) fail
;; without it.  Say so clearly instead of failing with a process error.
(defvar preview-image-type)
(defvar preview-gs-command)
(defun aquamacs-preview-check-ghostscript (&rest _)
  "Signal a clear error if previews need Ghostscript and it isn't installed."
  (unless (eq preview-image-type 'dvi*)
    (let ((program (if (or (null preview-gs-command)
                           (string= (file-name-base preview-gs-command) "rungs"))
                       "gs"
                     preview-gs-command)))
      (unless (executable-find program)
        (user-error "Previews need Ghostscript (`%s'), which was not found. \
Install it with MacTeX or with Homebrew (brew install ghostscript)"
                    program)))))

(with-eval-after-load 'preview
  (advice-add 'preview-inherited-face-attribute :override
              #'aquamacs-preview-inherited-face-attribute)
  (advice-add 'preview-get-dpi :filter-return #'aquamacs-preview-get-dpi)
  (advice-add 'preview-create-icon :filter-return #'aquamacs-preview-create-icon)
  (advice-add 'preview-import-image :around #'aquamacs-preview-import-image)
  (advice-add 'preview-generate-preview :before
              #'aquamacs-preview-check-ghostscript))

(provide 'auctex-config)
