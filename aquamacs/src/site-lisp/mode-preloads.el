;; cache (relative) load path for edit-modes

(defun aquamacs-preload-add-load-path (dir max-depth)
  "Recursively find all subdirectories of current directory.
More precisely, this uses only the subdirectories whose names
start with letters or digits; it excludes any subdirectory named `RCS'
or `CVS', and any subdirectory that contains a file named `.nosearch'."
  (let (dirs
	attrs
	(pending (list (cons default-directory 0))))
    ;; This loop does a breadth-first tree walk on DIR's subtree,
    ;; putting each subdir into DIRS as its contents are examined.
    (while pending
      
      (let* ((this-entry (pop pending))
	     (this-dir (car this-entry))
	     (depth (cdr this-entry))
	     (contents (directory-files this-dir))
	     (default-directory this-dir)
	     (canonicalized (if (fboundp 'untranslated-canonical-name)
				(untranslated-canonical-name this-dir))))
	(push (car this-entry) dirs)
	;; The Windows version doesn't report meaningful inode
	;; numbers, so use the canonicalized absolute file name of the
	;; directory instead.
	(setq attrs (or canonicalized
			(nthcdr 10 (file-attributes this-dir))))
	(unless (member attrs normal-top-level-add-subdirs-inode-list)
	  (push attrs normal-top-level-add-subdirs-inode-list)
	  (dolist (file contents)
	    ;; The lower-case variants of RCS and CVS are for DOS/Windows.
	    (unless (member file '("." ".." "RCS" "CVS" "rcs" "cvs"))
	      (when (and (string-match "\\`[[:alnum:]]" file)
			 ;; Avoid doing a `stat' when it isn't necessary
			 ;; because that can cause trouble when an NFS server
			 ;; is down.
			 (not (string-match "\\.elc?\\'" file))
			 (file-directory-p file))
		(let ((expanded (expand-file-name file)))
		  (if (and (or (null max-depth) (<= depth max-depth))
			       ;; (file-exists-p (expand-file-name ".nosearch"
			       ;; 					expanded))
			       )
		    (setq pending (nconc pending (list (cons expanded (1+ depth)))))))))))))

    dirs))


;; we define this during preloading
(defvar aquamacs-preloaded-load-path nil)
(setq aquamacs-preloaded-load-path
      (let ((ddir (file-name-directory (or (locate-file "aquamacs/mode-preloads.el" load-path)
						 (locate-file "mode-preloads.el" load-path))))
	    (normal-top-level-add-subdirs-inode-list))
	(message "Caching directory %sedit-modes" ddir)
	(let ((default-directory ddir))
	  (append (mapcar (lambda (f) (file-relative-name f "../../"))
			  (aquamacs-preload-add-load-path "edit-modes" 1))
		  (mapcar (lambda (f) (file-relative-name f "../../"))
			  (aquamacs-preload-add-load-path "util" nil))))
	))
(message "... caching: %s" aquamacs-preloaded-load-path)

(load "aquamacs/smart-dnd") ;; Smart Drag&Drop

;; NXML

;; (unless (or (boundp 'nxml-version) (>= emacs-major-version 23))
;;   (load "rng-auto"))
 
(assq-set-equal "\\.\\(xml\\|xsl\\|rng\\|xhtml\\)" 
		'nxml-mode 'auto-mode-alist)




;; JDEE
;; in mode-preloads

(defun aquamacs-announce-jdee ()
  "Notify users of the JDEE plugin."
  (unless (boundp 'jde-jdk)
    (message "For the best Java editing environment, get the JDEE plugin at http://aquamacs.org."))
  (remove-hook 'jde-mode-hook 'aquamacs-announce-jdee))

(add-hook 'jde-mode-hook 'aquamacs-announce-jdee)




;; SLIME
;; in mode-preloads

(defun aquamacs-announce-slime ()
  "Notify users of the SLIME plugin."
  (unless (fboundp 'slime-setup)
    (message "For superior Lisp interaction, get the SLIME plugin at http://aquamacs.org."))
  (remove-hook 'lisp-mode-hook 'aquamacs-announce-slime))

(add-hook 'lisp-mode-hook 'aquamacs-announce-slime)



;;; HEADER LINES


;; we don't want header lines (tab uses them)
(aquamacs-set-defaults 
 '((Info-use-header-line nil)
   (slime-header-line-p nil)
   (erc-mode-line-format "%s %a. %n on %t (%m,%l) %o")
   (erc-header-line-format nil)))





;; 






(defun smart-dnd-html ()
   (smart-dnd-setup
    '(
      ("\\.gif\\'" . "<img src=\"%r\">\n")
      ("\\.jpg\\'" . "<img src=\"%r\">\n")
      ("\\.png\\'" . "<img src=\"%r\">\n")
      ("\\.css\\'" . "<link rel=\"stylesheet\" type=\"text/css\" href=\"%r\">\n" )
      ("\\.js\\'"  . "<script type=\"text/javascript\" src=\"%r\"></script>\n" )
      (".*" . "<a href=\"%r\">%f</a>\n")
      )))
(add-hook 'html-mode-hook 'smart-dnd-html)

;; Objective C

(defun objc-mode-buffer-check ()
  (and buffer-file-name
       (string-match "\\.m$" buffer-file-name)
       (save-restriction
	 (narrow-to-region (point-min)
			   (min (point-max)
				(+ (point-min) magic-mode-regexp-match-limit)))
	 (looking-at "\\(.\\|\n\\)*#\\(include\\|import\\|define\\)"))))

(setq magic-mode-alist
     (append '(("\\(.\\|\n\\)*\n@\\(implementation\\|interface\\|protocol\\)" . objc-mode)
	       (objc-mode-buffer-check . objc-mode))
	   magic-mode-alist))

(assq-set-equal "\\.org\\'" 'org-mode 'auto-mode-alist) 
(aquamacs-set-defaults 
 '((org-support-shift-select t)))

;; ---------------------------------------------------------
;; PERL EDITING  

(autoload 'cperl-mode "cperl-mode" "major mode for editing Perl source." t)
(assq-set-equal "\\.\\([pP]\\([Llm]\\|erl\\|od\\)\\|al\\)\\'"  
		'cperl-mode 'auto-mode-alist)
(assq-set-equal "perl" 'cperl-mode 'interpreter-mode-alist)
(assq-set-equal "perl5" 'cperl-mode 'interpreter-mode-alist)
(assq-set-equal "miniperl" 'cperl-mode 'interpreter-mode-alist)

(aquamacs-set-defaults 
 '((cperl-invalid-face nil)
   (cperl-highlight-variables-indiscriminately t)))

;; C-Mode
(defun smart-dnd-c () (smart-dnd-setup '(("\\.h\\'" . "#include <%f>"))))
(add-hook 'c-mode-common-hook 'smart-dnd-c)
(setq auto-mode-alist
	(append
	 '(("\\.cp\\'"		. c++-mode)    ;; old Mac c++ code
          )
	 auto-mode-alist))

(add-to-list (quote interpreter-mode-alist) (quote ("jython" . jython-mode)))



(autoload (quote jython-mode) "python-mode"
  "Major mode for editing Jython/Jython files." t)


