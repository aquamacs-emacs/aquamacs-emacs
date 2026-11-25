;;; install-packages.el --- Install bundled packages into the app  -*- lexical-binding: t -*-

;; Usage (run by `make install-aquamacs' with the newly built Aquamacs):
;;   Aquamacs -Q --batch -l install-packages.el PACKAGES-DIR DEST-DIR
;;
;; PACKAGES-DIR is aquamacs/packages (sources plus packages.el).
;; DEST-DIR is Aquamacs.app/Contents/Resources/site-lisp/elpa.
;;
;; For each entry in PACKAGES-DIR/packages.el, build an ELPA-style
;; package tar from the source directory (leaving out what the
;; package's .elpaignore and the :ignored-files of its entry list,
;; moving the contents of :lisp-dir to the top level as ELPA does,
;; adding NAME-pkg.el and the info manuals),
;; then install it with `package-install-file', which
;; generates the autoloads and byte-compiles, as for a package
;; downloaded from an archive.  Any error makes Emacs exit non-zero.

(require 'package)
(require 'lisp-mnt)

(defun aquamacs-pkg--run (program &rest args)
  "Run PROGRAM with ARGS; signal an error if it fails."
  (let ((status (apply #'call-process program nil
                       '(:file "/dev/stderr") nil args)))
    (unless (eql status 0)
      (error "%s %s failed with status %s"
             program (mapconcat #'identity args " ") status))))

(defun aquamacs-pkg--program (name)
  (or (executable-find name) (error "Program not found: %s" name)))

(defun aquamacs-pkg--entries (dir &optional except)
  "Top-level entries of DIR as \"./NAME\", leaving out the names in EXCEPT."
  (mapcar (lambda (f) (concat "./" f))
          (seq-difference (directory-files
                           dir nil directory-files-no-dot-files-regexp)
                          except)))

(defun aquamacs-pkg--build-tar (name src lisp-dir ignored doc-files tmp)
  "Build NAME's package tar from SRC in directory TMP.
If LISP-DIR is non-nil, its contents go at the top level of the
package instead of SRC/LISP-DIR, as in ELPA's tarballs.  IGNORED is
a file name or a list of them: top-level entries of SRC to leave out
\(ELPA's :ignored-files).
Return (TAR . FILES), FILES being the other temporary files created."
  (setq ignored (ensure-list ignored))
  (dolist (f ignored)
    (when (string-search "/" f)
      (error "%s: only top-level :ignored-files are supported: %s" name f)))
  (let* ((lisp-src (if lisp-dir
                       (file-name-as-directory (expand-file-name lisp-dir src))
                     src))
         (main (expand-file-name (format "%s.el" name) lisp-src))
         (desc (with-temp-buffer
                 (insert-file-contents main)
                 (package-buffer-info)))
         (full (package-desc-full-name desc))
         (pkg-file (expand-file-name (format "%s-pkg.el" name) tmp))
         (tar (expand-file-name (format "%s.tar" full) tmp))
         (created (list pkg-file))
         (makeinfo (aquamacs-pkg--program "makeinfo"))
         (install-info (aquamacs-pkg--program "install-info")))
    (package-generate-description-file desc pkg-file)
    (dolist (texi doc-files)
      ;; Run makeinfo in the manual's directory, as ELPA does: @include
      ;; resolves names starting with "../" against the current directory.
      (let ((info (expand-file-name
                   (concat (file-name-base texi) ".info") tmp))
            (default-directory (file-name-directory
                                (expand-file-name texi src))))
        (aquamacs-pkg--run makeinfo "--no-split"
                           "-o" info (file-name-nondirectory texi))
        (aquamacs-pkg--run install-info
                           (concat "--info-dir=" tmp) info)
        (push info created)))
    (when doc-files (push (expand-file-name "dir" tmp) created))
    ;; One tar from up to three roots: the Lisp directory, the rest of
    ;; the source tree and the generated files, all under FULL/.
    ;; bsdtar applies -X and -s to each.
    (let ((ignore (expand-file-name ".elpaignore" src))
          (default-directory src))
      (apply #'aquamacs-pkg--run "/usr/bin/tar"
             `("-c" "--format" "ustar" "--no-xattrs" "--no-mac-metadata"
               "-f" ,tar
               ,@(and (file-exists-p ignore) (list "-X" ignore))
               "--exclude" ".git*" "--exclude" "*.elc" "--exclude" "*~"
               "-s" ,(format ",^\\./,%s/," full)
               ;; Name the top-level entries rather than ".", so that the
               ;; tar has no "." entry: package.el takes the package
               ;; directory from the first entry's name.
               ,@(and lisp-dir
                      `("-C" ,lisp-src ,@(aquamacs-pkg--entries lisp-src)))
               "-C" ,src ,@(aquamacs-pkg--entries
                            src (if lisp-dir
                                    (cons (directory-file-name lisp-dir) ignored)
                                  ignored))
               "-C" ,tmp ,@(mapcar (lambda (f) (concat "./" (file-name-nondirectory f)))
                                   created))))
    (cons tar created)))

(defun aquamacs-pkg-install-all (packages-dir dest)
  (let* ((manifest (with-temp-buffer
                     (insert-file-contents
                      (expand-file-name "packages.el" packages-dir))
                     (goto-char (point-min))
                     (let (entries form)
                       (while (setq form (ignore-errors (read (current-buffer))))
                         (push form entries))
                       (nreverse entries))))
         (package-user-dir dest)
         (package-directory-list nil)
         (package-archives nil)
         (package-check-signature nil))
    ;; Don't record anything in the (nonexistent) init file.
    (advice-add 'package--save-selected-packages :override #'ignore)
    (make-directory dest t)
    (package-initialize)
    (dolist (entry manifest)
      (let* ((name (symbol-name (car entry)))
             (src (file-name-as-directory (expand-file-name name packages-dir)))
             (tmp (make-temp-file "aquamacs-pkg-" t))
             (result (aquamacs-pkg--build-tar
                      name src (plist-get (cdr entry) :lisp-dir)
                      (plist-get (cdr entry) :ignored-files)
                      (plist-get (cdr entry) :doc) tmp)))
        (message "Installing bundled package %s from %s" name (car result))
        (package-install-file (car result))
        ;; Clean up: named files, then the (now empty) directory.
        (delete-file (car result))
        (dolist (f (cdr result)) (delete-file f))
        (delete-directory tmp)))))

(when noninteractive
  (let ((args command-line-args-left))
    (setq command-line-args-left nil)
    (unless (= (length args) 2)
      (error "Usage: install-packages.el PACKAGES-DIR DEST-DIR"))
    (aquamacs-pkg-install-all (expand-file-name (nth 0 args))
                              (expand-file-name (nth 1 args)))))

;;; install-packages.el ends here
