;;; aquamacs-paths-tests.el --- Tests for migrating user files  -*- lexical-binding: t; -*-

;; Tests for `aquamacs-migrate-user-files' (osx_defaults.el).  They
;; work on temporary directories only and run in batch mode too:
;;   Aquamacs --batch -l ert -l aquamacs-paths-tests.el \
;;     -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'osx_defaults)

(defmacro aquamacs-paths-test--with-dirs (spec &rest body)
  "Run BODY with a temporary root holding the directories in SPEC.
SPEC is a list of (VAR NAME) bindings; each VAR is bound to the
directory NAME (with a trailing slash) inside the root.  The
directories are not created.  The root is deleted afterwards."
  (declare (indent 1))
  (let ((root (make-symbol "root")))
    `(let* ((,root (make-temp-file "aquamacs-paths-test" t))
            ,@(mapcar (lambda (b)
                        `(,(car b) (file-name-as-directory
                                    (expand-file-name ,(cadr b) ,root))))
                      spec))
       (unwind-protect
           (progn ,@body)
         (delete-directory ,root t)))))

(defun aquamacs-paths-test--make (dir &rest files)
  "Create FILES (relative names) under DIR, each containing its name."
  (dolist (f files)
    (let ((path (expand-file-name f dir)))
      (make-directory (file-name-directory path) t)
      (write-region f nil path nil 'silent))))

(defun aquamacs-paths-test--contents (file)
  "Return FILE's contents, or nil if it doesn't exist."
  (when (file-exists-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (buffer-string))))

(defun aquamacs-paths-test--migrate (&rest args)
  "Call `aquamacs-migrate-user-files' with ARGS, silently."
  (let ((inhibit-message t))
    (apply #'aquamacs-migrate-user-files args)))

(ert-deftest aquamacs-paths-alpha-layout ()
  "An alpha folder is split into configuration and state."
  (aquamacs-paths-test--with-dirs ((old "old") (prefs "prefs") (app "app"))
    (aquamacs-paths-test--make
     old "Preferences.el" "customizations.el" "Abbreviations" "my-lisp.el"
     "lisp/mine.el" "Recent Files.el" "minibuffer-history.el" "places.el"
     "frame-positions.el" ".id" "SessionDesktop.el" ".emacs.desktop"
     "emacs-desktop" "auto-save-list/.saves-1" "EDE/x"
     "Packages/init.el" "Packages/early-init.el" "Packages/bookmarks"
     "Packages/elpa/foo-1.0/foo.el" "Packages/transient/history.el"
     "Packages/snippets/org-mode/x")
    (aquamacs-paths-test--migrate old prefs app)
    (dolist (f '("Preferences.el" "customizations.el" "Abbreviations"
                 "my-lisp.el" "lisp/mine.el"))
      (should (equal (aquamacs-paths-test--contents (expand-file-name f prefs)) f)))
    (dolist (f '("init.el" "early-init.el" "bookmarks"))
      (should (equal (aquamacs-paths-test--contents (expand-file-name f prefs))
                     (concat "Packages/" f))))
    (dolist (f '("Recent Files.el" "minibuffer-history.el" "places.el"
                 "frame-positions.el" ".id" "SessionDesktop.el" ".emacs.desktop"
                 "emacs-desktop" "auto-save-list/.saves-1" "EDE/x"))
      (should (equal (aquamacs-paths-test--contents (expand-file-name f app)) f)))
    (dolist (f '("elpa/foo-1.0/foo.el" "transient/history.el" "snippets/org-mode/x"))
      (should (equal (aquamacs-paths-test--contents (expand-file-name f app))
                     (concat "Packages/" f))))
    ;; Nothing ends up in the wrong place.
    (should-not (file-exists-p (expand-file-name "Packages" prefs)))
    (should-not (file-exists-p (expand-file-name "Packages" app)))
    (should-not (file-exists-p (expand-file-name "Recent Files.el" prefs)))
    (should-not (file-exists-p (expand-file-name "Preferences.el" app)))
    (should-not (file-exists-p (expand-file-name "init.el" app)))))

(ert-deftest aquamacs-paths-skipped ()
  "The native-compilation cache, dead folders and stray caches are not copied."
  (aquamacs-paths-test--with-dirs ((old "old") (prefs "prefs") (app "app"))
    (aquamacs-paths-test--make
     old "Preferences.el" "Temporary Files/x" "Packages/eln-cache/x.eln"
     "Packages/.nosearch" "Packages.cache/x")
    (aquamacs-paths-test--migrate old prefs app)
    (should (file-exists-p (expand-file-name "Preferences.el" prefs)))
    (should-not (file-exists-p (expand-file-name "Temporary Files" prefs)))
    (should-not (file-exists-p (expand-file-name "Packages.cache" prefs)))
    (should-not (file-exists-p (expand-file-name "Packages.cache" app)))
    (should-not (file-exists-p (expand-file-name "eln-cache" app)))
    (should-not (file-exists-p (expand-file-name ".nosearch" app)))))

(ert-deftest aquamacs-paths-skip-packages ()
  "With SKIP-PACKAGES (Aquamacs 3.6), installed packages are left behind."
  (aquamacs-paths-test--with-dirs ((old "old") (prefs "prefs") (app "app"))
    (aquamacs-paths-test--make
     old "Preferences.el" "Packages/elpa/foo-1.0/foo.elc" "Packages/bookmarks"
     "Packages/url/cookies")
    (aquamacs-paths-test--migrate old prefs app t)
    (should-not (file-exists-p (expand-file-name "elpa" app)))
    (should (file-exists-p (expand-file-name "bookmarks" prefs)))
    (should (file-exists-p (expand-file-name "url/cookies" app)))))

(ert-deftest aquamacs-paths-stray-top-level-elpa ()
  "A top-level elpa left by an early alpha goes to Application Support,
but doesn't replace the one from Packages."
  (aquamacs-paths-test--with-dirs ((old "old") (prefs "prefs") (app "app"))
    (aquamacs-paths-test--make old "elpa/stray-1.0/stray.el")
    (aquamacs-paths-test--migrate old prefs app)
    (should (file-exists-p (expand-file-name "elpa/stray-1.0/stray.el" app)))
    (should-not (file-exists-p (expand-file-name "elpa" prefs))))
  (aquamacs-paths-test--with-dirs ((old "old") (prefs "prefs") (app "app"))
    (aquamacs-paths-test--make
     old "elpa/stray-1.0/stray.el" "Packages/elpa/good-1.0/good.el")
    (aquamacs-paths-test--migrate old prefs app)
    (should (file-exists-p (expand-file-name "elpa/good-1.0/good.el" app)))
    (should-not (file-exists-p (expand-file-name "elpa/stray-1.0" app)))))

(ert-deftest aquamacs-paths-no-overwrite ()
  "Files already in the target folders are kept; the source is unchanged."
  (aquamacs-paths-test--with-dirs ((old "old") (prefs "prefs") (app "app"))
    (aquamacs-paths-test--make old "customizations.el" "places.el" "Packages/bookmarks")
    (aquamacs-paths-test--make prefs "bookmarks")
    (aquamacs-paths-test--make app "places.el")
    (write-region "new" nil (expand-file-name "bookmarks" prefs) nil 'silent)
    (write-region "new" nil (expand-file-name "places.el" app) nil 'silent)
    (aquamacs-paths-test--migrate old prefs app)
    (should (equal (aquamacs-paths-test--contents (expand-file-name "bookmarks" prefs)) "new"))
    (should (equal (aquamacs-paths-test--contents (expand-file-name "places.el" app)) "new"))
    (should (file-exists-p (expand-file-name "customizations.el" prefs)))
    (dolist (f '("customizations.el" "places.el" "Packages/bookmarks"))
      (should (equal (aquamacs-paths-test--contents (expand-file-name f old)) f)))))

(ert-deftest aquamacs-paths-scratch-buffer ()
  "The saved scratch buffer comes from the old Application Support folder."
  (aquamacs-paths-test--with-dirs ((old "old") (prefs "prefs") (app "app")
                                   (old-app "old-app"))
    (aquamacs-paths-test--make old "Preferences.el")
    (aquamacs-paths-test--make old-app "scratch buffer" "Temporary Files/x")
    (aquamacs-paths-test--migrate old prefs app nil old-app)
    (should (equal (aquamacs-paths-test--contents (expand-file-name "scratch buffer" app))
                   "scratch buffer"))
    (should-not (file-exists-p (expand-file-name "Temporary Files" app))))
  ;; No old Application Support folder: no error.
  (aquamacs-paths-test--with-dirs ((old "old") (prefs "prefs") (app "app")
                                   (old-app "old-app"))
    (aquamacs-paths-test--make old "Preferences.el")
    (aquamacs-paths-test--migrate old prefs app nil old-app)
    (should-not (file-exists-p (expand-file-name "scratch buffer" app)))))

(ert-deftest aquamacs-paths-which-source ()
  "The newest earlier folder wins; only it contributes packages;
nothing is copied when Preferences.el already exists or no earlier
folder exists."
  (aquamacs-paths-test--with-dirs ((alpha "alpha") (v36 "v36") (prefs "prefs")
                                   (app "app") (old-app "old-app"))
    (let* ((aquamacs-preferences-directory prefs)
           (aquamacs-application-support-directory app)
           (aquamacs-previous-application-support-directory old-app)
           (aquamacs-previous-preferences-directories (list alpha v36))
           (user-emacs-directory app)
           (mail-default-directory (expand-file-name "Auto-Save/" app))
           (noninteractive t)
           (inhibit-message t))
      ;; Neither: no error, only the folders are created.
      (aquamacs-create-preferences-dirs)
      (should (file-directory-p prefs))
      (should-not (file-exists-p (expand-file-name "Preferences.el" prefs)))
      ;; 3.6 only: its packages are skipped.
      (aquamacs-paths-test--make v36 "Preferences.el" "Packages/elpa/old-1/old.elc")
      (aquamacs-create-preferences-dirs)
      (should (equal (aquamacs-paths-test--contents
                      (expand-file-name "Preferences.el" prefs))
                     "Preferences.el"))
      (should-not (file-exists-p (expand-file-name "elpa" app)))
      ;; Preferences.el exists now: a later alpha folder is not copied.
      (aquamacs-paths-test--make alpha "customizations.el")
      (aquamacs-create-preferences-dirs)
      (should-not (file-exists-p (expand-file-name "customizations.el" prefs)))
      ;; Fresh target, both present: the alpha wins, with its packages.
      (delete-directory prefs t)
      (delete-directory app t)
      (aquamacs-paths-test--make alpha "Preferences.el" "Packages/elpa/new-1/new.el")
      (write-region "alpha" nil (expand-file-name "Preferences.el" alpha) nil 'silent)
      (aquamacs-create-preferences-dirs)
      (should (equal (aquamacs-paths-test--contents
                      (expand-file-name "Preferences.el" prefs))
                     "alpha"))
      (should (file-exists-p (expand-file-name "customizations.el" prefs)))
      (should (file-exists-p (expand-file-name "elpa/new-1/new.el" app))))))

(provide 'aquamacs-paths-tests)
;;; aquamacs-paths-tests.el ends here
