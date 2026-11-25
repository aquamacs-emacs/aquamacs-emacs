;;; packages.el --- Third-party packages bundled with Aquamacs  -*- lexical-binding: t -*-

;; Each directory under aquamacs/packages/ is a squashed git subtree of
;; the package's upstream source, imported at a release commit.  At
;; build time, aquamacs/build/install-packages.el turns each one into
;; an ELPA-style package in Aquamacs.app/Contents/Resources/site-lisp/elpa/,
;; where package.el finds it through `package-directory-list'.  Users
;; can install newer versions from the package archives as usual.
;;
;; Entry format: (NAME :url URL :branch BRANCH [:lisp-dir DIR] :doc (TEXI-FILE ...))
;;   NAME    package name; also the subtree directory and the main file NAME.el
;;   :lisp-dir  subdirectory holding the Lisp files (and NAME.el); its
;;           contents go at the top level of the package, as in ELPA
;;   :url    repository the subtree is imported from
;;   :branch branch there (the imported commit is recorded in the
;;           squash commit's "git-subtree-split:" line)
;;   :doc    Texinfo manuals to build into info files, as in ELPA's recipe
;;
;; To update a package:
;;   git fetch URL BRANCH
;;   git subtree pull --squash --prefix=aquamacs/packages/NAME URL COMMIT
;; then follow the package's notes (e.g. regenerating files for AUCTeX).

(auctex :url "https://git.savannah.gnu.org/git/emacs/elpa.git"
        :branch "externals/auctex"
        :doc ("doc/auctex.texi" "doc/preview-latex.texi"))

(ess :url "https://git.savannah.gnu.org/git/emacs/elpa.git"
     :branch "externals/ess"
     :lisp-dir "lisp"
     :doc ("doc/ess.texi"))
