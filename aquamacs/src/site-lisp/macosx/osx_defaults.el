;; Aquamacs Emacs OS X defaults  -*- lexical-binding: nil -*-
;; these defaults attempt to turn Emacs into a nice application for
;; Mac OS X that adheres to at least some of the user interface
;; standards on the Mac
;;
;; This is the MacOSX-specific configuration file.
;;
;; Author: David Reitter, david.reitter@gmail.com
;; Maintainer: David Reitter
;; Keywords: aquamacs

;; This file is part of Aquamacs Emacs
;; http://aquamacs.org/

;; Aquamacs Emacs is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; Aquamacs Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 59 Temple Place - Suite 330,
;; Boston, MA 02111-1307, USA.

;; Copyright (C) 2005, 2006,2007,2008,2010,2014,2018
;; David Reitter


; remaining issues

; we need to go through Quartz / Carbon to print

; this file needs cleaning up!
; move menu stuff to extra package

(eval-when-compile
  (require 'aquamacs-macros))

(defvar aquamacs-preferences-directory
  (file-name-as-directory
   (or (getenv "AQUAMACS_PREFERENCES_DIR")
       "~/Library/Preferences/Aquamacs"))
  "MacOS directory for Aquamacs preferences files.
Can be overridden by setting the AQUAMACS_PREFERENCES_DIR environment
variable before launching Aquamacs.  This is useful for testing with
a separate preferences directory:

  AQUAMACS_PREFERENCES_DIR=~/aquamacs-test-prefs \\
    nextstep/Aquamacs.app/Contents/MacOS/Aquamacs")

(defvar aquamacs-application-support-directory
  "~/Library/Application Support/Aquamacs/"
  "MacOS directory for files that Aquamacs and packages keep on their own.
This is `user-emacs-directory': installed packages, history, recent
files, backups and similar state.  Files the user creates on purpose,
such as Preferences.el, customizations, abbrevs and bookmarks, are in
`aquamacs-preferences-directory'.")

(defvar aquamacs-autosave-directory
  (file-name-concat aquamacs-application-support-directory "Auto-Save/")
  "Autosave directory.
Setting this has no effect w.r.t. where autosave files are written.
Only used for purging.
Set `auto-save-file-name-transforms' instead.")

(defvar aquamacs-previous-preferences-directories
  '(;; Aquamacs 4 alphas (version string 3.9.x alphaN, 2025-2026)
    "~/Library/Preferences/Aquamacs Emacs 4/"
    ;; Aquamacs 3.6 and all earlier versions
    "~/Library/Preferences/Aquamacs Emacs/")
  "Preferences directories of earlier Aquamacs versions, newest first.
On the first launch, the files of the first of them that exists are
copied by `aquamacs-migrate-user-files'.  Installed packages are
copied only from the first directory in this list.")

(defvar aquamacs-previous-application-support-directory
  "~/Library/Application Support/Aquamacs Emacs/"
  "Application Support directory of Aquamacs 3.6 and the Aquamacs 4 alphas.
Its saved scratch buffer is copied on the first launch.")

(defvar aquamacs-migration-state-files
  '("Recent Files.el" "minibuffer-history.el" "places.el"
    "frame-positions.el" ".id" "SessionDesktop.el" ".emacs.desktop"
    "emacs-desktop" "auto-save-list" "EDE"
    ;; The package keyring (elpa/gnupg), put at the top level by a
    ;; startup bug in the Aquamacs 4 alphas (version string 3.9.x
    ;; alphaN).  Can be removed once alpha users have upgraded.
    "elpa")
  "Files at the top of an old preferences directory that hold state.
`aquamacs-migrate-user-files' copies them to the Application Support
directory.  Everything else there is treated as configuration.")

(defvar aquamacs-migration-configuration-files
  '("init.el" "early-init.el" "bookmarks")
  "Files in an old Packages directory that the user created on purpose.
`aquamacs-migrate-user-files' copies them to the preferences directory.
Everything else in Packages is state.")

(defvar aquamacs-migration-skipped-files
  '("eln-cache" "Temporary Files" ".nosearch"
    ;; A stray package cache of the Aquamacs 4 alphas (version string
    ;; 3.9.x alphaN).  Can be removed once alpha users have upgraded.
    "Packages.cache")
  "Files of an old preferences directory that are not copied.")

(defun aquamacs--migrate-copy (file target-dir)
  "Copy FILE (a file or directory) into TARGET-DIR, keeping its name.
Do nothing if TARGET-DIR already has a file of that name.  Report
errors as messages instead of signaling them."
  (let ((target (file-name-concat target-dir (file-name-nondirectory file))))
    (unless (or (file-exists-p target) (file-symlink-p target))
      (condition-case err
          (progn
            (make-directory target-dir t)
            (if (and (file-directory-p file) (not (file-symlink-p file)))
                (copy-directory file target t t)
              (copy-file file target nil t nil t)))
        (error (message "Error copying %s: %s" file
                        (error-message-string err)))))))

(defun aquamacs-migrate-user-files (source prefs-dir app-support-dir
                                           &optional skip-packages
                                           old-app-support-dir)
  "Copy the files of an earlier Aquamacs version to the current folders.
SOURCE is the earlier version's preferences directory.  Configuration
goes to PREFS-DIR and state to APP-SUPPORT-DIR, as described by
`aquamacs-migration-state-files' and
`aquamacs-migration-configuration-files'; the contents of SOURCE's
Packages directory (the earlier `user-emacs-directory') are state.
Files in `aquamacs-migration-skipped-files' are not copied, nor are
installed packages (Packages/elpa) if SKIP-PACKAGES is non-nil.  A
saved scratch buffer in OLD-APP-SUPPORT-DIR is copied too.

Existing files are never overwritten, and SOURCE is not changed."
  (message "Copying Aquamacs files from %s" source)
  (dolist (file (directory-files source t directory-files-no-dot-files-regexp))
    (let ((name (file-name-nondirectory file)))
      (cond
       ((member name aquamacs-migration-skipped-files))
       ((and skip-packages (equal name "elpa")))
       ((and (equal name "Packages") (file-directory-p file))
        (dolist (pfile (directory-files file t
                                        directory-files-no-dot-files-regexp))
          (let ((pname (file-name-nondirectory pfile)))
            (cond
             ((member pname aquamacs-migration-skipped-files))
             ((and skip-packages (equal pname "elpa")))
             ((member pname aquamacs-migration-configuration-files)
              (aquamacs--migrate-copy pfile prefs-dir))
             (t (aquamacs--migrate-copy pfile app-support-dir))))))
       ((member name aquamacs-migration-state-files)
        (aquamacs--migrate-copy file app-support-dir))
       (t (aquamacs--migrate-copy file prefs-dir)))))
  (when old-app-support-dir
    (let ((scratch (file-name-concat old-app-support-dir "scratch buffer")))
      (when (file-exists-p scratch)
        (aquamacs--migrate-copy scratch app-support-dir)))))

(defvar aquamacs-preference-files
  (list "/Library/Preferences/Emacs/Preferences"
        "/Library/Preferences/Aquamacs/Preferences"
        "~/Library/Preferences/Emacs/Preferences"
        (concat (file-name-as-directory aquamacs-preferences-directory)
                "Preferences"))
  "List of source files to be loaded as Preference files.
Matching files are loaded in this order, so files later in the
list may override settings from earlier files.")

(defun aquamacs-create-preferences-dirs ()
  "Create the directory for Aquamacs preferences files if needed.
Returns the name of user's init directory set for Aquamacs as the
value of `user-emacs-directory'."
  (progn
    (condition-case err
        (make-directory aquamacs-preferences-directory t)
      (error (message "Error creating Aquamacs preferences directory: %s"
                      err)))
    ;; XXX the name Preferences.el should not be hardcoded here, but
    ;; we don't have a variable for it elsewhere.
    ;; On the first launch, copy the files of an earlier version.
    (let ((previous (seq-find #'file-directory-p
                              aquamacs-previous-preferences-directories)))
      (when (and previous
                 (not (file-exists-p (file-name-concat aquamacs-preferences-directory
                                                       "Preferences.el"))))
        (aquamacs-migrate-user-files
         previous aquamacs-preferences-directory
         aquamacs-application-support-directory
         ;; Only the newest earlier version's packages were compiled
         ;; by a compatible Emacs.
         (not (equal previous (car aquamacs-previous-preferences-directories)))
         aquamacs-previous-application-support-directory)))
    ;; Ensure some important directories exist
    (condition-case nil
        (progn
          (make-directory user-emacs-directory t)
          (make-directory mail-default-directory t))
      (error nil))
    user-emacs-directory))

(defun aquamacs-create-preferences-file ()
  "Create a Preferences.el in the right place if needed."
  (let ((pf (expand-file-name
             (file-name-concat aquamacs-preferences-directory
                               "Preferences"))))
    (unless (or (file-readable-p (concat pf ".elc"))
		(file-readable-p (concat pf ".el")))
      (condition-case nil
          (with-temp-file (concat pf ".el")
	    (insert ";;; -*- lexical-binding: t -*-
;; This is the Aquamacs Preferences file.
;; Add Emacs-Lisp code here that should be executed whenever
;; you start Aquamacs Emacs. If errors occur, Aquamacs will stop
;; evaluating this file and print errors in the *Messages* buffer.
;; Use this file in place of ~/.emacs (which is loaded as well.)

"))
        ;; fail silently if file can't be written.
        (error nil)))))

;; (setq init-file-debug nil)
;; (aquamacs-load-preferences)

(defun aquamacs-load-preferences ()
  "Load the custom and preference files.

The files listed in the variables `custom-file' and
`aquamacs-preference-files' are loaded.  If errors occur,
*Messages* is shown containing a helpful error message.
Aquamacs also executes compatibility code to allow transitions
from earlier versions of the distribution."
  (interactive)
  (unless (equal init-file-user nil) ;; no .emacs was read (-q option)
    ;; A missing custom file is normal (nothing saved yet).
    (condition-case err
	(load custom-file t)
      (error (message "Loading `custom-file' failed: %s"
                      (error-message-string err))))
    (if init-file-debug
	;; Do this without a condition-case if the user wants to debug.
	;; `command-line' calls this after `startup--load-user-init-file'
	;; has restored `debug-on-error', so bind it here as that
	;; function does, and keep a value that a preference file sets.
	(let* ((debug-on-error-initial
		(if (eq init-file-debug t) 'startup init-file-debug))
	       (debug-on-error-from-preferences
		(let ((debug-on-error debug-on-error-initial))
		  (mapc (lambda (file)
			  (let ((user-init-file file))
			    (load user-init-file t)))
			aquamacs-preference-files)
		  debug-on-error)))
	  (unless (eq debug-on-error-from-preferences debug-on-error-initial)
	    (setq debug-on-error debug-on-error-from-preferences)))
      (mapc (lambda (file)
              (let ((user-init-file file))
		(condition-case error
		    (load user-init-file t)
		  (error ;; this code is from startup.el
		   (let ((message-log-max nil))
		     (with-current-buffer (get-buffer-create "*Messages*")
                       (setq buffer-read-only nil)
                       (insert (propertize
                                (concat "\n\n"
				        (format "An error has occurred while loading `%s.el (or .elc)':\n\n"
					        user-init-file)
				        (format "%s%s%s"
					        (get (car error) 'error-message)
					        (if (cdr error) ": " "")
					        (mapconcat (lambda (s) (prin1-to-string s t)) (cdr error) ", "))
				        "\n\n"
				        "To ensure normal operation, you should investigate and remove the\n"
				        "cause of the error in your initialization file.  Start Emacs with\n"
				        "the `--debug-init' option to view a complete error backtrace.\n\n \n")
                                'face 'font-lock-warning-face))
                       (insert (propertize "\n" 'face 'default)))
		     (message "Error in init file: %s%s%s"
			      (get (car error) 'error-message)
			      (if (cdr error) ": " "")
			      (mapconcat 'prin1-to-string (cdr error) ", "))
		     (let ((pop-up-windows nil))
		       (pop-to-buffer "*Messages*")
		       (goto-char (point-max)))
		     (setq init-file-had-error t)))
		  )))
	    aquamacs-preference-files))
    (aquamacs-activate-features-new-in-this-version)) t)

(defun mac-is-mounted-volume-p (file)
  (if (string-match "/Volumes/.*" file ) t nil))



  ;; de-iconify
  ;; when application gains focus, de-iconfiy


(defun aquamacs-de-iconify-some-frame (event)
  (interactive "e")
  ;; run AFTER unhiding any hidden frames - we don't want
  ;; to de-minimize something in addition to that
  (run-with-idle-timer 0 nil 'aquamacs-de-iconify-some-frame-1))

(defun aquamacs-de-iconify-some-frame-1 ()
  (unless (visible-frame-list)
    (unless (eq 'found
		(catch 'exit
		  (mapc (lambda (f)
			  (when (frcmds-frame-iconified-p f)
			    (select-frame f)
			    (make-frame-visible)
			    (throw 'exit 'found)))
			;; if current frame is iconified, use that
			;; if selected frame is not iconified, but hidden,
			;; then try to select an iconified frame
			(append (list (selected-frame))
				(frame-list)))))
      (let ((one-buffer-one-frame-mode nil))
	(switch-to-buffer "*scratch*")))))

(defun aquamacs-in-prefs-dir (file-or-directory)
  "Return FILE-OR-DIRECTORY as full path relative to`aquamacs-preferences-directory'."
  (file-name-concat aquamacs-preferences-directory file-or-directory))

(defun aquamacs-in-app-support-dir (file-or-directory)
  "Return FILE-OR-DIRECTORY inside `aquamacs-application-support-directory'."
  (file-name-concat aquamacs-application-support-directory file-or-directory))

(defun aquamacs-set-file-location-defaults ()
  "Set Aquamacs locations for various Emacs configuration files.
This function should only set variables to their correct values;
it should not create any files or directories itself."
  (aquamacs-set-defaults
   `((recentf-menu-action aquamacs-find-file-2)
     ;; State that Emacs keeps on its own goes in Application
     ;; Support; files the user creates on purpose stay in Preferences.
     ;; Must end in a slash: code builds file names with
     ;; (concat user-emacs-directory "file").
     (user-emacs-directory
      ,(file-name-as-directory aquamacs-application-support-directory))
     (package-user-dir ,(aquamacs-in-app-support-dir "elpa"))
     (ede-simple-save-directory ,(aquamacs-in-app-support-dir "EDE"))
     (savehist-file ,(aquamacs-in-app-support-dir "minibuffer-history.el"))
     (save-place-file ,(aquamacs-in-app-support-dir "places.el"))
     (recentf-save-file ,(aquamacs-in-app-support-dir "Recent Files.el"))
     (desktop-path (,aquamacs-application-support-directory "." "~"))
     ;; Themes the user writes are configuration.
     (custom-theme-directory
      ,(file-name-as-directory aquamacs-preferences-directory))
     (abbrev-file-name ,(aquamacs-in-prefs-dir "Abbreviations"))
     (bookmark-default-file ,(aquamacs-in-prefs-dir "bookmarks"))
     ;; Mail mode auto-saves its buffers here (they visit no file).
     (mail-default-directory ,aquamacs-autosave-directory)
     (backup-directory-alist
      (("." . ,(file-name-concat aquamacs-application-support-directory
                                 "Backups/")))))))

(defun aquamacs-add-info-directories ()
  "Add the Aquamacs directories to `Info-default-directory-list'.
This must run before packages are activated: package.el initializes
`Info-directory-list' from this list when it adds the directories of
packages that have manuals.  Directories that don't exist are left out
by `info-initialize'."
  (let ((resources (file-name-directory (directory-file-name data-directory))))
    (setq Info-default-directory-list
          (append (list "~/Library/Application Support/Emacs/info"
                        "/Library/Application Support/Emacs/info"
                        (expand-file-name "lisp/aquamacs/edit-modes/info" resources)
                        (expand-file-name "info" resources)
                        ;; Homebrew on Apple Silicon (`brew shellenv' puts
                        ;; it in INFOPATH, which Aquamacs doesn't use).
                        "/opt/homebrew/share/info")
                  Info-default-directory-list))))

(defun aquamacs-prepare-filesystem-settings ()
  "Set up file and directory names for Aquamacs.
This should be called before the user's early-init file in the
normal Emacs startup.  Other Aquamacs initialization is handled by
loading the site-start file."
  ;; This was constructed to match the previous code as closely as
  ;; possible.
  (aquamacs-set-file-location-defaults)
  (aquamacs-add-info-directories)
  ;; Batch runs (builds, scripts, tests) only need the file names.
  ;; Creating the directories there writes into the user's
  ;; preferences, can migrate 3.6 preferences or leave a stub
  ;; Preferences.el before the first real launch, and prints an
  ;; error when HOME isn't writable.
  (unless noninteractive
    (ats "create preference directory and file")
    (aquamacs-create-preferences-dirs)
    (aquamacs-create-preferences-file)
    (ats "create prefs done")))

(defun aquamacs-osx-defaults-setup ()
  "Configure Aquamacs default settings."

  (ats "osx defaults setup running...")

  (require 'aquamacs-tools)
  (ats "tools done")

  ;; Moved to aquamacs-set-file-location-defaults
  ;; (aquamacs-set-file-location-defaults)


  (require 'mac-extra-functions)
  (ats "mac-extra done")

  (mac-read-environment-vars-from-shell) ;; starts reading the env vars
  (ats "read env vars done")

  ;; init-file-user is set at this time;
  ;; user-init-file is normally not set.
  ;; see comment in startup.el
  (when (or init-file-user user-init-file)
    (mac-add-standard-directories)
    (ats "add dirs done"))

  ;; Moved to aquamacs-set-file-location-defaults
  ;; (ats "create preference directory and file")
  ;; (aquamacs-create-preferences-dirs)

  ;; create preferences files (even when starting with -q)
  ;; because subsequent operations may throw errors if those
  ;; directories don't exist.

  ;; (aquamacs-create-preferences-file)
  ;; (ats "create prefs done")

  ;; load files (give full paths and load all files)
  ;; this will be called after .emacs has been loaded
  ;;   (add-hook 'after-init-hook
  ;; 	    'aquamacs-load-preferences
  ;; 	    'append)

  ;; this was no good, since users could not change after-init-hook any more.
  ;; now solved via a patch to startup.el.

  ;; POST-LOAD-PATH adjustment
  ;; from here on, the load path has been altered to include the user's
  ;; own libraries (before our own).  Users may replace libraries
  ;; that we load using "require" and "load".



  ;; emulate a three button mouse with Option / Control modifiers
  ;; (setq mac-emulate-three-button-mouse t)
  ;; seems to prevent setting the secondary selection, so turned off for now

  ;; Mac creator

  (add-hook 'find-file-hook 'mac-read-file-creator-and-type)
  ;; Recent documents in the Dock menu, after recentf's own hooks.
  (add-hook 'find-file-hook 'mac-note-recent-document t)
  (add-hook 'after-save-hook 'mac-note-recent-document t)
  (add-hook 'emacs-startup-hook 'mac-sync-recent-documents t)
  (add-hook 'after-save-hook 'mac-set-creator-type-codes-for-file)


  (ats "before frame setup")


  ;; do this early, so we can override settings
  (require 'aquamacs-frame-setup)
  (ats "frame setup done")


  (aquamacs-set-defaults '((mac-allow-anti-aliasing t)))

  (if (boundp 'mac-pointer-I-beam) ;; undefined in TTY mode
      (aquamacs-set-defaults `((x-pointer-shape ,mac-pointer-I-beam))))

  (set-mouse-color "black") ;; to make x-pointer-shape work


  ;; NS specific defaults
  (aquamacs-set-defaults '(
			   (ns-use-qd-smoothing nil)
			   (ns-use-system-highlight-color t)
			   ))

  ;; -- KEYS AND MENUs ---------------------------

  ;; (require 'msb)
  ;; (msb-mode 1);; better buffer menu

					; os x like key bindings
  (require 'osxkeys)
  ;; turn on mac key mode by default
  (ats "osx key loaded")

  (osx-key-mode 1)

  (ats "osx key done")

  ;; need to enforce a coding system (problems with Jap locale otherwise)
  (let ((coding-system-for-read 'utf-8))
    ;; not turned on by default
    (require 'emulate-mac-keyboard-mode) )

  (require 'cus-edit) ;; because of some autoload weirdness

  (aquamacs-set-defaults
   `((custom-file ,(file-name-concat aquamacs-preferences-directory
                                     "customizations.el"))))

  ;; macOS's ls has no --dired.  Say so, instead of letting Dired
  ;; find out and report it in the echo area.
  (when (equal (executable-find insert-directory-program) "/bin/ls")
    (aquamacs-set-defaults '((dired-use-ls-dired nil))))

  (ats "before recentf...")

  (require 'recentf)
  (ats "recentf done")

  ;; create autosave directory if necessary
  (protect
   (make-directory aquamacs-autosave-directory t))
  (aquamacs-set-defaults
   `((auto-save-file-name-transforms
      (("\\`/[^/]*:\\([^/]*/\\)*\\([^/]*\\)\\'"
        ;; Don't put "\\2" inside expand-file-name, since it will be
        ;; transformed to "/2" on DOS/Windows.
        ,(concat aquamacs-autosave-directory "\\2") t)
       ;; put all files into the tmp dir (it's user specific)
       ("\\`\\([^/]*/\\)*\\([^/]*\\)\\'"
        ,(concat aquamacs-autosave-directory "\\2") t)))
     ;; Auto save file names must look "unique"
     ;; so that they can be reliably recognized as auto save files.
     ;; (auto-save-file-name-prefix "")
     ;; (auto-save-file-name-postfix "")
     ;; leave this there for historical reasons (todo: reconsider)
     (auto-save-list-file-prefix
      ,(aquamacs-in-app-support-dir "auto-save-list/.saves-"))))

  ;; this is run at runtime - not during preloading
  (run-with-timer (* 60 60) (* 60 60 24 3) 'purge-session-and-auto-save-files)


  (when (and (boundp 'mac-apple-event-map) mac-apple-event-map)
    (define-key mac-apple-event-map [core-event reopen-application]
                'aquamacs-de-iconify-some-frame))
  ) ;; aquamacs-osx-defaults-setup

(provide 'osx_defaults)
