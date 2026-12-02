;; Aquamacs Emacs OS X defaults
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
  "MacOS directory for files that Aquamacs saves, such as backups.")

(defvar aquamacs-previous-preferences-directories
  '("~/Library/Preferences/Aquamacs Emacs 4/" ; Aquamacs 4 alpha builds
    "~/Library/Preferences/Aquamacs Emacs/")  ; Aquamacs 3.6 and earlier
  "Preferences directories of earlier Aquamacs versions, newest first.
On the first launch, the first of them that exists is copied to
`aquamacs-preferences-directory'.")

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
Also create the directory for temporary files if needed.  Returns
the name of user's init directory set for Aquamacs as the value
of `user-emacs-directory'."
  (let* ((temp-files-dir
          (concat (file-name-as-directory aquamacs-preferences-directory)
                  "Temporary Files")))
    (condition-case err
        (make-directory aquamacs-preferences-directory t)
      (error (message "Error creating Aquamacs preferences directory: %s"
                      err)))
    ;; either previously initialized things or migrated from

    ;; XXX the name Preferences.el should not be hardcoded here, but
    ;; we don't have a variable for it elsewhere.
    ;; Check to see if we need to migrate the Preferences directory
    (let ((previous (seq-find #'file-directory-p
                              aquamacs-previous-preferences-directories)))
      (when (and previous
                 (not (file-exists-p (file-name-concat aquamacs-preferences-directory
                                                       "Preferences.el"))))
        (message "Migrating Aquamacs preferences from %s" previous)
        (condition-case dir-err
            ;; We pass 'copy-contents as non-nil because Emacs
            ;; thinks that aquamacs-preferences-directory
            ;; already exists as indicated by its trailing slash.
            (copy-directory previous
                            aquamacs-preferences-directory
                            'keep-times
                            'make-parents
                            'copy-contents)
          (error (message "Error copying Aquamacs preferences directory: %s"
                          dir-err)))))
    ;; Ensure some important directories exist
    (condition-case nil
        (progn
          (make-directory user-emacs-directory t)
          ;; Keep `mac-add-standard-directories' from adding the
          ;; package manager trees under user-emacs-directory to
          ;; load-path (e.g., straight.el's versions/default.el
          ;; would be loaded as default.el at startup).
          (let ((nosearch-file (expand-file-name ".nosearch" user-emacs-directory)))
            (unless (file-exists-p nosearch-file)
              (write-region "" nil nosearch-file nil 'silent)))
          (make-directory temp-files-dir)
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
	    (insert ";; This is the Aquamacs Preferences file.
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
    (condition-case nil
	(load custom-file)
      (error (message "Loading `custom-file' failed.")))
    (if init-file-debug
	;; Do this without a condition-case if the user wants to debug.
	(mapc (lambda (file)
		(let ((user-init-file file))
		  (load user-init-file t)))
	      aquamacs-preference-files)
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

(defun aquamacs-set-file-location-defaults ()
  "Set Aquamacs locations for various Emacs configuration files.
This function should only set variables to their correct values;
it should not create any files or directories itself."
  (aquamacs-set-defaults
   `((mailclient-place-body-on-clipboard-flag ,(gmail-mailclient-p))
     (recentf-menu-action aquamacs-find-file-2)
     ;; Must end in a slash: code builds file names with
     ;; (concat user-emacs-directory "file").
     (user-emacs-directory
      ,(file-name-as-directory (aquamacs-in-prefs-dir "Packages")))
     (package-user-dir ,(aquamacs-in-prefs-dir "Packages/elpa"))
     (ede-simple-save-directory ,(aquamacs-in-prefs-dir "EDE"))
     (savehist-file ,(aquamacs-in-prefs-dir "minibuffer-history.el"))
     (desktop-path (,aquamacs-preferences-directory "." "~"))
     (save-place-file ,(aquamacs-in-prefs-dir "places.el"))
     (recentf-save-file ,(aquamacs-in-prefs-dir "Recent Files.el"))
     (abbrev-file-name ,(aquamacs-in-prefs-dir "Abbreviations"))
     (mail-default-directory
      ,(file-name-concat aquamacs-application-support-directory
                         "Temporary Files"))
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

  (ats "before recentf...")

  (require 'recentf)
  (ats "recentf done")

  ;; create autosave directory if necessary
  (defvar aquamacs-autosave-directory
    (file-name-concat aquamacs-application-support-directory "Auto-Save/")
    "Autosave directory.
Setting this has no effect w.r.t. where autosave files are written.
Only used for purging.
Set `auto-save-file-name-transforms' instead.")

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
      ,(file-name-concat aquamacs-preferences-directory
                         "auto-save-list/.saves-"))))

  ;; this is run at runtime - not during preloading
  (run-with-timer (* 60 60) (* 60 60 24 3) 'purge-session-and-auto-save-files)


  (when (and (boundp 'mac-apple-event-map) mac-apple-event-map)
    (define-key mac-apple-event-map [core-event reopen-application]
                'aquamacs-de-iconify-some-frame))
  ) ;; aquamacs-osx-defaults-setup

(provide 'osx_defaults)
