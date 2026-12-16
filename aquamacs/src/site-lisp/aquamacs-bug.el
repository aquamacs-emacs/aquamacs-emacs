;; Aquamacs-bug.el  -*- lexical-binding: nil -*-
 
;; Maintainer: David Reitter
;; Keywords: mac bug report
 
;; This file is part of Aquamacs Emacs
;; http://www.aquamacs.org/

;; GNU Emacs is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; Aquamacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with Aquamacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 59 Temple Place - Suite 330,
;; Boston, MA 02111-1307, USA.

;; Copyright (C) 1985, 1994, 1997, 1998, 2000, 2001, 2002
;; Free Software Foundation, Inc.

;; Copyright (C) 2005, 2008, 2009, 2010, 2013 David Reitter



(provide 'aquamacs-bug)

(require 'aquamacs-macros)
(require 'aquamacs-tools)
;; Request by RMS 06/2005: do not report Aquamacs bugs 
;; to the Emacs mailing lists.
 
;; use standard emacs bug reporting technology.

(defun aquamacs-webbug-send-it ()
  "Pass current buffer on to the Aquamacs website for bug reporting."

; to be implemented.  Perhaps this is easier to do with an authenticated SSH request or so, but that might
; make it more insecure.  HTTP post would probably do the job.

)

(defun aquamacs-bug-set-subject (topic)
  "Set the Subject header of the current mail buffer for TOPIC.
The subject names the Aquamacs and Emacs versions, followed by
TOPIC, or \"bug report\" if TOPIC is nil or empty."
  (save-excursion
    (goto-char (point-min))
    (let ((eoh (save-excursion
		 (re-search-forward
		  (concat "^" (regexp-quote mail-header-separator) "$")
		  nil t))))
      (when (re-search-forward "^Subject:.*$" eoh t)
	(replace-match
	 (concat "Subject: Aquamacs " aquamacs-version aquamacs-minor-version
		 " (Emacs " emacs-version ")"
		 (if (and topic (not (string= topic "")))
		     (concat ": " topic)
		   " bug report"))
	 t t)))))

; (report-aquamacs-bug)
(defun report-aquamacs-bug (topic &optional recent-keys crash-files)
  "Report a bug in Aquamacs Emacs.
Prompts for bug subject.  Leaves you in a mail buffer.
CRASH-FILES is a list of macOS crash reports to send with the
report: they are attached when the mail is composed in Aquamacs,
and shown in Finder for the user to attach when it is sent with
the mail app."
  ;; This strange form ensures that (recent-keys) is the value before
  ;; the bug subject string is read.
  (interactive
   (reverse (list (recent-keys) (read-string "Bug Subject: "))))
  ;; If there are four numbers in emacs-version, this is a pretest
  ;; version.

  ;; need to load emacsbug before temporarily binding any of the
  ;; defcustom'ed variables in there, because we'd otherwise avoid
  ;; declaring and initializing them.
  (require 'emacsbug)
  
  (let  (
;;	 (send-mail-function 'aquamacs-webbug-send-it)
	 (report-emacs-bug-address "aquamacs-bugs@aquamacs.org")
	 (report-emacs-bug-pretest-address "aquamacs-bugs@aquamacs.org")
	 (report-emacs-bug-no-confirmation t))
 
    (if (not (eq send-mail-function 'mailclient-send-it))
	(progn
	  (report-emacs-bug topic recent-keys)
	  (aquamacs-bug-set-subject topic)
	  (when crash-files
	    (insert "Aquamacs crashed.  Please describe briefly what you were\n"
		    "doing when it happened.\n\n")
	    (if (derived-mode-p 'message-mode)
		(let ((mml-attach-file-at-the-end t))
		  (dolist (file crash-files)
		    (mml-attach-file file "text/plain" nil "attachment")))
	      (insert "Please attach the crash report"
		      (if (cdr crash-files) "s" "") ":\n")
	      (dolist (file crash-files)
		(insert "  " (abbreviate-file-name file) "\n")))))
					; else
    
      (let ((one-buffer-one-frame nil)
	    (mail-interactive nil))
	(save-window-excursion
	  (let (backup-buffer)
	    (when (get-buffer "*mail*")
	      (with-current-buffer (get-buffer "*mail*")
		(setq backup-buffer (rename-buffer "mail-backup" t))))
	    (report-emacs-bug topic recent-keys)
	    (aquamacs-bug-set-subject topic)
	    (if (not crash-files)
		(insert "Enter your bug report here.")
	      (insert (format "Aquamacs crashed.  Finder shows the crash report%s:\n\n"
			      (if (cdr crash-files) "s" "")))
	      (dolist (file crash-files)
		(insert "  " (abbreviate-file-name file) "\n"))
	      (insert (format "\nPlease drag %s into this message to attach %s,\n"
			      (if (cdr crash-files) "them" "it")
			      (if (cdr crash-files) "them" "it"))
		      "and describe briefly what you were doing when Aquamacs crashed.\n")
	      (search-forward "Major mode:" nil 'move-to-limit-if-not-found)
	      (beginning-of-line)
	      (delete-region (point) (point-max)))
	    (end-of-buffer)
	    (insert (format "\nCommand line: %s\n\nPATH: %s\n\nexec-path: %s"
			    command-line-args (getenv "PATH") exec-path))
	    (when crash-files
	      ;; The mail body goes into a mailto: URL, too small for a
	      ;; crash report; let the user attach the files instead.
	      (apply #'call-process "/usr/bin/open" nil 0 nil "-R"
		     (mapcar #'expand-file-name crash-files)))
	    (set-buffer-modified-p t)
	    (let ((buf (current-buffer))
		  (kill-buffer-query-functions nil))
	      (mail-send)
	      (set-buffer-modified-p nil)
	      (if (buffer-live-p buf) (kill-buffer buf)))
	    (if backup-buffer
		(with-current-buffer backup-buffer
		  (rename-buffer "*mail*" t)))
	    ))))))


(defvar aquamacs-crash-report-directory "~/Library/Logs/DiagnosticReports"
  "Directory where macOS saves the user's crash reports.")

(defun aquamacs-crash-report-header (file)
  "Return the header of the macOS crash report FILE as an alist.
The header is the JSON object on the first line of a .ips file.
Return nil if it can't be read."
  (require 'json)
  (condition-case nil
      (with-temp-buffer
	(insert-file-contents file nil 0 4096)
	(goto-char (point-min))
	(json-read-from-string
	 (buffer-substring (point-min) (line-end-position))))
    (error nil)))

(defun aquamacs-crash-reports (&optional old-ones)
  "Return Aquamacs crash reports written since Aquamacs last started.
Return at most the three most recent, oldest first.  With OLD-ONES,
return the three most recent regardless of age.  Before the first
start there is no `aquamacs-id-file', and no report counts as new."
  (let ((dir aquamacs-crash-report-directory))
    (when (and (file-directory-p dir)
	       (or old-ones (file-exists-p aquamacs-id-file)))
      (last
       (seq-filter
	(lambda (file)
	  (and (or old-ones (file-newer-than-file-p file aquamacs-id-file))
	       ;; 309 is a crash (not a hang or other diagnostic).
	       (equal (alist-get 'bug_type (aquamacs-crash-report-header file))
		      "309")))
	;; Names contain the date, so this is in chronological order.
	(directory-files dir t "\\`Aquamacs-.*\\.ips\\'"))
       3))))

(defun check-for-aquamacs-crashes (&optional old-ones)
  "Check for crashes of Aquamacs since last start.
Offer to send a bug report.  With prefix argument OLD-ONES, offer
the most recent crash reports even if they are older."
  (interactive "P")
  (protect
   (let ((reports (aquamacs-crash-reports old-ones))
	 (last-nonmenu-event nil))
     (when (and reports
		(aquamacs-ask-for-confirmation
		 (format "Aquamacs crashed the last time you ran it.  Send a report to the Aquamacs developers?
Your mail app opens a new message, and Finder shows the crash report%s for you to attach. If possible, please describe briefly what you were doing when it happened."
			 (if (cdr reports) "s" ""))
		 nil "Send Report" "Don't Send"))
       (let ((time (alist-get 'timestamp
			      (aquamacs-crash-report-header (car (last reports))))))
	 (report-aquamacs-bug
	  (concat "Crash"
		  (if (and (stringp time) (>= (length time) 16))
		      (concat " on " (substring time 0 16))
		    ""))
	  nil reports)))
     nil)))

(defun aquamacs-get-crash-location (file)
  (protect
   (with-temp-buffer
     (insert-file-contents file)
     (aquamacs-get-crash-location-in-buffer))))

(defun aquamacs-get-crash-location-in-buffer (&optional lineinfo)
  (let ((cpos nil) (fpos nil))
    (goto-char (point-min))
    (protect
     (when
	 ;; we're assuming it is thread 0.
	 ;; others might crash, but this is where Aquamacs is at
	 (or (search-forward "Thread 0 Crashed:" nil t)
	     (search-forward "Thread 0:" nil t))
       (set-mark (point))
       (or (search-forward "Thread 1:" nil t)
	   (goto-char (point-max)))
       (narrow-to-region (mark) (point))
       ;; find last occ of signal
       
       (when
	   (and (or (search-backward "_signal " nil t)
		    (goto-char (point-min)))
		(or (search-forward "emacs_abort " nil t) t)
		(or (search-forward "syms_of_" nil t) t)
		(or (search-forward "org.gnu.Aquamacs" nil t) (search-forward "Aquamacs" nil t))
		(search-forward-regexp "[\s\t _]+[0-9a-fxA-FX]*[\s\t _]*" nil t))
	 (set-mark (point))
	 (if lineinfo
	     (end-of-line)
	   (progn (search-forward " " nil t) (backward-char)))
	 (setq cpos (buffer-substring-no-properties (mark) (point)))
	 (when
	     (search-forward-regexp "org.gnu.Aquamacs .* F" nil t)
	   (backward-char)   
	   (set-mark (point))
	   (if lineinfo
	       (end-of-line)
	     (progn (search-forward " " nil t) (backward-char)))
	   (setq fpos (buffer-substring-no-properties (mark) (point)))))
       (widen))
     (cons cpos fpos))))


;; (aq-chomp (shell-command-to-string
;; 			    (format "grep org.gnu.Aquamacs \"%s\" | grep -v -e 'Identifier' -e 'fatal' -e 'ns_term_shutdown' -e 'shut_down_emacs' -e 'signal' -e 'emacs_abort' | head -n1 | grep -o -e '0x.*' | grep -o -e ' .*'" file)))
;; (aq-chomp
;; (shell-command-to-string
;; 	(format "grep org.gnu.Aquamacs \"%s\" | grep -v -e 'Identifier' -e 'fatal' -e 'ns_term_shutdown' -e 'shut_down_emacs' -e 'signal' -e 'emacs_abort'  | grep '[0-9a-f][0-9a-f][0-9a-f][0-9a-f]\sF[a-z]' | head -n1 | grep -o -e '0x.*' | grep -o -e ' .*'" file))


(defun start-aquamacs-with-args (kill-session &rest args)
  "Start Aquamacs with optional arguments.
Starts a new instance of Aquamacs with arguments args.
If kill-session is non-nil, kills the current session
\(requires Mac OS X 10.6 or greater)."
  (let ((osx-version (shell-command-to-string 
		      "/usr/bin/sw_vers | /usr/bin/awk '/ProductVersion/ {print $2}'"))
		(aquamacs-args (or args (list "-q"))))
    (if (string< osx-version "10.6")
	(progn
	  (apply #'call-process "open" nil 0 nil 
		 "-a" (car command-line-args) 
		 "-n" 
		 "--args" aquamacs-args)
	  (if kill-session (kill-emacs)))
      (apply 'start-process "aquamacs-with-args" nil 
	     (car command-line-args) aquamacs-args))))

(defun start-vanilla-aquamacs (&optional kill-session)
  "Start a vanilla Aquamacs.
Starts another instance of the current session.
With prefix argument KILL-SESSION, kills the current session
\(requires Mac OS X 10.6 or greater)."
  (interactive "P")
  (start-aquamacs-with-args kill-session "-q"))

(defun start-vanilla-emacs (&optional kill-session)
  "Start a vanilla Emacs.
Starts another instance of the current session, omitting
the initialization of many of Aquamacs extended features
that distinguish it from GNU Emacs.

With prefix argument KILL-SESSION, kills the current session
\(requires Mac OS X 10.6 or greater)."
  (interactive "P")
  (start-aquamacs-with-args kill-session "-Q"))


(defun start-debug-aquamacs (&optional kill-session)
  "Start Aquamacs for init file debugging.
Starts another instance of the current session, enabling
informative error messages (see `debug-on-error') during
processing of user-supplied initialization files.

With prefix argument KILL-SESSION, kills the current session
\(requires Mac OS X 10.6 or greater)."
  (interactive "P")
  (start-aquamacs-with-args kill-session "--debug-init"))

(defun aquamacs-prefs-file-remove-elc ()
  "Delete corresponding .elc file."
  (let ((f (concat buffer-file-name "c")))
    (when (file-exists-p f) ;; .elc
      (when (y-or-n-p (format "Delete byte-compiled %s " f))
	(message "Deleting %s" f)
	(delete-file f)))))

(defun aquamacs-edit-preferences-files ()
  "Open the preferences files for editing.
This command will open `user-init-file' and all files
in `aquamacs-preference-files' for editing."
  (interactive)
  (let ((pref-file))
    (mapcar
     (lambda (f)
       (setq pref-file f)
       (when (file-exists-p f)
	 (dnd-open-local-file (concat "file:" f) nil)
	 (add-hook 'after-save-hook 'aquamacs-prefs-file-remove-elc nil 'local)))
     (cons user-init-file (mapcar (lambda (x) (concat x ".el")) aquamacs-preference-files)))
    ;; ensure last file is open and visible, regardless of existence:
    (unless (file-exists-p pref-file) (dnd-open-local-file (concat "file:" f) nil))))

(defvar menu-bar-bug-help-menu (make-sparse-keymap "Diagnose and Report Bug"))

(define-key menu-bar-bug-help-menu [send-emacs-bug-report]
  `(menu-item "Send Bug Report..."  
	      report-aquamacs-bug
	      :help "Report a Bug in Aquamacs Emacs"))
(define-key menu-bar-bug-help-menu [start-vanilla-aquamacs]
  `(menu-item "Try Aquamacs without customizations"
	      start-vanilla-aquamacs
	      :help "Start Aquamacs Emacs without any user-specific settings."))
(define-key menu-bar-bug-help-menu [start-debug-aquamacs]
  `(menu-item "Start Aquamacs and debug preference files"  
	      start-debug-aquamacs
	      :help "Start Aquamacs Emacs and enter debugger on error in init files."))
(define-key menu-bar-bug-help-menu [edit-init-files]
  `(menu-item "Edit preferences files"  
	      aquamacs-edit-preferences-files
	      :help "Edit Aquamacs Emacs user preference files."))

(define-key menu-bar-bug-help-menu [debug-sep] '("--"))

(define-key menu-bar-bug-help-menu [debug-on-quit]
            (menu-bar-make-toggle-command
             toggle-debug-on-quit
             debug-on-quit
	     "Enter Debugger on Quit/C-g"
             "Debug on Quit %s"
	     "Enter Lisp debugger when C-g is pressed"))
(define-key menu-bar-bug-help-menu [debug-on-error]
            (menu-bar-make-toggle-command
             toggle-debug-on-error
             debug-on-error
	     "Enter Debugger on Error" "Debug on Error %s"
	     "Enter Lisp debugger when an error is signaled"))
(define-key menu-bar-options-menu [debug-on-quit] nil)
(define-key menu-bar-options-menu [debug-on-error] nil)
(define-key menu-bar-options-menu [debugger-separator] nil)

(define-key-after menu-bar-help-menu [bug-diagnosis]
  `(menu-item "Diagnose and Report Bug " 
	      ,menu-bar-bug-help-menu
	      :help "Bug diagnosis")
  'menu-aquamacs-homepage)
(define-key menu-bar-help-menu [send-emacs-bug-report] nil)

;; code to print non-standard values
;; (mapatoms 
;;  (lambda (sym)
;;    (when (default-boundp sym)
;;      (princ (format "%s:" sym))
;;      (let ((print-level 2)
;; 	   (print-length 3))
;;        (prin1 (eval sym)))
;;      (princ "\n"))))
