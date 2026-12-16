;; check-for-updates.el  -*- lexical-binding: nil -*-
;; Checks for updates to Aquamacs - queries a remote server every 3 days.
;; If new version found, a new check will be forced next time
;; (to show message again!)
;; Stores file .id in a folder

;; Author: David Reitter, david.reitter@gmail.com
;; Maintainer: David Reitter
;; Keywords: aquamacs version check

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
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 59 Temple Place - Suite 330,
;; Boston, MA 02111-1307, USA.

;; Copyright (C) 2005, 2007, 2008, 2009 David Reitter

;;; Code:

(eval-when-compile (require 'aquamacs-macros))

(defcustom aquamacs-version-check-url "https://aquamacs.org/cgi-bin/currentversion.cgi"
  "URL to check for updates.
Set to nil to turn off version check.
Aquamacs sends no information with the check; see
`aquamacs-check-version-information'."
  :type '(choice (const :tag "Don't check for updates" nil)
                 (string :tag "URL"))
  :group 'Aquamacs)

(defun aquamacs-check-version-information ()
  "Show information regarding privacy."
  (interactive)
  (let ((version-check-message
         "Aquamacs - Version update check

Aquamacs checks for updates once every 3 days and tells you
when a new version is available.  To do this, it downloads a
small file with the current version numbers from the Aquamacs
web site (%s),
which is hosted on GitHub Pages.

Your privacy: Aquamacs sends no information about you, your
settings or your use of Aquamacs.  As with any request to a web
server, the server sees your IP address and the time of the
request, and Emacs's standard User-Agent header (the Emacs
version and operating system).

To turn the check off, choose \"Don't check for updates\" in
M-x customize-variable RET aquamacs-version-check-url RET,
or add the following line to your Aquamacs Preferences file
(%s):

(setq aquamacs-version-check-url nil)"))
    (with-output-to-temp-buffer (help-buffer)
      (princ (format version-check-message
                     (or aquamacs-version-check-url "turned off")
                     (car (last aquamacs-preference-files)))))
    nil))

(defun aquamacs-version--read-xml-tag (tag)
  "Read an XML value for TAG from an XML document string."
  (goto-char (point-min))
  (condition-case nil
      (if (re-search-forward (format "<%s>\\(.*\\)</%s>" tag tag)
			     (buffer-end 1) t)
	  (match-string 1))
    (error nil)))

; the following is internal - shouldn't be set
(setq aquamacs-id-file (file-name-concat aquamacs-application-support-directory
                                         ".id"))
(setq aquamacs-user-likes-beta 0) ;; this is 0 or 1, not nil / t
(setq aquamacs-version-check-buffer nil)
(setq url-show-status nil) ;;don't annoy user
;; (setq aquamacs-version "1.4rc2")
;; (setq aquamacs-version-id 142) ;; for test purposes

;; This is used as a callback from url-http

(defun aquamacs-compare-version (&optional plist interactive-request)
  "Compare current version of Aquamacs on web site with ours.
This is used as a callback after retrieving the version
information from the Aquamacs web site.  Optional argument PLIST
is a plist of what has happened in the request, as described in
docstring for `url-retrieve'.  Optional INTERACTIVE-REQUEST
indicates whether the check was invoked interactively by the user
or not."
  ;; guard against failed retrievals; `url-retrieve' calls this in
  ;; the buffer with the response (after following any redirects)
  (if (not (plist-get plist :error))
      (progn
        (let* ((beta-str (if (> aquamacs-user-likes-beta 0) "beta-" "") )
               (server-version (aquamacs-version--read-xml-tag
                                (concat beta-str "version")))
               (server-version-id (string-to-number
                                   (or (aquamacs-version--read-xml-tag
                                        (concat beta-str "version-id"))
                                       "")))
               (server-minor-version  (aquamacs-version--read-xml-tag
                                       (concat beta-str "minor-version")))
	       (server-version-qualifier (aquamacs-version--read-xml-tag
                                          (concat beta-str "version-qualifier")))
               (server-version-url (aquamacs-version--read-xml-tag
                                    (concat beta-str "version-url"))))

          (if (and (> server-version-id aquamacs-version-id)
		   (not (equal server-version
			       (concat aquamacs-version
				       aquamacs-minor-version) )))
	      (progn
	        (write-region (concat "888\n")
			      ;; notice that a new version is available
		              nil
		              aquamacs-id-file
		              'append
		              'shut-up
		              nil
		              nil)
	        (aquamacs-new-version-notify (concat server-version server-minor-version) server-version-qualifier
					     server-version-url))
	    ;; else
	    ;; if there's just a minor version jump or we have the current release, we don't
	    ;; show any alarming messages.
	    (if server-version
	        (let ((txt (format "%s is the most recent Aquamacs version available."
				   (concat server-version
					   server-minor-version))))
		  (if interactive-request
		      (if (eq interactive-request 'gui)
			  (x-popup-dialog t (list txt '("OK" . t) 'no-cancel) "No news is good news..." )
		        (message txt))
		    (with-temp-message txt ;; only send it to *Messages*
		      nil)))))))))

(defvar aquamacs-download-url "")
(defun aquamacs-new-version-notify (v &optional beta url)
  ;; show right away and show when idle
  (condition-case nil
      (when url
	(setq aquamacs-download-url url)
	(global-set-key  [(control h) (u)] 'aquamacs-download-release))
    (error nil))

  (let ((msg (format "Get the new Aquamacs %s %s now from https://aquamacs.org!%s" v (if beta beta "")
		     (if url (substitute-command-keys "
Press \\[aquamacs-download-release] to download it.") "")
		     )))
    (message msg)
    (run-with-idle-timer 0 nil 'message msg)))


(defun aquamacs-download-release ()
  "Download the latest Aquamacs release in the default browser."
  (interactive)
  (if aquamacs-download-url
      (browse-url aquamacs-download-url)))

(defvar aquamacs-is-release-version nil)   ; Forward declaration for real
                                        ; one in site-start.el

(defun aquamacs-ask-donate ()
  "Ask user about donating to support Aquamacs."
  (when (and (fboundp 'x-popup-dialog)
             aquamacs-is-release-version
             (let ((donation-message
                    (concat "Welcome to a new version of Aquamacs. "
                            "Your support helps to keep the Aquamacs project going. "
                            "Please consider helping us by donating at https://aquamacs.org.\n"
                            "\n"
                            "(This reminder won't be displayed again in this version.)\n"
                            "\n"
                            "Would you like to see the donations site now?"
                            )))
               (x-popup-dialog t
                               `(,(fill-string donation-message 50)
                                 ("Donate" . t)
                                 no-cancel
                                 ("No" . nil)))))
    (aquamacs-donate)))

(defun aquamacs-welcome-notify ()
  ;; show right away and show when idle
  (run-with-idle-timer
   0 nil 'aquamacs-ask-donate))


(defvar aquamacs-check-update-time-period 3
  "Time to wait (in days) between online checks for update.")

(defvar aquamacs-check-update-timer nil)

(defun aquamacs-check-for-updates ()
  "Check for available updates.
Contact Aquamacs server and inquire about
available Aquamacs versions.

Type M-x aquamacs-check-version-information RET to
obtain information about the data sent to the server."
  (interactive)
  (unless aquamacs-version-check-url
    (error "Version checks disabled (aquamacs-version-check-url variable)."))
  (aquamacs-check-for-updates-if-necessary
   'force nil
   (if (interactive-p)
       (if (and last-nonmenu-event
		 (not (consp last-nonmenu-event)))
	   t 'gui) nil))
  ;; re-run the check after three days
  (if aquamacs-check-update-timer
      (cancel-timer aquamacs-check-update-timer))
  (let ((secs (* 86400 aquamacs-check-update-time-period)))
    (setq aquamacs-check-update-timer
	  (run-with-timer secs secs
			  'aquamacs-check-for-updates-if-necessary 'force 'nonewstart))))

(defun aquamacs-check-for-updates-if-necessary (&optional force-check no-new-start interactively)
  "Check (periodically) if there's an update for Aquamacs available,
and show user a message if there is.
Enter M-x aquamacs-check-version-information to see information about
transfered data."
  (protect
   (let (( call-number 0)
	 ( session-id (random t) )
	 ( today (date-to-day (current-time-string)))
	 ( last-update-check 0)
	 ( previous-version 0))

     (if (file-readable-p aquamacs-id-file)
	 (with-temp-buffer
	   (insert-file-contents-literally aquamacs-id-file)
					; (set-buffer buf)
					; (buffer-string)
	   (goto-char (point-min))
	   (setq call-number (or (number-at-point) 0) )
	   (goto-line 2)
	   (setq last-update-check (or (number-at-point) 0))
	   (goto-line 3)
	   (setq session-id (or (number-at-point) (random t)))
	   (goto-line 4)
	   (setq aquamacs-user-likes-beta (or (number-at-point) 0))
	   (goto-line 5)
	   ;; number-at-point doesn't like decimals
	   (setq previous-version (or (string-to-number
				       (thing-at-point 'line)) 0))
	   (if (eq previous-version 888) ;; upgrade compat.
	       (setq previous-version 0))
	   (goto-line 6)
	   ;; contains 888 if new version previously found
	   (setq force-check (or force-check (eq 888 (number-at-point))))))

     (let ((version (concat aquamacs-version aquamacs-minor-version)))
       (if (or (string-match "beta" version)
	       (string-match "rc" version)
	       (string-match "preview" version))
	   (setq aquamacs-user-likes-beta 1)))

     ;; show "what's new"
     (when (and (> previous-version 0)
		(> (- aquamacs-version-id previous-version) 0.0))
       (aquamacs-show-change-log)
       (aquamacs-welcome-notify))

     (if (or force-check (>= (- today last-update-check)  aquamacs-check-update-time-period))
	 (progn
	   (aquamacs-check-for-updates-internal interactively)
	   (setq last-update-check today)))
     (write-region (concat (number-to-string (+ (if no-new-start 0 1)
						(or call-number 0))) "\n"
						(number-to-string (or last-update-check 0)) "\n"
						(number-to-string (or session-id 0)) "\n"
						(if (> aquamacs-user-likes-beta 0) "1" "0") "\n"
						;; Keep the newest version seen, so running an
						;; older Aquamacs doesn't make the newer one
						;; show "what's new" again.
						(number-to-string (max previous-version aquamacs-version-id)) "\n"
						)

		   nil
		   aquamacs-id-file
		   nil
		   'shut-up
		   nil
		   nil)
     ;; store file
     )))



;; "&afpf=" (if aquamacs-auto-frame-parameters-flag "1" "0")
;; "&sfpm=" (if smart-frame-positioning-mode "1" "0")

(defun aquamacs-check-for-updates-internal (&optional interactively)
    (when aquamacs-version-check-url
      (require 'url)
      (condition-case nil
	  (progn
	    ;; Plain GET without a query string or cookies: the check
	    ;; sends no information about the user.
	    (setq aquamacs-version-check-buffer
		  (url-retrieve aquamacs-version-check-url
				'aquamacs-compare-version (list interactively)
				'silent 'inhibit-cookies))
	    ;; Make sure that Emacs won't ask to kill this process
	    ;; when quitting.
	    (let ((p (get-buffer-process aquamacs-version-check-buffer)))
	      (when p
		(set-process-query-on-exit-flag p nil))))
	(error nil)))
  nil)

; (aquamacs-check-for-updates-if-necessary t)

(global-set-key [ns-check-for-updates] 'aquamacs-check-for-updates)

(provide 'check-for-updates)
