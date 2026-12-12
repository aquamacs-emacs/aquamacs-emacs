;;; aquamacs-system-appearance.el --- Follow the macOS light/dark appearance  -*- lexical-binding: t -*-

;; Keywords: aquamacs, faces, themes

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
;; along with GNU Emacs; see the file COPYING.  If not, see
;; <https://www.gnu.org/licenses/>.

;;; Commentary:

;; macOS 10.14 and later let the user switch between a light and a
;; dark appearance, either by hand or automatically during the day.
;; The NS port records the current appearance in
;; `ns-system-appearance' (`light' or `dark') and runs the abnormal
;; hook `ns-system-appearance-change-functions' whenever it changes.
;;
;; This file provides the user-level behavior on top of that:
;; `aquamacs-system-appearance-mode', a global minor mode which, when
;; enabled, switches between the custom themes listed in
;; `aquamacs-system-appearance-light-themes' and
;; `aquamacs-system-appearance-dark-themes'.  The mode is off by
;; default, so Aquamacs does not change its colors unless asked to.
;;
;; For anything other than switching themes, add a function to
;; `ns-system-appearance-change-functions' directly; it receives the
;; new appearance as its argument.

;;; Code:

(defvar ns-system-appearance)
(defvar ns-system-appearance-change-functions)

(defgroup aquamacs-system-appearance nil
  "Follow the light or dark appearance chosen in macOS System Settings."
  :group 'Aquamacs
  :group 'faces
  :prefix "aquamacs-system-appearance-")

(defvar aquamacs-system-appearance--applying nil
  "Non-nil while `aquamacs-system-appearance-apply' is running.
Enabling a theme re-applies the user's customized variables, which
include the options of this file and `aquamacs-system-appearance-mode';
this prevents re-entering from there.")

(defun aquamacs-system-appearance--set-and-apply (symbol value)
  "Set SYMBOL to VALUE; re-apply themes if following the system appearance.
Themes removed from the list are disabled."
  (let* ((old (and (default-boundp symbol) (default-value symbol)))
         (changed (not (equal value old))))
    (set-default symbol value)
    (when (and changed
               (bound-and-true-p aquamacs-system-appearance-mode)
               (not aquamacs-system-appearance--applying))
      (let ((aquamacs-system-appearance--applying t))
        (dolist (theme old)
          (unless (memq theme value)
            (disable-theme theme))))
      (aquamacs-system-appearance-apply))))

(defcustom aquamacs-system-appearance-light-themes nil
  "Custom themes to enable while macOS uses the light appearance.
Themes earlier in the list take precedence over later ones.  When
nil, the light appearance uses the Aquamacs default colors (and any
themes that are not listed for the dark appearance).
Only used when `aquamacs-system-appearance-mode' is enabled."
  :type '(repeat (symbol :tag "Theme"))
  :set #'aquamacs-system-appearance--set-and-apply
  :initialize #'custom-initialize-default
  :group 'aquamacs-system-appearance)

(defcustom aquamacs-system-appearance-dark-themes '(modus-vivendi)
  "Custom themes to enable while macOS uses the dark appearance.
Themes earlier in the list take precedence over later ones.
Only used when `aquamacs-system-appearance-mode' is enabled."
  :type '(repeat (symbol :tag "Theme"))
  :set #'aquamacs-system-appearance--set-and-apply
  :initialize #'custom-initialize-default
  :group 'aquamacs-system-appearance)

(defun aquamacs-system-appearance ()
  "Return the current macOS appearance, `light' or `dark'."
  (if (eq (bound-and-true-p ns-system-appearance) 'dark) 'dark 'light))

(defun aquamacs-system-appearance--enable-theme (theme)
  "Enable THEME, loading it first if necessary.  Report errors as messages."
  (condition-case err
      ;; `custom-theme-p' is not enough: packages such as modus-themes
      ;; declare their themes before loading them, and enabling a
      ;; declared but unloaded theme enables an empty theme.
      (if (and (custom-theme-p theme)
               (or (featurep (get theme 'theme-feature))
                   (get theme 'theme-settings)))
          (enable-theme theme)
        ;; The user named this theme explicitly, so do not ask for
        ;; confirmation, which would be inappropriate from a timer.
        (load-theme theme t))
    (error (message "Could not enable theme `%s': %s"
                    theme (error-message-string err)))))

(defun aquamacs-system-appearance-apply (&optional appearance)
  "Enable the custom themes configured for APPEARANCE.
APPEARANCE is `light' or `dark' and defaults to the current macOS
appearance.  Themes configured only for the other appearance are
disabled, then those in `aquamacs-system-appearance-light-themes' or
`aquamacs-system-appearance-dark-themes' are enabled."
  (interactive)
  (let* ((aquamacs-system-appearance--applying t)
         (appearance (or appearance (aquamacs-system-appearance)))
         (wanted (if (eq appearance 'dark)
                     aquamacs-system-appearance-dark-themes
                   aquamacs-system-appearance-light-themes))
         (unwanted (if (eq appearance 'dark)
                       aquamacs-system-appearance-light-themes
                     aquamacs-system-appearance-dark-themes)))
    (dolist (theme unwanted)
      (unless (memq theme wanted)
        (disable-theme theme)))
    ;; Enable in reverse, so that the first theme in the list ends up
    ;; with the highest precedence.
    (dolist (theme (reverse wanted))
      (aquamacs-system-appearance--enable-theme theme))))

(defun aquamacs-system-appearance--changed (appearance)
  "Handle a change of the macOS appearance to APPEARANCE."
  (aquamacs-system-appearance-apply appearance))

;;;###autoload
(define-minor-mode aquamacs-system-appearance-mode
  "Follow the light or dark appearance chosen in macOS.
When enabled, Aquamacs switches between the custom themes in
`aquamacs-system-appearance-light-themes' and
`aquamacs-system-appearance-dark-themes' whenever macOS switches
between its light and dark appearance, and once right away.

Disabling the mode leaves the currently enabled themes in place.

To do something other than switching themes, add a function to
`ns-system-appearance-change-functions'; it is called with the new
appearance, `light' or `dark'.

This mode is part of Aquamacs Emacs, http://aquamacs.org."
  :global t
  :init-value nil
  :group 'aquamacs-system-appearance
  (if aquamacs-system-appearance-mode
      (progn
        (add-hook 'ns-system-appearance-change-functions
                  #'aquamacs-system-appearance--changed)
        (unless aquamacs-system-appearance--applying
          (aquamacs-system-appearance-apply)))
    (remove-hook 'ns-system-appearance-change-functions
                 #'aquamacs-system-appearance--changed)))

(provide 'aquamacs-system-appearance)

;;; aquamacs-system-appearance.el ends here
