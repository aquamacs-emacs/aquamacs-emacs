;; aquamacs-menu-tests.el — ERT structural tests for Aquamacs menu bar
;;
;; These tests verify that each Aquamacs menu item is bound to the
;; expected command (or submenu).  They are *structural* tests: they
;; check that `lookup-key' on the relevant keymap returns a menu-item
;; whose :command slot is the expected symbol.  They do NOT execute the
;; commands or test any UI behaviour.
;;
;; Run from the root of the source tree with:
;;   aquamacs/test/run-aquamacs-tests.sh "^aquamacs-menu-"
;; or, in a running Aquamacs, load this file and do
;;   (ert-run-tests-interactively "^aquamacs-menu-")
;;
;; Note: the menus are defined in
;;   aquamacs/src/site-lisp/macosx/aquamacs-menu.el
;; and set up by `aquamacs-setup', which does not run under --batch,
;; so these tests need an interactive Aquamacs session.

;;; Requirements

(require 'ert)

;;; Helper

(defun aquamacs-menu-test--command (keymap key)
  "Return the command bound to KEY in KEYMAP via a menu-item binding.
KEY must be a vector suitable for `lookup-key'.  If the binding is a
plain `menu-item' list, return its command symbol (third element).
If the binding is a keymap (i.e., a submenu), return that keymap.
If the binding is a symbol (command directly), return that symbol.
Otherwise return nil."
  (let ((binding (lookup-key keymap key)))
    (cond
     ;; (menu-item "Label" command ...) — standard menu-item form
     ((and (consp binding) (eq (car binding) 'menu-item))
      (nth 2 binding))
     ;; symbol — direct command binding
     ((symbolp binding) binding)
     ;; keymap — submenu
     ((keymapp binding) binding)
     (t nil))))

;;; File menu

(ert-deftest aquamacs-menu-file-new-buffer-other-frame ()
  "File > New Buffer in New Frame -> new-empty-buffer-other-frame."
  (should (eq (aquamacs-menu-test--command menu-bar-file-menu [new-file])
              'new-empty-buffer-other-frame)))

(ert-deftest aquamacs-menu-file-new-tab ()
  "File > New Buffer in New Tab -> new-tab."
  (should (eq (aquamacs-menu-test--command menu-bar-file-menu [make-tab])
              'new-tab)))

(ert-deftest aquamacs-menu-file-open ()
  "File > Open File... -> mac-key-open-file."
  (should (eq (aquamacs-menu-test--command menu-bar-file-menu [open-file])
              'mac-key-open-file)))

(ert-deftest aquamacs-menu-file-close ()
  "File > Close Window and Buffer -> close-window."
  (should (eq (aquamacs-menu-test--command menu-bar-file-menu [kill-buffer])
              'close-window)))

(ert-deftest aquamacs-menu-file-save ()
  "File > Save Buffer -> mac-key-save-file."
  (should (eq (aquamacs-menu-test--command menu-bar-file-menu [save-buffer])
              'mac-key-save-file)))

(ert-deftest aquamacs-menu-file-save-as ()
  "File > Save Buffer As... -> mac-key-save-file-as."
  (should (eq (aquamacs-menu-test--command menu-bar-file-menu [write-file])
              'mac-key-save-file-as)))

(ert-deftest aquamacs-menu-file-show-in-finder ()
  "File > Reveal in Finder -> mac-key-show-in-finder."
  (should (eq (aquamacs-menu-test--command menu-bar-file-menu [mac-show-in-finder])
              'mac-key-show-in-finder)))

(ert-deftest aquamacs-menu-file-save-session ()
  "File > Save Session As... -> revive-save-desktop."
  (should (eq (aquamacs-menu-test--command menu-bar-file-menu [revive-desktop-save])
              'revive-save-desktop)))

(ert-deftest aquamacs-menu-file-load-session ()
  "File > Load Session... -> revive-desktop."
  (should (eq (aquamacs-menu-test--command menu-bar-file-menu [revive-desktop-load])
              'revive-desktop)))

(ert-deftest aquamacs-menu-file-page-setup ()
  "File > Page Setup... -> aquamacs-page-setup."
  (should (eq (aquamacs-menu-test--command menu-bar-file-menu [aquamacs-page-setup])
              'aquamacs-page-setup)))

(ert-deftest aquamacs-menu-file-print ()
  "File > Print... -> aquamacs-print."
  (should (eq (aquamacs-menu-test--command menu-bar-file-menu [aquamacs-print])
              'aquamacs-print)))

(ert-deftest aquamacs-menu-file-no-print-submenu ()
  "File menu has no upstream lpr/PostScript Print submenu (GH #259, #260)."
  (should-not (lookup-key menu-bar-file-menu [print])))

;;; Edit menu

(ert-deftest aquamacs-menu-edit-undo ()
  "Edit > Undo -> aquamacs-undo."
  (should (eq (aquamacs-menu-test--command menu-bar-edit-menu [undo])
              'aquamacs-undo)))

(ert-deftest aquamacs-menu-edit-redo ()
  "Edit > Redo -> aquamacs-redo."
  (should (eq (aquamacs-menu-test--command menu-bar-edit-menu [redo])
              'aquamacs-redo)))

(ert-deftest aquamacs-menu-edit-cut ()
  "Edit > Cut -> clipboard-kill-region."
  (should (eq (aquamacs-menu-test--command menu-bar-edit-menu [cut])
              'clipboard-kill-region)))

(ert-deftest aquamacs-menu-edit-copy ()
  "Edit > Copy -> clipboard-kill-ring-save."
  (should (eq (aquamacs-menu-test--command menu-bar-edit-menu [copy])
              'clipboard-kill-ring-save)))

(ert-deftest aquamacs-menu-edit-copy-formatted ()
  "Edit > Copy Formatted -> copy-formatted."
  (should (eq (aquamacs-menu-test--command menu-bar-edit-menu [copy-formatted])
              'copy-formatted)))

(ert-deftest aquamacs-menu-edit-copy-as-pdf ()
  "Edit > Copy as PDF -> copy-as-pdf."
  (should (eq (aquamacs-menu-test--command menu-bar-edit-menu [copy-pdf])
              'copy-as-pdf)))

(ert-deftest aquamacs-menu-edit-paste ()
  "Edit > Paste -> clipboard-yank."
  (should (eq (aquamacs-menu-test--command menu-bar-edit-menu [paste])
              'clipboard-yank)))

(ert-deftest aquamacs-menu-edit-select-all ()
  "Edit > Select All -> mark-whole-buffer."
  (should (eq (aquamacs-menu-test--command menu-bar-edit-menu [mark-whole-buffer])
              'mark-whole-buffer)))

(ert-deftest aquamacs-menu-edit-fill ()
  "Edit > Wrap and Re-Format -> fill-paragraph-or-region."
  (should (eq (aquamacs-menu-test--command menu-bar-edit-menu [fill])
              'fill-paragraph-or-region)))

(ert-deftest aquamacs-menu-edit-unfill ()
  "Edit > Remove Hard Line Breaks -> unfill-paragraph-or-region."
  (should (eq (aquamacs-menu-test--command menu-bar-edit-menu [unfill])
              'unfill-paragraph-or-region)))

(ert-deftest aquamacs-menu-edit-count-words ()
  "Edit > Count Words -> aquamacs-count-words."
  (should (eq (aquamacs-menu-test--command menu-bar-edit-menu [count-words])
              'aquamacs-count-words)))

;;; Edit > Find submenu

(ert-deftest aquamacs-menu-find-isearch-forward ()
  "Edit > Find > Forward String... -> isearch-forward."
  (should (eq (aquamacs-menu-test--command menu-bar-i-search-menu [isearch-forward])
              'isearch-forward)))

(ert-deftest aquamacs-menu-find-repeat-forward ()
  "Edit > Find > Repeat Forward -> aquamacs-repeat-isearch."
  (should (eq (aquamacs-menu-test--command menu-bar-i-search-menu [isearch-repeat-forward])
              'aquamacs-repeat-isearch)))

(ert-deftest aquamacs-menu-find-repeat-backward ()
  "Edit > Find > Repeat Backward -> aquamacs-repeat-isearch-backward."
  (should (eq (aquamacs-menu-test--command menu-bar-i-search-menu [isearch-backward])
              'aquamacs-repeat-isearch-backward)))

(ert-deftest aquamacs-menu-find-use-region ()
  "Edit > Find > Use Region For Search -> aquamacs-use-selection-for-find."
  (should (eq (aquamacs-menu-test--command menu-bar-i-search-menu [isearch-use-region])
              'aquamacs-use-selection-for-find)))

;;; Edit > Go To submenu

(ert-deftest aquamacs-menu-goto-line ()
  "Edit > Find > Goto Line... -> goto-line."
  (should (eq (aquamacs-menu-test--command menu-bar-goto-menu [go-to-line])
              'goto-line)))

;;; Options menu

(ert-deftest aquamacs-menu-options-tabbar ()
  "Options > Show Tabs -> tabbar-mode."
  (should (eq (aquamacs-menu-test--command menu-bar-options-menu [tabbar])
              'tabbar-mode)))

(ert-deftest aquamacs-menu-options-oneonone ()
  "Options > Show Buffers in New Frames -> one-buffer-one-frame-mode."
  (should (eq (aquamacs-menu-test--command menu-bar-options-menu [oneonone])
              'one-buffer-one-frame-mode)))

(ert-deftest aquamacs-menu-options-system-appearance ()
  "Options > Follow System Light/Dark Appearance (GH #263)."
  (should (eq (aquamacs-menu-test--command menu-bar-options-menu
                                           [system-appearance])
              'aquamacs-system-appearance-mode)))

(ert-deftest aquamacs-menu-options-smart-spacing ()
  "Options > Smart Word Spacing -> menu-bar-text-mode-smart-spacing."
  (should (eq (aquamacs-menu-test--command menu-bar-options-menu [smart-spacing])
              'menu-bar-text-mode-smart-spacing)))

(ert-deftest aquamacs-menu-options-file-backups ()
  "Options > Make Backup Files -> toggle-make-backup-files."
  (should (eq (aquamacs-menu-test--command menu-bar-options-menu [file-backups])
              'toggle-make-backup-files)))

(ert-deftest aquamacs-menu-options-save ()
  "Options > Save Options -> aquamacs-menu-bar-options-save."
  (should (eq (aquamacs-menu-test--command menu-bar-options-menu [save])
              'aquamacs-menu-bar-options-save)))

;;; Options > User Interface > Show/Hide submenu

(ert-deftest aquamacs-menu-showhide-hl-line ()
  "Options > User Interface > Line Highlighting -> global-hl-line-mode."
  (should (eq (aquamacs-menu-test--command menu-bar-showhide-menu [hl-line-mode])
              'global-hl-line-mode)))

(ert-deftest aquamacs-menu-showhide-show-newlines ()
  "Options > User Interface > Show Newlines -> global-show-newlines-mode."
  (should (eq (aquamacs-menu-test--command menu-bar-showhide-menu [show-newlines-mode])
              'global-show-newlines-mode)))

(ert-deftest aquamacs-menu-showhide-show-paren ()
  "Options > User Interface > Paren Match Highlighting -> show-paren-mode."
  (should (eq (aquamacs-menu-test--command menu-bar-showhide-menu [highlight-paren-mode])
              'show-paren-mode)))

;;; Options > User Interface > Fringe submenu

(ert-deftest aquamacs-menu-fringe-small ()
  "Options > Fringe (Small Left) -> aquamacs-menu-bar-showhide-fringe-menu-customize-small."
  (should (eq (aquamacs-menu-test--command menu-bar-showhide-fringe-menu [small])
              'aquamacs-menu-bar-showhide-fringe-menu-customize-small)))

(ert-deftest aquamacs-menu-fringe-tiny ()
  "Options > Fringe (Tiny) -> aquamacs-menu-bar-showhide-fringe-menu-customize-tiny."
  (should (eq (aquamacs-menu-test--command menu-bar-showhide-fringe-menu [tiny])
              'aquamacs-menu-bar-showhide-fringe-menu-customize-tiny)))

(ert-deftest aquamacs-menu-fringe-default ()
  "Options > Fringe (Left and Right) -> menu-bar-showhide-fringe-menu-customize-reset."
  (should (eq (aquamacs-menu-test--command menu-bar-showhide-fringe-menu [default])
              'menu-bar-showhide-fringe-menu-customize-reset)))

;;; Options > Customize submenu

(ert-deftest aquamacs-menu-customize-top ()
  "Options > Customize Aquamacs > Top-level -> customize."
  (should (eq (aquamacs-menu-test--command menu-bar-custom-menu [customize])
              'customize)))

(ert-deftest aquamacs-menu-customize-aquamacs ()
  "Options > Customize Aquamacs > Aquamacs Options -> customize-aquamacs."
  (should (eq (aquamacs-menu-test--command menu-bar-custom-menu [customize-aquamacs])
              'customize-aquamacs)))

;;; Tools menu

(ert-deftest aquamacs-menu-tools-command-line ()
  "Tools > Install Command Line Tools -> aquamacs-install-command-line-tool."
  (should (eq (aquamacs-menu-test--command menu-bar-tools-menu [menu-tools-command-line-tool])
              'aquamacs-install-command-line-tool)))

;;; Windows menu — Zoom submenu

(ert-deftest aquamacs-menu-zoom-in ()
  "Windows > Zoom > Enlarge -> zoom-font."
  (should (eq (aquamacs-menu-test--command menu-bar-zoom-menu [zoom-in])
              'zoom-font)))

(ert-deftest aquamacs-menu-zoom-out ()
  "Windows > Zoom > Shrink -> zoom-font-out."
  (should (eq (aquamacs-menu-test--command menu-bar-zoom-menu [zoom-out])
              'zoom-font-out)))

;;; Windows menu — extras

(ert-deftest aquamacs-menu-window-split ()
  "Windows > Split Window -> aquamacs-split-window-vertically."
  (should (eq (aquamacs-menu-test--command menu-bar-window-extras-menu [split-window])
              'aquamacs-split-window-vertically)))

(ert-deftest aquamacs-menu-window-join ()
  "Windows > Join Windows -> aquamacs-join-windows."
  (should (eq (aquamacs-menu-test--command menu-bar-window-extras-menu [one-window])
              'aquamacs-join-windows)))

(ert-deftest aquamacs-menu-window-make-frame ()
  "Windows > Show Buffer in New Frame -> make-frame-command."
  (should (eq (aquamacs-menu-test--command menu-bar-window-extras-menu [make-frame])
              'make-frame-command)))

(ert-deftest aquamacs-menu-window-tile-v ()
  "Windows > Tile Frames Vertically -> tile-frames-vertically."
  (should (eq (aquamacs-menu-test--command menu-bar-window-extras-menu [tile-frames-v])
              'tile-frames-vertically)))

(ert-deftest aquamacs-menu-window-tile-h ()
  "Windows > Tile Frames Horizontally -> tile-frames-horizontally."
  (should (eq (aquamacs-menu-test--command menu-bar-window-extras-menu [tile-frames-h])
              'tile-frames-horizontally)))

(ert-deftest aquamacs-menu-window-full-frame ()
  "Windows > Full Screen Editing -> aquamacs-toggle-full-frame."
  (should (eq (aquamacs-menu-test--command menu-bar-window-extras-menu [full-frame])
              'aquamacs-toggle-full-frame)))

;;; Help menu

(ert-deftest aquamacs-menu-help-aquamacs-manual ()
  "Help > Aquamacs Manual -> aquamacs-user-help."
  (should (eq (aquamacs-menu-test--command menu-bar-help-menu [menu-aquamacs-help])
              'aquamacs-user-help)))

(ert-deftest aquamacs-menu-help-aquamacs-wiki ()
  "Help > Aquamacs Tips Wiki Online -> aquamacs-user-wiki."
  (should (eq (aquamacs-menu-test--command menu-bar-help-menu [menu-aquamacs-user-wiki])
              'aquamacs-user-wiki)))

(ert-deftest aquamacs-menu-help-aquamacs-homepage ()
  "Help > Aquamacs Homepage -> aquamacs-homepage."
  (should (eq (aquamacs-menu-test--command menu-bar-help-menu [menu-aquamacs-homepage])
              'aquamacs-homepage)))

(ert-deftest aquamacs-menu-help-emacs-manual ()
  "Help > Emacs Manual -> aquamacs-emacs-manual."
  (should (eq (aquamacs-menu-test--command menu-bar-help-menu [menu-aquamacs-emacs-manual])
              'aquamacs-emacs-manual)))

(ert-deftest aquamacs-menu-help-emacs-terminology ()
  "Help > Emacs Terminology -> search-emacs-glossary."
  (should (eq (aquamacs-menu-test--command menu-bar-help-menu [emacs-terminology])
              'search-emacs-glossary)))

;;; Help > Printable Reference Cards submenu

(ert-deftest aquamacs-menu-refcard-refcard ()
  "Help > Printable Reference Cards > GNU Emacs Ref Card -> show-refcard-refcard."
  (should (eq (aquamacs-menu-test--command menu-bar-help-refcards-menu [refcard])
              'show-refcard-refcard)))

(ert-deftest aquamacs-menu-refcard-dired ()
  "Help > Printable Reference Cards > Dired Ref Card -> show-refcard-dired-ref."
  (should (eq (aquamacs-menu-test--command menu-bar-help-refcards-menu [dired-ref])
              'show-refcard-dired-ref)))

(ert-deftest aquamacs-menu-refcard-calc ()
  "Help > Printable Reference Cards > GNU Calc Ref Card -> show-refcard-calccard."
  (should (eq (aquamacs-menu-test--command menu-bar-help-refcards-menu [calccard])
              'show-refcard-calccard)))

(ert-deftest aquamacs-menu-refcard-org ()
  "Help > Printable Reference Cards > Org-Mode Ref Card -> show-refcard-orgcard."
  (should (eq (aquamacs-menu-test--command menu-bar-help-refcards-menu [orgcard])
              'show-refcard-orgcard)))

(ert-deftest aquamacs-menu-refcard-survival ()
  "Help > Printable Reference Cards > Survival Guide -> show-refcard-survival."
  (should (eq (aquamacs-menu-test--command menu-bar-help-refcards-menu [survival])
              'show-refcard-survival)))

(ert-deftest aquamacs-menu-refcard-fr-refcard ()
  "Help > Printable Reference Cards > French Ref Card -> show-refcard-fr-refcard."
  (should (eq (aquamacs-menu-test--command menu-bar-help-refcards-menu [fr-refcard])
              'show-refcard-fr-refcard)))

(ert-deftest aquamacs-menu-refcard-fr-dired ()
  "Help > Printable Reference Cards > French Dired Ref Card -> show-refcard-fr-dired-ref."
  (should (eq (aquamacs-menu-test--command menu-bar-help-refcards-menu [fr-dired-ref])
              'show-refcard-fr-dired-ref)))

(ert-deftest aquamacs-menu-refcard-sk-refcard ()
  "Help > Printable Reference Cards > Slovak Ref Card -> show-refcard-sk-refcard."
  (should (eq (aquamacs-menu-test--command menu-bar-help-refcards-menu [sk-refcard])
              'show-refcard-sk-refcard)))

(ert-deftest aquamacs-menu-refcard-sk-dired ()
  "Help > Printable Reference Cards > Slovak Dired Ref Card -> show-refcard-sk-dired-ref."
  (should (eq (aquamacs-menu-test--command menu-bar-help-refcards-menu [sk-dired-ref])
              'show-refcard-sk-dired-ref)))

(ert-deftest aquamacs-menu-refcard-cs-refcard ()
  "Help > Printable Reference Cards > Czech Ref Card -> show-refcard-cs-refcard."
  (should (eq (aquamacs-menu-test--command menu-bar-help-refcards-menu [cs-refcard])
              'show-refcard-cs-refcard)))

(ert-deftest aquamacs-menu-refcard-cs-dired ()
  "Help > Printable Reference Cards > Czech Dired Ref Card -> show-refcard-cs-dired-ref."
  (should (eq (aquamacs-menu-test--command menu-bar-help-refcards-menu [cs-dired-ref])
              'show-refcard-cs-dired-ref)))

(ert-deftest aquamacs-menu-refcard-de-refcard ()
  "Help > Printable Reference Cards > German Ref Card -> show-refcard-de-refcard."
  (should (eq (aquamacs-menu-test--command menu-bar-help-refcards-menu [de-refcard])
              'show-refcard-de-refcard)))

(ert-deftest aquamacs-menu-refcard-pl-refcard ()
  "Help > Printable Reference Cards > Polish Ref Card -> show-refcard-pl-refcard."
  (should (eq (aquamacs-menu-test--command menu-bar-help-refcards-menu [pl-refcard])
              'show-refcard-pl-refcard)))

(ert-deftest aquamacs-menu-refcard-pt-br-refcard ()
  "Help > Printable Reference Cards > Portuguese Ref Card -> show-refcard-pt-br-refcard."
  (should (eq (aquamacs-menu-test--command menu-bar-help-refcards-menu [pt-br-refcard])
              'show-refcard-pt-br-refcard)))

(ert-deftest aquamacs-menu-refcard-ru-refcard ()
  "Help > Printable Reference Cards > Russian Ref Card -> show-refcard-ru-refcard."
  (should (eq (aquamacs-menu-test--command menu-bar-help-refcards-menu [ru-refcard])
              'show-refcard-ru-refcard)))

(provide 'aquamacs-menu-tests)
