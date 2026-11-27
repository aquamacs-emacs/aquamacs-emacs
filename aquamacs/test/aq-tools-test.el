;;; aquamacs-tools-tests.el --- Tests for aquamacs-tools.el -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'aquamacs-tools)

(ert-deftest aquamacs-tools-test-new-empty-buffer-timestamp-collision ()
  "Two buffers created within the same clock-minute must not error,
and the second should get a counter-disambiguated creation time."
  (let ((aquamacs--new-buffer-last-timestamp nil)
        (aquamacs--new-buffer-timestamp-counter 0)
        (aquamacs-untitled-buffer-creation-time nil)
        buf1 buf2)
    (cl-letf (((symbol-function 'format-time-string) (lambda (&rest _) "01010000Z"))
              ((symbol-function 'switch-to-buffer-other-frame)
               (lambda (buf) (set-buffer buf))))
      (unwind-protect
          (progn
            (new-empty-buffer t)
            (setq buf1 (current-buffer))
            (should (equal aquamacs-untitled-buffer-creation-time "01010000Z"))
            (should (equal aquamacs--new-buffer-timestamp-counter 0))

            ;; Second buffer, same (mocked) minute -> the collision branch,
            ;; where the bug lived.
            (new-empty-buffer t)
            (setq buf2 (current-buffer))
            (should (equal aquamacs--new-buffer-timestamp-counter 1))
            (should (equal aquamacs-untitled-buffer-creation-time "01010000Z.1")))
        (when (buffer-live-p buf1) (kill-buffer buf1))
        (when (buffer-live-p buf2) (kill-buffer buf2))))))

(provide 'aquamacs-tools-tests)
