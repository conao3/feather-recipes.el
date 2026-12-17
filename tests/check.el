;;; check.el --- Fail the batch check on documentation warnings  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'checkdoc)

(defun feather-recipes-test--checkdoc (files)
  "Run Checkdoc on FILES and exit unsuccessfully on diagnostics."
  (let ((failed nil))
    (dolist (file files)
      (with-temp-buffer
        (setq buffer-file-name (expand-file-name file))
        (insert-file-contents file)
        (emacs-lisp-mode)
        (let* ((buffer (generate-new-buffer " *checkdoc*"))
               (checkdoc-diagnostic-buffer (buffer-name buffer)))
          (unwind-protect
              (progn
                (checkdoc-current-buffer t)
                (with-current-buffer buffer
                  (goto-char (point-min))
                  (when (re-search-forward ":[0-9]+: " nil t)
                    (setq failed t)
                    (princ (buffer-string)))))
            (kill-buffer buffer)))))
    (when failed
      (kill-emacs 1))))

(feather-recipes-test--checkdoc command-line-args-left)
(setq command-line-args-left nil)

;;; check.el ends here
