;;; feather-recipes-test.el --- Test Feather recipe generation  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'feather-recipes)

(defconst feather-recipes-test--root
  (file-name-directory
   (directory-file-name (file-name-directory load-file-name)))
  "Directory of the source tree containing the test fixtures.")

(defconst feather-recipes-test--json
  (concat
   "{\"@\": {\"fetcher\": \"github\", \"repo\": \"example/at\","
   " \"branch\": null, \"props\": {\"authors\": [\"Example\"]}},"
   " \"unusual key\": {\"fetcher\": \"git\","
   " \"url\": \"https://example.invalid/git\", \"desc\": \"@ (:fetcher\\nnext line\"},"
   " \"second\": {\"fetcher\": \"gitlab\", \"repo\": \"example/second\"},"
   " \"last\": {\"fetcher\": \"bitbucket\", \"repo\": \"example/last\"},"
   " \"skipped\": {\"fetcher\": \"wiki\"}}\n")
  "Synthetic archive for exercising recipe conversion without networking.")

(defmacro feather-recipes-test--with-directory (&rest body)
  "Execute BODY in a temporary directory named by the variable directory."
  (declare (indent 0))
  (list 'let (list (list 'directory
                        '(make-temp-file
                          (expand-file-name "feather-test-" default-directory)
                          t)))
        (list 'unwind-protect (cons 'progn body)
              '(delete-directory directory t))))

(defun feather-recipes-test--read (file)
  "Read the first Lisp object in FILE without evaluating it."
  (with-temp-buffer
    (insert-file-contents file)
    (read (current-buffer))))

(defun feather-recipes-test--write (file string)
  "Write STRING to FILE."
  (with-temp-file file
    (insert string)))

(ert-deftest feather-recipes-test-plist-default ()
  "Keep the public helper's distinction between a nil value and absence."
  (should (equal (feather-plist-get '(:a "value") :a 'default) "value"))
  (should-not (feather-plist-get '(:a nil) :a 'default))
  (should (eq (feather-plist-get '(:a nil) :b 'default) 'default))
  (should-not (feather-plist-get nil :b)))

(ert-deftest feather-recipes-test-serializes-four-modes ()
  "Check plain and detailed catalogs in both supported representations."
  (feather-recipes-test--with-directory
    (let ((input (expand-file-name "input.json" directory))
          (output (expand-file-name "output.el" directory))
          (unusual (intern "unusual key")))
      (feather-recipes-test--write input feather-recipes-test--json)
      (dolist (detailed '(nil t))
        (let ((catalog (feather-recipes--catalog input detailed)))
          (should (= (hash-table-count catalog) 4))
          (should-not (gethash 'skipped catalog))
          (should (equal (plist-get (gethash unusual catalog) :repo)
                         "https://example.invalid/git"))
          (should (equal (plist-get (gethash '@ catalog) :repo) "example/at"))
          (should (plist-member (gethash '@ catalog) :branch))
          (should-not (plist-member (gethash unusual catalog) :branch))
          (if detailed
              (progn
                (should (equal (plist-get (gethash '@ catalog) :authors)
                               '("Example")))
                (should (equal (plist-get (gethash unusual catalog) :description)
                               "@ (:fetcher\nnext line")))
            (should-not (plist-member (gethash '@ catalog) :description)))
          (dolist (list-format '(nil t))
            (feather-recipes--write-catalog catalog output list-format)
            (let* ((form (feather-recipes-test--read output))
                   (observed (if list-format (make-hash-table :test 'eq) form)))
              (when list-format
                (should (eq (car form) 'quote))
                (let ((entries (cadr form)))
                  (while entries
                    (let ((key (pop entries)))
                      (puthash key (pop entries) observed)))))
              (should (eq (hash-table-test observed) 'eq))
              (should (= (hash-table-count observed) (hash-table-count catalog)))
              (maphash (lambda (key value)
                         (should (equal (gethash key observed) value)))
                       catalog))))))))

(ert-deftest feather-recipes-test-empty-catalog ()
  "Generate valid data when every record has an unsupported fetcher."
  (feather-recipes-test--with-directory
    (let ((input (expand-file-name "input.json" directory))
          (output (expand-file-name "output.el" directory)))
      (feather-recipes-test--write input "{\"skip\": {\"fetcher\": \"wiki\"}}\n")
      (let ((catalog (feather-recipes--catalog input nil)))
        (feather-recipes--write-catalog catalog output nil)
        (should (= (hash-table-count (feather-recipes-test--read output)) 0))
        (feather-recipes--write-catalog catalog output t)
        (should (equal (feather-recipes-test--read output) '(quote nil)))))))

(ert-deftest feather-recipes-test-script-from-another-directory ()
  "Exercise the public script invocation with relative paths and flags."
  (feather-recipes-test--with-directory
    (let ((script (expand-file-name "feather-recipes.el" directory))
          (input (expand-file-name "archive with spaces.json" directory))
          (output (expand-file-name "catalog with spaces.el" directory))
          (emacs (expand-file-name invocation-name invocation-directory)))
      (copy-file (expand-file-name "feather-recipes.el"
                                   feather-recipes-test--root) script)
      (feather-recipes-test--write input feather-recipes-test--json)
      (with-temp-buffer
        (should (= (call-process emacs nil t nil "-Q" "--script" script
                                 (file-name-nondirectory input)
                                 (file-name-nondirectory output) "detail" "list")
                   0)))
      (let ((data (cadr (feather-recipes-test--read output))))
        (should (equal (plist-get (plist-get data '@) :authors)
                       '("Example"))))
      (let ((catalog (feather-recipes--catalog input t)))
        (should (= (hash-table-count catalog) 4))
        (should (equal (gethash 'second catalog)
                       (plist-get (cadr (feather-recipes-test--read output))
                                  'second))))
      (with-temp-buffer
        (should-not (zerop (call-process emacs nil t nil "-Q" "--script" script)))
        (should (string-match-p "Expected an input JSON file" (buffer-string)))))))

(ert-deftest feather-recipes-test-checked-in-catalogs ()
  "Check that the twelve tracked catalogs still read as the original types."
  (dolist (directory '("recipes" "detail"))
    (dolist (source '("lite" "melpa" "melpa_stable"))
      (let* ((table-file (expand-file-name (concat directory "/" source ".el")
                                           feather-recipes-test--root))
             (list-file (expand-file-name (concat directory "/" source "-list.el")
                                          feather-recipes-test--root))
             (table (feather-recipes-test--read table-file))
             (form (feather-recipes-test--read list-file))
             (entries (cadr form)))
        (should (hash-table-p table))
        (should (eq (hash-table-test table) 'eq))
        (should (eq (car form) 'quote))
        (should (= (hash-table-count table) (/ (length entries) 2)))
        (while entries
          (let ((key (pop entries)))
            (should (equal (gethash key table) (pop entries)))))))))

(provide 'feather-recipes-test)

;;; feather-recipes-test.el ends here
