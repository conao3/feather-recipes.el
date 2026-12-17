;;; feather-recipes.el --- Generate Feather recipe catalogs  -*- lexical-binding: t; -*-

;; Author: Naoya Yamashita
;; SPDX-License-Identifier: GPL-3.0-or-later
;; URL: https://github.com/conao3/feather-recipes.el

;;; Commentary:

;; Convert local recipe JSON into the Lisp data consumed by Feather.
;; See the Makefile for the command-line entry point.

;;; Code:

(require 'json)

(defun feather-plist-get (plist key &optional default)
  "Look up KEY in PLIST, and return the matching value.
If KEY is absent, return DEFAULT (nil if not specified)."
  (if (plist-member plist key)
      (plist-get plist key)
    default))

(defun feather-recipes--entry (recipe detailed)
  "Return the Lisp representation of RECIPE.
When DETAILED is non-nil, include descriptive metadata."
  (let ((fetcher (plist-get recipe :fetcher))
        (props (plist-get recipe :props)))
    (append
     (list :fetcher fetcher
           :repo (plist-get recipe (if (equal fetcher "git") :url :repo))
           :files (plist-get recipe :files)
           :deps (plist-get recipe :deps))
     (when (plist-member recipe :branch)
       (list :branch (plist-get recipe :branch)))
     (when detailed
       (list :description (plist-get recipe :desc)
             :url (plist-get props :url)
             :keywords (plist-get props :keywords)
             :authors (plist-get props :authors)
             :maintainer (plist-get props :maintainer))))))

(defun feather-recipes--catalog (input detailed)
  "Read recipe JSON from INPUT and return a hash table with symbol keys.
When DETAILED is non-nil, include descriptive metadata."
  (let* ((json-object-type 'plist)
         (json-array-type 'list)
         (json-key-type 'keyword)
         (recipes (json-read-file input))
         (catalog (make-hash-table :test 'eq)))
    (while recipes
      (let* ((key (pop recipes))
             (recipe (pop recipes))
             (fetcher (plist-get recipe :fetcher)))
        (if (member fetcher '("git" "github" "gitlab" "bitbucket"))
            (puthash (intern (substring (symbol-name key) 1))
                     (feather-recipes--entry recipe detailed)
                     catalog)
          (message "Skipping %s with unsupported fetcher %s" key fetcher))))
    catalog))

(defun feather-recipes--write-catalog (catalog output list-format)
  "Write CATALOG to OUTPUT as readable Emacs Lisp data.
When LIST-FORMAT is non-nil, write a quoted list instead of a hash table."
  (let ((name (file-name-nondirectory output))
        (print-escape-newlines t)
        (print-length nil)
        (print-level nil)
        (first t))
    (with-temp-file output
      (insert (format ";;; %s --- Feather recipe data  -*- lexical-binding: t -*-\n"
                      name)
              "\n;;; Commentary:\n\n"
              ";; Generated recipe data for Feather.  Do not edit by hand.\n"
              "\n;;; Code:\n\n"
              (if list-format "'(" "#s(hash-table test eq data\n  ("))
      (maphash (lambda (key value)
                 (unless first
                   (insert (if list-format "\n  " "\n   ")))
                 (setq first nil)
                 (insert (prin1-to-string key) " " (prin1-to-string value)))
               catalog)
      (insert (if list-format ")\n" "))\n")
              (format "\n;;; %s ends here\n" name)))))

(defun feather-recipes--format-source (file)
  "Retain the legacy formatting of single-line JSON source FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (when (= (count-lines (point-min) (point-max)) 1)
      (goto-char (point-min))
      (forward-char)
      (condition-case nil
          (while t
            (forward-sexp)
            (forward-sexp)
            (forward-char)
            (newline)
            (insert " "))
        ((scan-error end-of-buffer) nil))
      (let ((coding-system-for-write buffer-file-coding-system))
        (write-region (point-min) (point-max) file nil 'silent)))))

(defun feather-recipes--run-script ()
  "Generate a catalog using the positional command-line arguments."
  (let* ((directory (file-name-directory load-file-name))
         (input (nth 0 command-line-args-left))
         (output (nth 1 command-line-args-left))
         (detail (nth 2 command-line-args-left))
         (list-format (nth 3 command-line-args-left)))
    (unless (and input output)
      (error "Expected an input JSON file and an output Lisp file"))
    (let ((input (concat directory input))
          (output (concat directory output)))
      (unless (and (file-readable-p input)
                   (file-writable-p input)
                   (file-writable-p output))
        (error "Cannot read or write %s, or cannot write %s" input output))
      (feather-recipes--write-catalog
       (feather-recipes--catalog input (and detail (not (equal detail "nil"))))
       output
       (and list-format (not (equal list-format "nil"))))
      (feather-recipes--format-source input))))

(let ((script (cadr (member "-scriptload" command-line-args))))
  (when (and noninteractive script load-file-name
             (file-equal-p script load-file-name))
    (feather-recipes--run-script)))

(provide 'feather-recipes)

;;; feather-recipes.el ends here
