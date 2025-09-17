;;; p-path.el --- Path construction macro with mixed string and symbol components -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Robert Rose

;; Author: Robert Rose <overclucker@gmail.com>
;; Version: 1.0.0
;; Package-Requires: ((emacs "24.3") (cl-lib "0.5"))
;; Keywords: convenience, files, paths
;; URL: https://github.com/overclucker/p-path

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This package provides the `p-path' macro for constructing file paths from
;; mixed string, symbol, and variable components.  Symbols like `/' are
;; converted to their string names, empty path components are removed,
;; and paths are joined with a configurable separator (default "/").

;; The macro supports an optional :separator keyword to specify different
;; path separators (e.g., "\\" for Windows paths).

;; Examples:
;;   (p-path "foo" / "bar" / bazz)                    ; => "foo/bar/bazz"
;;   (p-path "foo/bar" / bazz)                        ; => "foo/bar/bazz"
;;   (p-path "foo//bar" /baz/)                        ; => "foo/bar/baz/"
;;   (p-path ,user-emacs-directory / foo)             ; => "~/.emacs.d/foo"
;;   (p-path C: / Windows / System32 :separator "\\") ; => "C:\\Windows\\System32"

;;; Code:

(require 'cl-lib)

;;;###autoload;

(cl-defun p-join-and-shrink (parts &optional (separator "/"))
  "Helper function to join a list of path PARTS, removing empty components."
  (let* ((has-leading-slash (and (> (length parts) 0)
                                 (string-prefix-p "/" (car parts))))
         (has-trailing-slash (and (> (length parts) 0)
                                  (string-suffix-p "/" (car (last parts)))))
         (cleaned-parts (seq-remove #'string-empty-p
                                    (cl-loop for part in parts
                                          append (split-string part "/" t))))
         (result (mapconcat #'identity cleaned-parts separator)))
    (concat (if has-leading-slash separator "")
            result
            (if has-trailing-slash separator ""))))

(defmacro p-path (&rest body)
  "Construct a file path from string, symbol, and variable components.
  Symbols, such as `/' , are converted to their string names.
  Empty path components are removed and joined with a single slash.

  Optional keyword :separator can be used to specify a different path separator.
  Default separator is \"/\"."
  (let* ((separator "/")
         (path-components
          (let ((components '())
                (items body))
            (while items
              (let ((item (car items)))
                (if (eq item :separator)
                    (progn
                      (setq separator (cadr items))
                      (setq items (cddr items)))
                  (progn
                    (push item components)
                    (setq items (cdr items))))))
            (nreverse components)))
         (prepared-parts
          (cl-loop for component in path-components
                   collect
                   (cond ((stringp component) `',component)
                         ((and (symbolp component)
                               (not (eq component '/))
                               (not (eq component '..)))
                          `(if (boundp ',component)
                               (symbol-value ',component)
                             ,(symbol-name component)))
                         ((symbolp component) (symbol-name component))
                         (t component)))))
    `(p-join-and-shrink (list ,@prepared-parts) ,separator)))

(cl-defun p-add-to-env-path (new-path &key (before t) (after nil))
  "Adds `PATH' to PATH environment and updates exec-path.
Accepts keywords `:before' and `:after' with values `t' or `nil'."
  (let* ((path (split-string
		(getenv "PATH") ";"))
	 
	 (path (if (or (not before)
		       after)
		   (nreverse (cons new-path (nreverse path)))
		 (cons new-path path)))
	 
	 (path (seq-uniq path)))
    
    (setq exec-path path)
    (setenv "PATH" (mapconcat #'identity path ";"))))

(provide 'p-path)

;;; p-path.el ends here
