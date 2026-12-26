;;; leaner-ts-search.el --- Lean editing facilities  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Naoya Yamashita
;; Author: Naoya Yamashita <conao3@gmail.com>

;; This program is free software: you can redistribute it and/or modify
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

;; Facilities used by `leaner-ts-mode'.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'url)
(require 'leaner-ts-mode)

(defcustom leaner-ts-loogle-url "https://loogle.lean-lang.org/json"
  "Endpoint used for interactive Loogle queries."
  :type 'string
  :group 'leaner-ts)

(defvar leaner-ts--module-cache (make-hash-table :test #'equal)
  "Cached module source tables keyed by project root.")

(defun leaner-ts--module-source (directory relative)
  "Find the source for RELATIVE module in a Lean library DIRECTORY."
  (let ((root (cond
               ((string-match "/\\.lake/build/lib/lean/?\\'" directory)
                (substring directory 0 (match-beginning 0)))
               ((string-match "/lib/lean/?\\'" directory)
                (concat (substring directory 0 (match-beginning 0)) "/src/lean"))
               (t directory))))
    (expand-file-name (concat relative ".lean") root)))

;; `parse-colon-path' reads an empty component as nil.  Lake keeps those from
;; an inherited variable, and they name no library directory.
(defun leaner-ts--lake-path (variable root)
  "Return the directories of path VARIABLE in the current `lake env' output.
Skip empty components and expand relative directories from ROOT."
  (goto-char (point-min))
  (when (re-search-forward (concat "^" variable "=\\(.*\\)$") nil t)
    (mapcar (lambda (directory) (expand-file-name directory root))
            (delq nil (parse-colon-path (string-trim (match-string 1)))))))

(defun leaner-ts--source-finder (directories)
  "Return a function finding the source of a relative module in DIRECTORIES.
Remember which directories hold each top-level module to limit file checks."
  (let ((owners (make-hash-table :test #'equal)))
    (lambda (relative)
      (let* ((top (car (split-string relative "/")))
             (candidates (gethash top owners :missing)))
        (when (eq candidates :missing)
          (setq candidates
                (puthash top (cl-remove-if-not
                              (lambda (directory)
                                (let ((path (expand-file-name top directory)))
                                  (or (file-directory-p path)
                                      (file-exists-p (concat path ".lean")))))
                              directories)
                         owners)))
        (cl-some (lambda (directory)
                   (let ((file (expand-file-name (concat relative ".lean") directory)))
                     (and (file-exists-p file) file)))
                 candidates)))))

(defun leaner-ts--project-source-roots (directories root)
  "Return the source DIRECTORIES inside project ROOT, deepest first.
Return ROOT alone when there are none."
  (let ((true-root (file-truename root)))
    (or (sort (cl-loop for directory in directories
                       for relative = (file-relative-name (file-truename directory) true-root)
                       unless (or (file-name-absolute-p relative)
                                  (string-match-p "\\`\\.\\.\\(?:/\\|\\'\\)" relative))
                       collect (file-name-as-directory (expand-file-name relative root)))
              (lambda (a b) (> (length a) (length b))))
        (list root))))

(defun leaner-ts--modules (&optional refresh root)
  "Return the current Lake project's module table, optionally REFRESH it.
When ROOT is non-nil, index that project root without prompting."
  (let* ((root (file-name-as-directory
                (expand-file-name (or root (project-root (project-current t))))))
         (cached (if refresh :missing (gethash root leaner-ts--module-cache :missing))))
    (if (not (eq cached :missing))
        cached
      (let ((default-directory root)
            (table (make-hash-table :test #'equal))
            library-directories source-directories source-roots find-source)
        (with-temp-buffer
          (unless (eq 0 (process-file "lake" nil t nil "env"))
            (error "Could not read Lake's module path: %s" (buffer-string)))
          (setq library-directories (leaner-ts--lake-path "LEAN_PATH" root)
                source-directories (leaner-ts--lake-path "LEAN_SRC_PATH" root)))
        (setq find-source (leaner-ts--source-finder source-directories)
              source-roots (leaner-ts--project-source-roots source-directories root))
        (dolist (directory library-directories)
          (when (file-directory-p directory)
            (dolist (file (directory-files-recursively directory "\\.olean\\'"))
              (let* ((relative (file-name-sans-extension (file-relative-name file directory)))
                     (name (replace-regexp-in-string "/" "." relative)))
                (unless (gethash name table)
                  (puthash name (or (funcall find-source relative)
                                    (leaner-ts--module-source directory relative))
                           table))))))
        (dolist (file (directory-files-recursively
                       root "\\.lean\\'" nil
                       (lambda (dir)
                         (not (member (file-name-nondirectory (directory-file-name dir))
                                      '(".lake" ".git" ".claude-dev"))))))
          (unless (member (file-name-nondirectory file) '("lakefile.lean"))
            (let* ((source-root (cl-find-if (lambda (dir) (string-prefix-p dir file)) source-roots))
                   (name (replace-regexp-in-string
                          "/" "." (file-name-sans-extension
                                   (file-relative-name file (or source-root root))))))
              ;; A file outside every source root must not hide a real module.
              (when (or source-root (not (gethash name table)))
                (puthash name file table)))))
        (puthash root
                 (sort (cl-loop for name being the hash-keys of table
                                using (hash-values source) collect (cons name source))
                       (lambda (a b) (string-lessp (car a) (car b))))
                 leaner-ts--module-cache)))))

;; Listing many candidates makes a linear lookup per annotation quadratic, but
;; an index costs more than it saves for a short list.
(defun leaner-ts--module-lookup (modules)
  "Return a lookup function for MODULES, indexing after 32 lookups."
  (let ((calls 0) index)
    (lambda (name)
      (cond
       (index (gethash name index))
       ((< calls 32)
        (setq calls (1+ calls))
        (cdr (assoc name modules)))
       (t
        (setq index (make-hash-table :test #'equal :size (length modules)))
        (pcase-dolist (`(,module . ,source) modules)
          (unless (gethash module index)
            (puthash module source index)))
        (gethash name index))))))

(defun leaner-ts--module-table (modules)
  "Return a completion table with metadata for MODULES."
  (lambda (string predicate action)
    (if (eq action 'metadata)
        `(metadata
          (category . leaner-ts-module)
          (annotation-function . ,(let ((lookup (leaner-ts--module-lookup modules)))
                                    (lambda (name) (concat "  " (funcall lookup name)))))
          (group-function . ,(lambda (name transform)
                               (if transform name (car (split-string name "\\."))))))
      (complete-with-action action modules string predicate))))

(defun leaner-ts-module-completion-at-point ()
  "Complete a module name following Lean's import command."
  (when (and (not (nth 8 (syntax-ppss)))
             (save-excursion
               (re-search-backward "^[ \t]*\\(?:public[ \t]+\\)?\\(?:meta[ \t]+\\)?import[ \t]+\\(?:all[ \t]+\\)?[[:alnum:]_.' ]*\\="
                                   (line-beginning-position) t)))
    (when-let* ((project (project-current nil))
                (modules (condition-case nil
                             (leaner-ts--modules nil (project-root project))
                           (error nil))))
      (let ((end (point))
            (start (save-excursion (skip-chars-backward "[:alnum:]_.'") (point))))
        (list start end (leaner-ts--module-table modules) :exclusive 'no)))))

;;;###autoload
(defun leaner-ts-find-module (&optional refresh)
  "Find a Lean module's source, rebuilding the index with prefix REFRESH."
  (interactive "P")
  (let* ((modules (leaner-ts--modules refresh))
         (name (completing-read "Lean module: " (leaner-ts--module-table modules) nil t)))
    (when (string-empty-p name)
      (user-error "No module selected"))
    (let ((source (cdr (assoc name modules))))
      (unless (and source (file-readable-p source))
        (user-error "Source is unavailable for module %s: %s" name source))
      (find-file source))))

(defun leaner-ts--loogle-table (hits)
  "Return a completion table with types and modules from Loogle HITS."
  (let ((names (mapcar (lambda (hit) (plist-get hit :name)) hits)))
    (lambda (string predicate action)
      (if (eq action 'metadata)
          `(metadata
            (category . leaner-ts-declaration)
            (annotation-function
             . ,(lambda (name)
                  (let ((hit (cl-find name hits :test #'equal
                                      :key (lambda (item) (plist-get item :name)))))
                    (concat "  " (string-trim (or (plist-get hit :type) ""))))))
            (group-function
             . ,(lambda (name transform)
                  (if transform name
                    (plist-get (cl-find name hits :test #'equal
                                        :key (lambda (item) (plist-get item :name))) :module)))))
        (complete-with-action action names string predicate)))))

(defun leaner-ts--loogle-select (data marker)
  "Select a declaration from Loogle DATA and insert it at MARKER."
  (unwind-protect
      (if-let* ((hits (plist-get data :hits)))
          (when (marker-buffer marker)
            (let ((name (completing-read "Lean declaration: " (leaner-ts--loogle-table hits) nil t)))
              (with-current-buffer (marker-buffer marker)
                (goto-char marker) (insert name))))
        (user-error "%s" (or (plist-get data :error) "Loogle found no declarations")))
    (set-marker marker nil)))

;;;###autoload
(defun leaner-ts-search (query)
  "Search Loogle for QUERY, then select a declaration to insert."
  (interactive (list (read-string "Loogle query: " (thing-at-point 'symbol t))))
  (let ((marker (copy-marker (point) t))
        (url-request-extra-headers '(("User-Agent" . "leaner-ts-mode/0.5.0"))))
    (url-retrieve
     (concat leaner-ts-loogle-url "?q=" (url-hexify-string query))
     (lambda (status)
       (unwind-protect
           (if (plist-get status :error)
               (progn (set-marker marker nil)
                      (message "Loogle request failed: %s" (plist-get status :error)))
             (goto-char (point-min))
             (re-search-forward "\r?\n\r?\n")
             (let ((data (json-parse-buffer :object-type 'plist :array-type 'list
                                            :null-object nil :false-object nil)))
               (run-at-time 0 nil #'leaner-ts--loogle-select data marker)))
         (kill-buffer (current-buffer)))) nil t t)))

(provide 'leaner-ts-search)

;;; leaner-ts-search.el ends here
