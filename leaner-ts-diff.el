;;; leaner-ts-diff.el --- Tactic proof state differences  -*- lexical-binding: t; -*-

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

(require 'leaner-ts-lsp)
(require 'diff-mode)

(defun leaner-ts-diff--bounds ()
  "Return the active region or the tactic segment around point."
  (if (use-region-p)
      (cons (region-beginning) (region-end))
    (save-excursion
      (let ((here (point)) (end (line-end-position)) start)
        (back-to-indentation)
        ;; Skip a Lean proof bullet before the tactic.
        (when (eq (char-after) #xB7)
          (forward-char))
        (setq start (point))
        (while (re-search-forward "\\_<by\\_>\\|;\\|--" end t)
          (unless (nth 8 (save-match-data (save-excursion (syntax-ppss (match-beginning 0)))))
            (cond
             ((or (equal (match-string 0) "--") (> (point) here))
              (setq end (match-beginning 0))
              (goto-char end))
             (t (setq start (point))))))
        (goto-char start)
        (skip-chars-forward " \t" end)
        (setq start (point))
        (goto-char end)
        (skip-chars-backward " \t" start)
        (when (= start (point)) (user-error "No tactic here"))
        (cons start (point))))))

(defun leaner-ts-diff--case (goal)
  "Return the case heading of GOAL, if any."
  (when (string-match "\\`case .+" goal)
    (match-string 0 goal)))

(defun leaner-ts-diff--lines (goal other prefix face)
  "Insert lines of GOAL absent from OTHER with PREFIX and FACE."
  (let ((remaining (and other (split-string other "\n"))))
    (dolist (line (split-string goal "\n"))
      (if (member line remaining)
          (setq remaining (cl-remove line remaining :test #'equal :count 1))
        (insert (propertize (concat prefix line "\n") 'face face))))))

(defun leaner-ts-diff--render (before after)
  "Insert differences between BEFORE and AFTER plain goal sequences."
  (let ((pending (append after nil)) changed)
    ;; Match identical goals first so closing one does not shift the rest.
    (seq-doseq (goal before)
      (if (member goal pending)
          (setq pending (cl-remove goal pending :test #'equal :count 1))
        (push goal changed)))
    (unless (or changed pending) (insert "No goal changes\n"))
    (dolist (old (nreverse changed))
      (let* ((name (leaner-ts-diff--case old))
             (new (cl-find name pending :key #'leaner-ts-diff--case :test #'equal)))
        (insert (propertize (concat (if new "Changed" "Closed")
                                    (if name (concat " " name) " goal") "\n")
                            'face 'bold))
        (leaner-ts-diff--lines old new "- " 'diff-removed)
        (when new
          (setq pending (cl-remove new pending :test #'equal :count 1))
          (leaner-ts-diff--lines new old "+ " 'diff-added))
        (insert "\n")))
    (dolist (goal pending)
      (insert (propertize "Added goal\n" 'face 'bold))
      (leaner-ts-diff--lines goal nil "+ " 'diff-added)
      (insert "\n"))))

(defvar-local leaner-ts-diff--request nil)

;;;###autoload
(defun leaner-ts-tactic-diff ()
  "Compare Lean goals across the tactic at point or the active region.
Select the exact region for multiline or compound tactics."
  (interactive)
  (let* ((bounds (leaner-ts-diff--bounds))
         (server (leaner-ts-lsp-current))
         (doc (list :uri (leaner-ts-lsp-document server)))
         (source (current-buffer))
         (tick (buffer-chars-modified-tick))
         (token (setq leaner-ts-diff--request (list tick))))
    (cl-labels
        ((request
           (pos callback)
           (leaner-ts-lsp-request-async
            server :$/lean/plainGoal
            (list :textDocument doc :position (leaner-ts-lsp-point-to-position pos))
            (lambda (reply)
              (when (buffer-live-p source)
                (with-current-buffer source
                  (when (and (eq token leaner-ts-diff--request)
                             (= tick (buffer-chars-modified-tick)))
                    (if (plist-member reply :goals)
                        (funcall callback (plist-get reply :goals))
                      (message "Lean has no proof state at this position"))))))
            (lambda (err) (message "Lean goal request failed: %s" err)))))
      (request
       (car bounds)
       (lambda (before)
         (request
          (cdr bounds)
          (lambda (after)
            (with-current-buffer (get-buffer-create "*Lean tactic diff*")
              (special-mode)
              (let ((inhibit-read-only t))
                (erase-buffer)
                (leaner-ts-diff--render before after)
                (goto-char (point-min)))
              (display-buffer (current-buffer))))))))))

(provide 'leaner-ts-diff)
;;; leaner-ts-diff.el ends here
