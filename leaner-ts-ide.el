;;; leaner-ts-ide.el --- Optional Lean tools  -*- lexical-binding: t; -*-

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

(require 'flymake)
(require 'leaner-ts-mode)

(defvar-local leaner-ts-ide--jobs nil)
(defvar-local leaner-ts-ide--status nil)

(defun leaner-ts-ide--find (name)
  "Find local executable NAME for a local buffer."
  (unless (file-remote-p default-directory)
    (executable-find name)))

;;;###autoload
(defun leaner-ts-leansail-ensure ()
  "Start or join Eglot using the leansail stdio endpoint."
  (interactive)
  (if-let* ((program (leaner-ts-ide--find "leansail")))
      (leaner-ts-eglot-ensure (list program "serve"))
    (message "leansail is unavailable")))

(defun leaner-ts-ide--cancel (key)
  "Stop the current job for KEY."
  (when-let* ((job (alist-get key leaner-ts-ide--jobs)))
    (setq leaner-ts-ide--jobs (assq-delete-all key leaner-ts-ide--jobs))
    (delete-process job)))

(defun leaner-ts-ide--stop ()
  "Cancel all tools when leaving this buffer."
  (mapc #'leaner-ts-ide--cancel (mapcar #'car leaner-ts-ide--jobs)))

(defun leaner-ts-ide--run (key command callback &optional no-input)
  "Run COMMAND for KEY and pass JSON or nil to CALLBACK.
Send the widened source over stdin unless NO-INPUT is non-nil.
Ignore superseded results and results for an outdated buffer."
  (leaner-ts-ide--cancel key)
  (add-hook 'kill-buffer-hook #'leaner-ts-ide--stop nil t)
  (add-hook 'change-major-mode-hook #'leaner-ts-ide--stop nil t)
  (let ((source (current-buffer))
        (file buffer-file-name)
        (tick (buffer-chars-modified-tick))
        (output (generate-new-buffer " *leaner-ts-tool*")))
    (condition-case err
        (let ((job
               (make-process
                :name (car command) :command command :noquery t
                :buffer output :connection-type 'pipe :coding 'utf-8-unix
                :stderr (get-buffer-create "*Lean tool errors*")
                :sentinel
                (lambda (proc _event)
                  (when (memq (process-status proc) '(exit signal))
                    (unwind-protect
                        (when (buffer-live-p source)
                          (with-current-buffer source
                            (when (eq proc (alist-get key leaner-ts-ide--jobs))
                              (setq leaner-ts-ide--jobs
                                    (assq-delete-all key leaner-ts-ide--jobs))
                              (when (and (= tick (buffer-chars-modified-tick))
                                         (equal file buffer-file-name))
                                (funcall callback
                                         (leaner-ts-ide--result key proc output))))))
                      (kill-buffer output)))))))
          (setf (alist-get key leaner-ts-ide--jobs) job)
          (unless no-input
            (save-restriction
              (widen)
              (process-send-region job (point-min) (point-max))))
          (process-send-eof job))
      (error
       (leaner-ts-ide--cancel key)
       (kill-buffer output)
       (message "Lean tool failed: %s" (error-message-string err))
       (funcall callback nil)))))

(defun leaner-ts-ide--result (key proc output)
  "Read JSON for KEY from PROC in OUTPUT, accepting diagnostic exits."
  (when (and (eq (process-status proc) 'exit)
             (memq (process-exit-status proc) '(0 254)))
    (let ((data (with-current-buffer output
                  (ignore-errors
                    (json-parse-string (buffer-string) :object-type 'plist)))))
      (when (and (consp data) (not (plist-get data :Error))
                 (or (zerop (process-exit-status proc))
                     (and (eq key 'check) (vectorp (plist-get data :Diagnostics)))
                     (and (eq key 'wake) (numberp (plist-get data :FilesWithErrors)))))
        data))))

(defun leaner-ts-ide--replace (data &optional fix)
  "Apply changed Source from DATA, requiring verified Applied entries for FIX."
  (let ((text (plist-get data :Source)))
    (cond
     ((not (stringp text)) (message "Lean tool returned no source"))
     ((not (eq (plist-get data :Changed) t)) (message "No changes"))
     ((and fix (not (and (vectorp (plist-get data :Applied))
                         (length> (plist-get data :Applied) 0))))
      (message "No verified fixes"))
     (t
      (let ((source (current-buffer)))
        (with-temp-buffer
          (insert text)
          (let ((replacement (current-buffer)))
            (with-current-buffer source
              (save-restriction
                (widen)
                (atomic-change-group
                 (with-no-warnings
                   (replace-buffer-contents replacement))))))))))))

;;;###autoload
(defun leaner-ts-format-buffer ()
  "Format the buffer asynchronously with leanwisp."
  (interactive)
  (barf-if-buffer-read-only)
  (if-let* ((program (leaner-ts-ide--find "leanwisp")))
      (leaner-ts-ide--run
       'edit (append (list program "source" "format-source" "--stdin")
                     (when buffer-file-name (list "--stdin-filename" buffer-file-name)))
       #'leaner-ts-ide--replace)
    (message "leanwisp is unavailable")))

(defun leaner-ts-ide--keel (program action)
  "Return the leankeel PROGRAM command for ACTION."
  (list program "source" action "--source" "file:///dev/stdin"))

;;;###autoload
(defun leaner-ts-fix-source ()
  "Apply leankeel fixes verified by re-elaboration, without saving."
  (interactive)
  (barf-if-buffer-read-only)
  (if-let* ((program (leaner-ts-ide--find "leankeel")))
      (leaner-ts-ide--run
       'edit (leaner-ts-ide--keel program "fix-source")
       (lambda (data) (leaner-ts-ide--replace data t)))
    (message "leankeel is unavailable")))

(defun leaner-ts-ide--point (position)
  "Convert a leankeel POSITION with a code point column to a buffer point."
  (goto-char (point-min))
  (forward-line (1- (plist-get position :Line)))
  (min (line-end-position) (+ (point) (plist-get position :Column))))

(defun leaner-ts-ide--diagnostic (item)
  "Convert leankeel ITEM to a Flymake diagnostic."
  (let ((range (plist-get item :Range)))
    (flymake-make-diagnostic
     (current-buffer)
     (leaner-ts-ide--point (plist-get range :Start))
     (leaner-ts-ide--point (plist-get range :End))
     (if (equal (plist-get item :Level) "deny") :error :warning)
     (format "[%s] %s" (plist-get item :Rule) (plist-get item :Message)))))

;;;###autoload
(defun leaner-ts-flymake (report &rest _args)
  "Run leankeel on this buffer and send diagnostics to REPORT."
  (if-let* ((program (leaner-ts-ide--find "leankeel")))
      (leaner-ts-ide--run
       'check (leaner-ts-ide--keel program "check-source")
       (lambda (data)
         (unless (vectorp (plist-get data :Diagnostics))
           (message "No leankeel diagnostics available.  See *Lean tool errors*"))
         (save-excursion
           (save-restriction
             (widen)
             (funcall report
                      (delq nil (mapcar (lambda (item)
                                          (ignore-errors (leaner-ts-ide--diagnostic item)))
                                        (plist-get data :Diagnostics))))))))
    (funcall report nil)))

(defun leaner-ts-ide--clear (&rest _args)
  "Clear stale elaboration status."
  (leaner-ts-ide--cancel 'wake)
  (setq leaner-ts-ide--status nil)
  (force-mode-line-update))

(defun leaner-ts-ide--refresh ()
  "Profile the saved Lean file with leanwake."
  (leaner-ts-ide--clear)
  (when-let* ((file buffer-file-name)
              ((not (buffer-modified-p)))
              (program (leaner-ts-ide--find "leanwake"))
              ((file-regular-p file))
              (root (cdr (leaner-ts--project-find default-directory))))
    (setq leaner-ts-ide--status " Lean: elaborating")
    (leaner-ts-ide--run
     'wake (list program "profile" "list-hotspots" "--project-dir" root
                 "--detail" "none" "--paths" (file-relative-name file root))
     (lambda (data)
       (let ((errors (plist-get data :FilesWithErrors))
             (time (plist-get data :ElapsedNs)))
         (setq leaner-ts-ide--status
               (cond ((not (and (numberp errors) (numberp time))) " Lean: unavailable")
                     ((> errors 0) " Lean: errors")
                     (t (format " Lean: %.2fs" (/ time 1e9)))))
         (force-mode-line-update)))
     t)))

;;;###autoload
(define-minor-mode leaner-ts-leanwake-mode
  "Show leanwake elaboration status for this file after each save."
  :lighter leaner-ts-ide--status
  (if leaner-ts-leanwake-mode
      (progn
        (add-hook 'after-save-hook #'leaner-ts-ide--refresh nil t)
        (add-hook 'after-change-functions #'leaner-ts-ide--clear nil t)
        (leaner-ts-ide--refresh))
    (remove-hook 'after-save-hook #'leaner-ts-ide--refresh t)
    (remove-hook 'after-change-functions #'leaner-ts-ide--clear t)
    (leaner-ts-ide--clear)))

(provide 'leaner-ts-ide)
;;; leaner-ts-ide.el ends here
