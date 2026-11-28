;;; leaner-ts-lsp-mode.el --- Lean editing facilities  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Naoya Yamashita
;; Author: Naoya Yamashita <conao3@gmail.com>
;; Assisted-by: Claude:claude-opus-5-5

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
(require 'leaner-ts-mode)
(require 'leaner-ts-lsp)

(defvar lsp--cur-workspace)
(defvar lsp-language-id-configuration)
(defvar lsp-response-timeout)
(defvar lsp-mode)

(declare-function lsp "lsp-mode" (&optional arg))
(declare-function lsp-workspaces "lsp-mode" ())
(declare-function lsp-register-client "lsp-mode" (client))
(declare-function lsp-stdio-connection "lsp-mode" (command &optional test-command))
(declare-function make-lsp-client "lsp-mode")
(declare-function lsp-request "lsp-mode" (method params &rest args))
(declare-function lsp-request-async "lsp-mode" (method params callback &rest args))
(declare-function lsp-notify "lsp-mode" (method params))
(declare-function lsp--buffer-uri "lsp-mode" ())
(declare-function lsp--uri-to-path "lsp-mode" (uri))
(declare-function lsp--workspace-client "lsp-mode" (workspace))
(declare-function lsp--workspace-status "lsp-mode" (workspace))
(declare-function lsp--client-server-id "lsp-mode" (client))

(cl-defstruct (leaner-ts-lsp-mode--connection
               (:constructor leaner-ts-lsp-mode--make-connection (workspace)))
  "A Lean server started by lsp-mode."
  workspace)

(defvar leaner-ts-lsp-mode--connections (make-hash-table :test #'eq :weakness 'key)
  "Connection objects keyed by their lsp-mode workspace.")

(defvar leaner-ts-lsp-mode--registered nil
  "Non-nil once the Lean client is registered with lsp-mode.")

(defun leaner-ts-lsp-mode--value (value)
  "Return VALUE from lsp-mode with JSON objects as keyword plists."
  (cond
   ((hash-table-p value)
    (let (plist)
      (maphash (lambda (key item)
                 (setq plist (cons (leaner-ts-lsp-mode--value item)
                                   (cons (intern (concat ":" key)) plist))))
               value)
      (nreverse plist)))
   ((vectorp value) (vconcat (mapcar #'leaner-ts-lsp-mode--value value)))
   ((and (consp value) (keywordp (car value)))
    (cl-loop for (key item) on value by #'cddr
             append (list key (leaner-ts-lsp-mode--value item))))
   (t value)))

(defun leaner-ts-lsp-mode--method (method)
  "Return METHOD as the string lsp-mode sends."
  (if (keywordp method) (substring (symbol-name method) 1) method))

(defun leaner-ts-lsp-mode--connection (workspace)
  "Return the connection object for WORKSPACE."
  (or (gethash workspace leaner-ts-lsp-mode--connections)
      (puthash workspace (leaner-ts-lsp-mode--make-connection workspace)
               leaner-ts-lsp-mode--connections)))

(defun leaner-ts-lsp-mode--current ()
  "Return the Lean lsp-mode connection of the current buffer, or nil."
  (when (bound-and-true-p lsp-mode)
    (when-let* ((workspace (cl-find-if
                            (lambda (workspace)
                              (eq (lsp--client-server-id (lsp--workspace-client workspace))
                                  'leaner-ts))
                            (lsp-workspaces))))
      (leaner-ts-lsp-mode--connection workspace))))

(defun leaner-ts-lsp-mode--file-progress (workspace params)
  "Handle `$/lean/fileProgress' PARAMS from WORKSPACE."
  (let ((params (leaner-ts-lsp-mode--value params))
        (connection (leaner-ts-lsp-mode--connection workspace)))
    (leaner-ts-lsp-file-progress
     (leaner-ts-lsp-uri-buffer connection (plist-get (plist-get params :textDocument) :uri))
     (plist-get params :processing))))

(defun leaner-ts-lsp-mode--diagnostics ()
  "Announce new diagnostics in Lean buffers managed by lsp-mode."
  (dolist (buffer (buffer-list))
    (when (with-current-buffer buffer
            (and (derived-mode-p 'leaner-ts-mode) (leaner-ts-lsp-mode--current)))
      (leaner-ts-lsp-diagnostics-changed buffer))))

(defun leaner-ts-lsp-mode--register ()
  "Register the Lean language server with lsp-mode."
  (unless leaner-ts-lsp-mode--registered
    (let ((handlers (make-hash-table :test #'equal))
          (requests (make-hash-table :test #'equal)))
      (puthash "$/lean/fileProgress" #'leaner-ts-lsp-mode--file-progress handlers)
      (puthash "workspace/inlayHint/refresh" #'ignore requests)
      (lsp-register-client
       (make-lsp-client
        :new-connection (lsp-stdio-connection '("lake" "serve"))
        :major-modes '(leaner-ts-mode)
        :server-id 'leaner-ts
        :initialization-options leaner-ts-lsp-initialization-options
        :custom-capabilities `((lean . ((rpcWireFormat . ,(plist-get leaner-ts-lsp-client-capabilities
                                                                      :rpcWireFormat)))))
        :notification-handlers handlers
        :request-handlers requests)))
    (add-to-list 'lsp-language-id-configuration '(leaner-ts-mode . "lean4"))
    (add-hook 'lsp-diagnostics-updated-hook #'leaner-ts-lsp-mode--diagnostics)
    (add-hook 'leaner-ts-lsp-connection-functions #'leaner-ts-lsp-mode--current)
    (setq leaner-ts-lsp-mode--registered t)))

(cl-defmethod leaner-ts-lsp-live-p ((connection leaner-ts-lsp-mode--connection))
  "Return non-nil when CONNECTION is initialized."
  (eq (lsp--workspace-status (leaner-ts-lsp-mode--connection-workspace connection)) 'initialized))

(cl-defmethod leaner-ts-lsp-document ((_connection leaner-ts-lsp-mode--connection))
  "Return the current document URI; lsp-mode sends edits as they happen."
  (lsp--buffer-uri))

(cl-defmethod leaner-ts-lsp-uri-to-path ((_connection leaner-ts-lsp-mode--connection) uri)
  "Return the file name for URI."
  (lsp--uri-to-path uri))

(cl-defmethod leaner-ts-lsp-request
  ((connection leaner-ts-lsp-mode--connection) method params &optional timeout)
  "Send METHOD and PARAMS to CONNECTION with TIMEOUT."
  (let ((lsp--cur-workspace (leaner-ts-lsp-mode--connection-workspace connection))
        (lsp-response-timeout (or timeout 10)))
    (leaner-ts-lsp-mode--value
     (cdar (lsp-request (leaner-ts-lsp-mode--method method) params :no-merge t)))))

(cl-defmethod leaner-ts-lsp-request-async
  ((connection leaner-ts-lsp-mode--connection) method params success error)
  "Send METHOD and PARAMS to CONNECTION using SUCCESS and ERROR.
Results are taken unmerged, since merging turns JSON arrays into lists."
  (let ((lsp--cur-workspace (leaner-ts-lsp-mode--connection-workspace connection)))
    (lsp-request-async (leaner-ts-lsp-mode--method method) params
                       (lambda (replies) (funcall success (leaner-ts-lsp-mode--value (cdar replies))))
                       :mode 'detached :no-merge t
                       :error-handler (lambda (reply) (funcall error (leaner-ts-lsp-mode--value reply))))))

(cl-defmethod leaner-ts-lsp-notify ((connection leaner-ts-lsp-mode--connection) method params)
  "Send METHOD and PARAMS as a notification to CONNECTION."
  (let ((lsp--cur-workspace (leaner-ts-lsp-mode--connection-workspace connection)))
    (lsp-notify (leaner-ts-lsp-mode--method method) params)))

;;;###autoload
(defun leaner-ts-lsp-mode-ensure ()
  "Start or join the Lean language server through lsp-mode."
  (interactive)
  (unless (derived-mode-p 'leaner-ts-mode)
    (user-error "This command requires a Lean source buffer"))
  (unless (executable-find "lake")
    (user-error "Lake must be available on exec-path; enter the project's development environment"))
  (unless (require 'lsp-mode nil t)
    (user-error "Install lsp-mode to use it with leaner-ts-mode"))
  (leaner-ts-lsp-mode--register)
  (unless (leaner-ts-lsp-mode--current) (lsp)))

(provide 'leaner-ts-lsp-mode)

;;; leaner-ts-lsp-mode.el ends here
