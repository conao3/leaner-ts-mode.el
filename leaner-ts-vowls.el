;;; leaner-ts-vowls.el --- Lean server via vowls  -*- lexical-binding: t; -*-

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

;; Add `leaner-ts-vowls-ensure' to `leaner-ts-mode-hook' to use vowls
;; for the Lean server and the infoview.

;;; Code:

(require 'cl-lib)
(require 'leaner-ts-mode)
(require 'leaner-ts-lsp)

(defvar vowls-server-programs)
(defvar vowls-server-notification-functions)

(declare-function vowls-ensure "vowls" ())
(declare-function vowls-buffer-servers "vowls" ())
(declare-function vowls-server-language-id "vowls-server" (server))
(declare-function vowls-server-live-p "vowls-server" (server))
(declare-function vowls-uri-to-path "vowls-server" (uri server))
(declare-function vowls-request "vowls-server" (server method params &rest args))
(declare-function vowls-notify "vowls-server" (server method params))
(declare-function vowls-error-message "vowls-server" (reason))
(declare-function vowls-send-changes "vowls-document" ())
(declare-function vowls-text-document "vowls-document" (&optional buffer))
(declare-function vow-wait "vow" (vow &optional timeout))
(declare-function vow-then "vow" (vow &optional on-fulfilled on-rejected))

(cl-defstruct (leaner-ts-vowls--connection
               (:constructor leaner-ts-vowls--make-connection (server)))
  "A Lean server started by vowls."
  server)

(defvar leaner-ts-vowls--connections (make-hash-table :test #'eq :weakness 'key)
  "Connection objects keyed by their vowls server.")

(defun leaner-ts-vowls--connection (server)
  "Return the connection for SERVER if it serves Lean."
  (or (gethash server leaner-ts-vowls--connections)
      (when (equal (vowls-server-language-id server) "lean4")
        (puthash server (leaner-ts-vowls--make-connection server)
                 leaner-ts-vowls--connections))))

(defun leaner-ts-vowls--current ()
  "Return the current buffer's Lean connection through vowls, or nil."
  (cl-some #'leaner-ts-vowls--connection (vowls-buffer-servers)))

(defun leaner-ts-vowls--notification (server method params)
  "Handle a notification with METHOD and PARAMS from SERVER."
  (when-let* ((connection (leaner-ts-vowls--connection server)))
    (pcase method
      ('$/lean/fileProgress
       (leaner-ts-lsp-file-progress
        (leaner-ts-lsp-uri-buffer connection (plist-get (plist-get params :textDocument) :uri))
        (plist-get params :processing)))
      ('textDocument/publishDiagnostics
       (leaner-ts-lsp-diagnostics-changed
        (leaner-ts-lsp-uri-buffer connection (plist-get params :uri)))))))

(defun leaner-ts-vowls--register ()
  "Register the Lean server and its notification handler with vowls."
  (add-to-list 'vowls-server-programs
               `((leaner-ts-mode :language-id "lean4")
                 . ("lake" "serve"
                    :initializationOptions ,leaner-ts-lsp-initialization-options
                    :clientCapabilities (:lean ,leaner-ts-lsp-client-capabilities))))
  (add-hook 'vowls-server-notification-functions #'leaner-ts-vowls--notification)
  (add-hook 'leaner-ts-lsp-connection-functions #'leaner-ts-vowls--current))

(cl-defmethod leaner-ts-lsp-live-p ((connection leaner-ts-vowls--connection))
  "Return non-nil when CONNECTION is running."
  (vowls-server-live-p (leaner-ts-vowls--connection-server connection)))

(cl-defmethod leaner-ts-lsp-document ((_connection leaner-ts-vowls--connection))
  "Flush pending edits and return the current document URI."
  (vowls-send-changes)
  (plist-get (vowls-text-document) :uri))

(cl-defmethod leaner-ts-lsp-uri-to-path ((connection leaner-ts-vowls--connection) uri)
  "Return the file name for URI as understood by CONNECTION."
  (vowls-uri-to-path uri (leaner-ts-vowls--connection-server connection)))

(cl-defmethod leaner-ts-lsp-request
  ((connection leaner-ts-vowls--connection) method params &optional timeout)
  "Send METHOD and PARAMS to CONNECTION with TIMEOUT."
  (vow-wait (vowls-request (leaner-ts-vowls--connection-server connection)
                           method params :timeout (or timeout 10))))

(cl-defmethod leaner-ts-lsp-request-async
  ((connection leaner-ts-vowls--connection) method params success error)
  "Send METHOD and PARAMS to CONNECTION using SUCCESS and ERROR callbacks."
  (vow-then (vowls-request (leaner-ts-vowls--connection-server connection)
                           method params :timeout 10)
            success
            (lambda (reason)
              (funcall error
                       (pcase reason
                         (`(vowls-server-error ,code ,message)
                          (list :code code :message message))
                         (_ (list :message (vowls-error-message reason))))))))

(cl-defmethod leaner-ts-lsp-notify ((connection leaner-ts-vowls--connection) method params)
  "Send METHOD and PARAMS as a notification to CONNECTION."
  (vowls-notify (leaner-ts-vowls--connection-server connection) method params))

;;;###autoload
(defun leaner-ts-vowls-ensure ()
  "Start or join the Lean language server through vowls."
  (interactive)
  (unless (derived-mode-p 'leaner-ts-mode)
    (user-error "This command requires a Lean source buffer"))
  (unless (executable-find "lake")
    (user-error "Lake must be available on exec-path; enter the project's development environment"))
  (unless (require 'vow nil t)
    (user-error "Install vow to use vowls with leaner-ts-mode"))
  (unless (require 'vowls nil t)
    (user-error "Install vowls to use it with leaner-ts-mode"))
  (leaner-ts-vowls--register)
  (vowls-ensure))

(provide 'leaner-ts-vowls)

;;; leaner-ts-vowls.el ends here
