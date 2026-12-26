;;; leaner-ts-eglot.el --- Lean editing facilities  -*- lexical-binding: t; -*-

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

(require 'eglot)
(require 'leaner-ts-mode)
(require 'leaner-ts-lsp)

(defclass leaner-ts-eglot-server (eglot-lsp-server) ()
  :documentation "A Lean language server with Lean RPC support.")

(add-to-list 'eglot-server-programs
             '((leaner-ts-mode :language-id "lean4") . (leaner-ts-eglot-server "lake" "serve")))

(cl-defmethod eglot-client-capabilities ((_server leaner-ts-eglot-server))
  "Advertise Lean refresh support and Lean extensions for the server."
  (let* ((capabilities (copy-tree (cl-call-next-method)))
         (workspace (plist-get capabilities :workspace)))
    (plist-put capabilities :workspace (plist-put workspace :inlayHint '(:refreshSupport t)))
    (plist-put capabilities :lean leaner-ts-lsp-client-capabilities)))

(cl-defmethod eglot-initialization-options ((_server leaner-ts-eglot-server))
  "Enable interactive diagnostic data for the Lean server."
  leaner-ts-lsp-initialization-options)

(cl-defmethod eglot-handle-request
  ((server leaner-ts-eglot-server) (_method (eql workspace/inlayHint/refresh)))
  "Refresh inlay hints in buffers managed by SERVER."
  (dolist (buffer (eglot--managed-buffers server))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (bound-and-true-p eglot-inlay-hints-mode)
          (eglot-inlay-hints-mode -1)
          (eglot-inlay-hints-mode 1)))))
  nil)

(cl-defmethod eglot-handle-notification
  ((server leaner-ts-eglot-server) (_method (eql $/lean/fileProgress))
   &key textDocument processing &allow-other-keys)
  "Display SERVER's processing progress for TEXTDOCUMENT using PROCESSING ranges."
  (leaner-ts-lsp-file-progress
   (leaner-ts-lsp-uri-buffer server (plist-get textDocument :uri)) processing))

(cl-defmethod eglot-handle-notification :after
  ((server leaner-ts-eglot-server) (_method (eql textDocument/publishDiagnostics))
   &key uri &allow-other-keys)
  "Announce new diagnostics for URI from SERVER."
  (leaner-ts-lsp-diagnostics-changed (leaner-ts-lsp-uri-buffer server uri)))

(defun leaner-ts-eglot--connection ()
  "Return the running Lean Eglot server of the current buffer, or nil."
  (let ((server (eglot-current-server)))
    (and server (object-of-class-p server 'leaner-ts-eglot-server) server)))

(add-hook 'leaner-ts-lsp-connection-functions #'leaner-ts-eglot--connection)

(cl-defmethod leaner-ts-lsp-live-p ((connection leaner-ts-eglot-server))
  "Return non-nil when CONNECTION is running."
  (jsonrpc-running-p connection))

(cl-defmethod leaner-ts-lsp-document ((_connection leaner-ts-eglot-server))
  "Flush pending edits to Eglot and return the current document URI."
  (eglot--signal-textDocument/didChange)
  (plist-get (eglot--TextDocumentIdentifier) :uri))

(cl-defmethod leaner-ts-lsp-uri-to-path ((_connection leaner-ts-eglot-server) uri)
  "Return the file name for URI."
  (eglot-uri-to-path uri))

(cl-defmethod leaner-ts-lsp-request
  ((connection leaner-ts-eglot-server) method params &optional timeout)
  "Send METHOD and PARAMS to CONNECTION with TIMEOUT."
  (jsonrpc-request connection method params :timeout (or timeout 10)))

(cl-defmethod leaner-ts-lsp-request-async
  ((connection leaner-ts-eglot-server) method params success error)
  "Send METHOD and PARAMS to CONNECTION using SUCCESS and ERROR."
  (jsonrpc-async-request connection method params :success-fn success :error-fn error
                         :timeout 10 :timeout-fn (lambda () (funcall error '(:message "Lean request timed out")))))

(cl-defmethod leaner-ts-lsp-notify ((connection leaner-ts-eglot-server) method params)
  "Send METHOD and PARAMS as a notification to CONNECTION."
  (jsonrpc-notify connection method params))

;;;###autoload
(defun leaner-ts-eglot-ensure (&optional command)
  "Start or join the Lean language server for the current Lake project.
Use COMMAND when supplied, defaulting to Lake."
  (interactive)
  (unless (fboundp 'eglot-semantic-tokens-mode)
    (user-error "Install Eglot 1.20 or newer from GNU ELPA"))
  (unless (derived-mode-p 'leaner-ts-mode)
    (user-error "This command requires a Lean source buffer"))
  (unless (or command (executable-find "lake"))
    (user-error "Lake must be available on exec-path; enter the project's development environment"))
  (unless (eglot-current-server)
    (eglot '(leaner-ts-mode) (project-current t) 'leaner-ts-eglot-server
           (or command '("lake" "serve")) '("lean4"))))

(provide 'leaner-ts-eglot)

;;; leaner-ts-eglot.el ends here
