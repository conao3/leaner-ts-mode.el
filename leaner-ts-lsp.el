;;; leaner-ts-lsp.el --- Lean editing facilities  -*- lexical-binding: t; -*-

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
(require 'xref)

(defvar leaner-ts--processing)

(defvar leaner-ts-lsp-connection-functions nil
  "Functions returning the Lean server connection of the current buffer.
Each function is called without arguments in a Lean source buffer and
returns a connection object or nil.  The Eglot, lsp-mode and vowls
transports register their functions through `leaner-ts-eglot-ensure',
`leaner-ts-lsp-mode-ensure' and `leaner-ts-vowls-ensure'.")

(defvar leaner-ts-lsp-update-functions nil
  "Functions called with a source buffer whose Lean results changed.")

(defconst leaner-ts-lsp-client-capabilities '(:rpcWireFormat "v1")
  "Lean-specific client capabilities sent under the `lean' key.")

(defconst leaner-ts-lsp-initialization-options '(:hasWidgets t)
  "Lean-specific `initializationOptions' sent when the server starts.")

(defconst leaner-ts-lsp--reconnect-codes '(-32900 -32901 -32902 -32801)
  "Error codes after which RPC data must be fetched with a new session.
They are RpcNeedsReconnect, WorkerExited, WorkerCrashed and
ContentModified.")

(cl-defgeneric leaner-ts-lsp-live-p (connection)
  "Return non-nil when CONNECTION can still exchange messages.")

(cl-defgeneric leaner-ts-lsp-document (connection)
  "Send pending edits of the current buffer to CONNECTION and return its URI.")

(cl-defgeneric leaner-ts-lsp-uri-to-path (connection uri)
  "Return the file name for URI as understood by CONNECTION.")

(cl-defgeneric leaner-ts-lsp-request (connection method params &optional timeout)
  "Send METHOD with PARAMS to CONNECTION, waiting at most TIMEOUT seconds.")

(cl-defgeneric leaner-ts-lsp-request-async (connection method params success error)
  "Send METHOD and PARAMS to CONNECTION using SUCCESS and ERROR callbacks.")

(cl-defgeneric leaner-ts-lsp-notify (connection method params)
  "Notify CONNECTION of METHOD with PARAMS.")

(defun leaner-ts-lsp-connected-p ()
  "Return non-nil when the current buffer has a live Lean connection."
  (when-let* ((connection (run-hook-with-args-until-success 'leaner-ts-lsp-connection-functions)))
    (leaner-ts-lsp-live-p connection)))

(defun leaner-ts-lsp-current ()
  "Return the live Lean connection managing the current source buffer."
  (let ((connection (run-hook-with-args-until-success 'leaner-ts-lsp-connection-functions)))
    (when (and connection (not (leaner-ts-lsp-live-p connection)))
      (user-error "The Lean server is not ready"))
    (unless connection
      (user-error "Start the Lean server with M-x leaner-ts-eglot-ensure, M-x leaner-ts-lsp-mode-ensure or M-x leaner-ts-vowls-ensure"))
    connection))

(defun leaner-ts-lsp--utf-16-column (pos)
  "Return the UTF-16 column of POS on its line."
  (let ((text (buffer-substring-no-properties (save-excursion (goto-char pos) (line-beginning-position)) pos)))
    (+ (length text) (cl-count-if (lambda (char) (> char #xFFFF)) text))))

(defun leaner-ts-lsp-point-to-position (&optional pos)
  "Return the LSP position of POS, or point, in UTF-16 code units.
The Lean server does not negotiate `positionEncoding', so LSP positions
use the protocol default."
  (let ((pos (or pos (point))))
    (save-restriction
      (widen)
      (list :line (1- (line-number-at-pos pos t)) :character (leaner-ts-lsp--utf-16-column pos)))))

(defun leaner-ts-lsp-position-to-point (position)
  "Return the buffer position of the LSP POSITION in UTF-16 code units."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (forward-line (plist-get position :line))
      (let ((units (plist-get position :character)))
        (while (and (> units 0) (not (eolp)))
          (setq units (- units (if (> (char-after) #xFFFF) 2 1)))
          (forward-char 1)))
      (point))))

(defun leaner-ts-lsp-position ()
  "Return the current document and position for the Lean server."
  (let ((connection (leaner-ts-lsp-current)))
    (list :textDocument (list :uri (leaner-ts-lsp-document connection))
          :position (leaner-ts-lsp-point-to-position))))

(defun leaner-ts-lsp-uri-buffer (connection uri)
  "Return the live buffer visiting URI for CONNECTION, or nil."
  (when-let* ((path (and (stringp uri) (leaner-ts-lsp-uri-to-path connection uri))))
    (find-buffer-visiting path)))

(defun leaner-ts-lsp-visit-location (connection location)
  "Visit LOCATION returned by CONNECTION."
  (let ((uri (or (plist-get location :targetUri) (plist-get location :uri)))
        (range (or (plist-get location :targetSelectionRange) (plist-get location :range))))
    (xref-push-marker-stack)
    (find-file (leaner-ts-lsp-uri-to-path connection uri))
    (let ((position (leaner-ts-lsp-position-to-point (plist-get range :start))))
      (unless (<= (point-min) position (point-max)) (widen))
      (goto-char position))))

(defun leaner-ts-lsp-file-progress (buffer processing)
  "Record PROCESSING ranges reported for BUFFER and announce the change."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq leaner-ts--processing (length processing))
      (force-mode-line-update))
    (run-hook-with-args 'leaner-ts-lsp-update-functions buffer)))

(defun leaner-ts-lsp-diagnostics-changed (buffer)
  "Announce that the diagnostics of BUFFER changed."
  (when (buffer-live-p buffer)
    (run-hook-with-args 'leaner-ts-lsp-update-functions buffer)))

(defun leaner-ts-lsp-reconnect-error-p (error)
  "Return non-nil when ERROR requires fetching with a new RPC session."
  (memq (plist-get error :code) leaner-ts-lsp--reconnect-codes))

(cl-defstruct (leaner-ts--session (:constructor leaner-ts--make-session))
              connection uri id refs timer closed)

(defun leaner-ts--rpc-ref-p (value)
  "Return non-nil when VALUE is an RPC reference in either wire format."
  (or (plist-member value :__rpcref) (plist-member value :p)))

(defun leaner-ts--rpc-refs (value)
  "Collect all RPC references nested in VALUE."
  (cond
   ((vectorp value) (apply #'append (mapcar #'leaner-ts--rpc-refs value)))
   ((and (consp value) (keywordp (car value)))
    (if (leaner-ts--rpc-ref-p value) (list value)
      (cl-loop for (_key item) on value by #'cddr append (leaner-ts--rpc-refs item))))
   (t nil)))

(defun leaner-ts--rpc-track (session value)
  "Track references in VALUE returned for SESSION."
  (setf (leaner-ts--session-refs session)
        (append (leaner-ts--rpc-refs value) (leaner-ts--session-refs session)))
  (when (leaner-ts--session-closed session) (leaner-ts--rpc-release session))
  value)

(defun leaner-ts--rpc-send-release (session refs)
  "Notify the server owning SESSION that REFS are no longer used."
  (let ((connection (leaner-ts--session-connection session)))
    (when (and refs (leaner-ts-lsp-live-p connection))
      (leaner-ts-lsp-notify
       connection :$/lean/rpc/release
       (list :uri (leaner-ts--session-uri session)
             :sessionId (leaner-ts--session-id session)
             :refs (vconcat refs))))))

(defun leaner-ts--rpc-release (session)
  "Release all remote references held by SESSION."
  (when (leaner-ts--session-refs session)
    (leaner-ts--rpc-send-release session (leaner-ts--session-refs session))
    (setf (leaner-ts--session-refs session) nil)))

(defun leaner-ts--rpc-close (session)
  "Release references and cancel the keep-alive timer for SESSION."
  (when session
    (setf (leaner-ts--session-closed session) t)
    (when (timerp (leaner-ts--session-timer session))
      (cancel-timer (leaner-ts--session-timer session)))
    (leaner-ts--rpc-release session)))

(defun leaner-ts--rpc-release-value (session value)
  "Release SESSION's references from VALUE after extracting plain text."
  (let ((refs (leaner-ts--rpc-refs value)))
    (when (and refs (not (leaner-ts--session-closed session)))
      (leaner-ts--rpc-send-release session refs)
      (dolist (ref refs)
        (setf (leaner-ts--session-refs session)
              (cl-delete ref (leaner-ts--session-refs session) :test #'equal :count 1))))))

(defun leaner-ts--rpc-connect (connection uri success error)
  "Connect to CONNECTION for URI and call SUCCESS or ERROR.
The session is kept alive every 10 seconds, as the Lean server drops
sessions that stay silent for 30 seconds."
  (leaner-ts-lsp-request-async
   connection :$/lean/rpc/connect (list :uri uri)
   (lambda (reply)
     (let ((session (leaner-ts--make-session
                     :connection connection :uri uri :id (plist-get reply :sessionId))))
       (setf (leaner-ts--session-timer session)
             (run-at-time
              10 10 (lambda ()
                      (if (leaner-ts-lsp-live-p connection)
                          (leaner-ts-lsp-notify
                           connection :$/lean/rpc/keepAlive
                           (list :uri uri :sessionId (leaner-ts--session-id session)))
                        (leaner-ts--rpc-close session)))))
       (funcall success session)))
   error))

(defun leaner-ts--rpc-call (session position method params success error)
  "Call SESSION's METHOD with PARAMS at POSITION using SUCCESS and ERROR."
  (leaner-ts-lsp-request-async
   (leaner-ts--session-connection session) :$/lean/rpc/call
   (append position (list :sessionId (leaner-ts--session-id session)
                          :method method :params params))
   (lambda (reply) (funcall success (leaner-ts--rpc-track session reply))) error))

(provide 'leaner-ts-lsp)

;;; leaner-ts-lsp.el ends here
