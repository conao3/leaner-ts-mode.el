;;; leaner-ts-integration-tests.el --- Lean editing facilities  -*- lexical-binding: t; -*-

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

(require 'cort)
(require 'leaner-ts-eglot)
(require 'leaner-ts-lsp-mode)
(load "lsp-mode-autoloads" t)
(require 'leaner-ts-infoview)
(require 'leaner-ts-search)

(defvar vowls--version)
(declare-function vowls-shutdown "vowls" (&optional server))

(defvar project-list-file)
(defvar trusted-content)
(defvar lsp-session-file)
(defvar lsp-auto-guess-root)
(defvar lsp-keep-workspace-alive)
(defvar lsp-enable-file-watchers)
(defvar lsp-diagnostics-provider)
(defvar lsp-restart)
(defvar lsp-warn-no-matched-clients)
(defvar lsp-headerline-breadcrumb-enable)
(defvar lsp-modeline-code-actions-enable)
(defvar lsp-enable-snippet)
(defvar lsp-lens-enable)
(declare-function lsp-workspace-shutdown "lsp-mode" (workspace))

(defconst leaner-ts-test--fixture
  (expand-file-name "fixtures/lsp/Fixture.lean" (file-name-directory load-file-name))
  "Source fixture used for real Lean server integration tests.")

(defun leaner-ts-test--await (predicate description)
  "Wait for PREDICATE or signal an error describing DESCRIPTION."
  (let ((deadline (+ (float-time) 25)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (unless (funcall predicate) (error "Timed out waiting for %s" description))))

(defun leaner-ts-test--rpc (session position method params)
  "Call SESSION's METHOD with PARAMS at POSITION and return the real response."
  (let (done response failure)
    (leaner-ts--rpc-call session position method params
                         (lambda (value) (setq response value done t))
                         (lambda (error) (setq failure error done t)))
    (leaner-ts-test--await (lambda () done) method)
    (when failure (error "Lean RPC %s failed: %S" method failure))
    response))

(defun leaner-ts-test--has-face (face)
  "Return non-nil when some text of the current buffer has FACE."
  (let ((pos (point-min)) found)
    (while (and (not found) (< pos (point-max)))
      (when (memq face (ensure-list (get-text-property pos 'face))) (setq found t))
      (setq pos (or (next-single-property-change pos 'face) (point-max))))
    found))

(defun leaner-ts-test--refresh (info)
  "Refresh INFO and wait until it displays a new RPC session."
  (with-current-buffer info
    (let ((old leaner-ts--info-session))
      (leaner-ts--info-refresh t)
      (leaner-ts-test--await (lambda () (with-current-buffer info (not (eq old leaner-ts--info-session))))
                             "infoview refresh"))))

(defun leaner-ts-test--try-this (source info)
  "Apply the Try this suggestion of SOURCE from INFO and return non-nil on success."
  (with-current-buffer source
    (goto-char (point-min)) (search-forward "exact?") (backward-char))
  (leaner-ts-test--refresh info)
  (with-current-buffer info
    (let ((pos (text-property-not-all (point-min) (point-max) 'leaner-ts-edit nil)))
      (unless pos (error "The Try this fixture produced no suggestion button: %s" (buffer-string)))
      (let ((text (plist-get (get-text-property pos 'leaner-ts-edit) :text)))
        (leaner-ts--info-apply-edit (button-at pos))
        (with-current-buffer source
          (goto-char (point-min))
          (and (string-prefix-p "exact " text)
               (search-forward text nil t)
               (not (progn (goto-char (point-min)) (search-forward "exact?" nil t)))
               t))))))

(defun leaner-ts-test--integration (&optional use-vowls)
  "Exercise diagnostics and interactive RPC through Eglot or, if USE-VOWLS, vowls."
  (unless (executable-find "lake") (error "Integration tests require Lake on PATH"))
  (let* ((source (find-file-noselect leaner-ts-test--fixture))
         (trusted-content (list (abbreviate-file-name (file-name-directory leaner-ts-test--fixture))))
         (eglot-sync-connect t)
         (eglot-autoshutdown nil)
         (project-list-file (make-temp-file "leaner-ts-projects" nil nil "nil"))
         server info pin checks)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (leaner-ts-mode)
          (if use-vowls
              (progn
                ;; Only a fileProgress notification can replace this sentinel.
                (setq leaner-ts--processing -1)
                (leaner-ts-vowls-ensure))
            (leaner-ts-eglot-ensure))
          (setq server (leaner-ts-lsp-current))
          (push (if use-vowls
                    (leaner-ts-vowls--connection-p server)
                  (object-of-class-p server 'leaner-ts-eglot-server)) checks)
          (goto-char (point-min)) (search-forward "constructor")
          (setq info (leaner-ts-infoview))
          (leaner-ts-test--await (lambda () (with-current-buffer info leaner-ts--info-session)) "initial infoview")
          (leaner-ts-tactic-diff)
          (leaner-ts-test--await (lambda () (get-buffer "*Lean tactic diff*")) "tactic diff")
          (with-current-buffer "*Lean tactic diff*"
            (push (and (string-match-p "^- ⊢ q ∧ p" (buffer-string))
                       (string-match-p "^[+] ⊢ q$" (buffer-string))
                       (string-match-p "^[+] ⊢ p$" (buffer-string)) t) checks)
            (kill-buffer))
          (when use-vowls
            (leaner-ts-test--await (lambda () (zerop (buffer-local-value 'leaner-ts--processing source)))
                                   "Lean file progress")
            (push t checks))
          (with-current-buffer info
            (push (and (string-match-p "^2 goals\ncase left$" (buffer-string))
                       (string-match-p "⊢ q" (buffer-string))
                       (string-match-p "^All messages (" (buffer-string)) t) checks)
            (goto-char (point-min)) (search-forward "⊢ q") (backward-char)
            (let* ((session leaner-ts--info-session)
                   (ref (get-text-property (point) 'leaner-ts-info))
                   (_ (push (and (plist-member ref :__rpcref) t) checks))
                   (popup (leaner-ts-test--rpc session leaner-ts--info-position
                                               "Lean.Widget.InteractiveDiagnostics.infoToInteractive" ref)))
              (push (equal "Prop" (leaner-ts--tagged-text (plist-get popup :type))) checks)
              (push (with-temp-buffer
                      (leaner-ts--hover-insert popup)
                      (and (equal "q : Prop" (buffer-substring-no-properties 1 (line-end-position)))
                           (plist-member (get-text-property 5 'leaner-ts-info) :__rpcref)
                           t))
                    checks)
              (setq pin (leaner-ts-infoview-pin))
              (leaner-ts-infoview-freeze-mode 1)
              (with-current-buffer source (goto-char (point-min)) (search-forward "n + n"))
              (leaner-ts--info-refresh)
              (push (eq session leaner-ts--info-session) checks)
              (leaner-ts-infoview-freeze-mode -1)
              (leaner-ts-test--await (lambda () (with-current-buffer info (not (eq session leaner-ts--info-session)))) "term goal")
              (push (and (string-match-p "Expected type" (buffer-string))
                         (string-match-p "Nat" (buffer-string)) t) checks)
              (push (and (leaner-ts--session-closed session)
                         (null (leaner-ts--session-refs session))) checks)))
          (with-current-buffer source
            (goto-char (point-min)) (search-forward "theorem double_spec") (search-forward ":= by"))
          (with-current-buffer info
            (let ((old leaner-ts--info-session))
              (leaner-ts--info-refresh t)
              (leaner-ts-test--await (lambda () (with-current-buffer info (not (eq old leaner-ts--info-session)))) "definition goal"))
            (goto-char (point-min)) (search-forward "double")
            (let* ((ref (get-text-property (- (point) 6) 'leaner-ts-info))
                   (locations (leaner-ts-test--rpc leaner-ts--info-session leaner-ts--info-position
                                                   "Lean.Widget.getGoToLocation"
                                                   (list :kind "definition" :info ref))))
              (push (and (length> locations 0)
                         (string-suffix-p "Fixture.lean" (plist-get (aref locations 0) :targetUri))
                         (save-window-excursion
                           (leaner-ts-lsp-visit-location server (aref locations 0))
                           (eq (current-buffer) source))) checks)))
          (with-current-buffer pin
            (let ((pos (marker-position leaner-ts--info-source)))
              (leaner-ts--info-refresh)
              (push (= pos (marker-position leaner-ts--info-source)) checks)))
          (with-current-buffer source
            (let ((modules (leaner-ts--modules)))
              (push (and (assoc "Fixture" modules) (file-readable-p (cdr (assoc "Init.Prelude" modules)))) checks))
            (goto-char (point-min)) (search-forward "#check")
            (with-current-buffer info (leaner-ts--info-refresh t))
            (leaner-ts-test--await
             (lambda () (with-current-buffer info (string-match-p "Integration.double" (buffer-string)))) "interactive diagnostics")
            (push t checks)
            (goto-char (point-min)) (search-forward "#synth")
            (with-current-buffer info
              (let ((old leaner-ts--info-session))
                (leaner-ts--info-refresh t)
                (leaner-ts-test--await (lambda () (with-current-buffer info (not (eq old leaner-ts--info-session)))) "trace diagnostics"))
              (push (and (string-match-p "synthInstance" (buffer-string)) t) checks)
              (let ((pos (text-property-not-all (point-min) (point-max) 'leaner-ts-lazy nil)))
                (unless pos (error "The trace fixture did not produce lazy children"))
                (leaner-ts--info-expand-trace (button-at pos))
                (leaner-ts-test--await
                 (lambda () (with-current-buffer info
                              (not (get-text-property pos 'leaner-ts-lazy)))) "lazy trace expansion")
                (push t checks))
              (goto-char (point-min)) (search-forward "[Meta.synthInstance]")
              (leaner-ts-infoview-search-trace "instInhabitedNat")
              (leaner-ts-test--await
               (lambda () (with-current-buffer info
                            (text-property-any (point-min) (point-max) 'face 'leaner-ts-infoview-match)))
               "trace search")
              (push (and (string-match-p "result instInhabitedNat" (buffer-string)) t) checks))
            (push (leaner-ts-test--try-this source info) checks)
            (goto-char (point-min)) (search-forward "exact Or.inl") (search-backward "exact")
            (leaner-ts-test--refresh info)
            (leaner-ts-test--await
             (lambda () (with-current-buffer info (string-match-p "^selected \\[\\]" (buffer-string))))
             "panel widget")
            (push t checks)
            (with-current-buffer info
              (goto-char (point-min)) (search-forward "⊢ p ∨ q") (backward-char 3)
              (leaner-ts-infoview-select)
              (leaner-ts-test--await
               (lambda () (with-current-buffer info
                            (string-match-p "^selected \\[{.*\"target\":\"/" (buffer-string))))
               "panel widget selection")
              (push (leaner-ts-test--has-face 'leaner-ts-infoview-selected) checks))
            (goto-char (point-max))
            (insert "\nexample : True := by\n  exact missingIdentifier\n")
            (leaner-ts-lsp-position)
            (leaner-ts-lsp-request
             server :textDocument/waitForDiagnostics
             (list :uri (plist-get (plist-get (leaner-ts-lsp-position) :textDocument) :uri)
                   :version (if use-vowls vowls--version eglot--docver)) 20)
            (flymake-start nil t)
            (leaner-ts-test--await (lambda () (with-current-buffer source (flymake-diagnostics))) "Flymake errors")
            (push (cl-some (lambda (diagnostic) (string-match-p "missingIdentifier" (flymake-diagnostic-text diagnostic)))
                           (flymake-diagnostics)) checks)
            (leaner-ts-test--await
             (lambda () (with-current-buffer info
                          (string-match-p "missingIdentifier" (buffer-string))))
             "infoview refresh after new diagnostics")
            (push t checks))
          (unless (cl-every #'identity checks) (error "Failed Lean integration checks: %S" (reverse checks)))
          (length checks))
      (when (buffer-live-p info) (kill-buffer info))
      (when (buffer-live-p pin) (kill-buffer pin))
      (when server
        (if use-vowls
            (vowls-shutdown (leaner-ts-vowls--connection-server server))
          (when (jsonrpc-running-p server) (eglot-shutdown server))))
      (delete-file project-list-file)
      (with-current-buffer source (set-buffer-modified-p nil))
      (kill-buffer source))))

(defun leaner-ts-test--lsp-mode-integration ()
  "Exercise the infoview through lsp-mode against Lean."
  (unless (executable-find "lake") (error "Integration tests require Lake on PATH"))
  (let* ((source (find-file-noselect leaner-ts-test--fixture))
         (trusted-content (list (abbreviate-file-name (file-name-directory leaner-ts-test--fixture))))
         (project-list-file (make-temp-file "leaner-ts-projects" nil nil "nil"))
         (lsp-session-file (make-temp-file "leaner-ts-lsp-session"))
         (lsp-auto-guess-root t)
         (lsp-keep-workspace-alive nil)
         (lsp-enable-file-watchers nil)
         (lsp-diagnostics-provider :none)
         (lsp-restart 'ignore)
         (lsp-warn-no-matched-clients nil)
         (lsp-headerline-breadcrumb-enable nil)
         (lsp-modeline-code-actions-enable nil)
         (lsp-enable-snippet nil)
         (lsp-lens-enable nil)
         connection info checks)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (leaner-ts-mode)
          (goto-char (point-min)) (search-forward "constructor")
          (let ((leaner-ts-infoview-start-function #'leaner-ts-lsp-mode-ensure))
            (setq info (leaner-ts-infoview)))
          (leaner-ts-test--await
           (lambda () (with-current-buffer source
                        (let ((current (leaner-ts-lsp-mode--current)))
                          (and current (leaner-ts-lsp-live-p current)))))
           "lsp-mode initialization")
          (setq connection (leaner-ts-lsp-current))
          (push (leaner-ts-lsp-mode--connection-p connection) checks)
          (leaner-ts-test--await (lambda () (with-current-buffer info leaner-ts--info-session)) "initial infoview")
          (with-current-buffer info
            (push (and (string-match-p "^2 goals\ncase left$" (buffer-string))
                       (string-match-p "⊢ q" (buffer-string)) t) checks)
            (goto-char (point-min)) (search-forward "⊢ q") (backward-char)
            (let* ((ref (get-text-property (point) 'leaner-ts-info))
                   (popup (leaner-ts-test--rpc leaner-ts--info-session leaner-ts--info-position
                                               "Lean.Widget.InteractiveDiagnostics.infoToInteractive" ref)))
              (push (and (plist-member ref :__rpcref) t) checks)
              (push (equal "Prop" (leaner-ts--tagged-text (plist-get popup :type))) checks)
              (push (with-temp-buffer
                      (leaner-ts--hover-insert popup)
                      (and (equal "q : Prop" (buffer-substring-no-properties 1 (line-end-position)))
                           (plist-member (get-text-property 5 'leaner-ts-info) :__rpcref)
                           t))
                    checks)))
          (push (leaner-ts-test--try-this source info) checks)
          (unless (cl-every #'identity checks) (error "Failed lsp-mode integration checks: %S" (reverse checks)))
          (length checks))
      (when (buffer-live-p info) (kill-buffer info))
      (when connection (lsp-workspace-shutdown (leaner-ts-lsp-mode--connection-workspace connection)))
      (with-current-buffer source (set-buffer-modified-p nil))
      (kill-buffer source)
      (delete-file project-list-file)
      (delete-file lsp-session-file))))

(cort-deftest leaner-ts-mode/real-server
  '((:eq (leaner-ts-test--integration) 21)))

(cort-deftest leaner-ts-mode/real-server-lsp-mode
  '((:eq (leaner-ts-test--lsp-mode-integration) 6)))

(when (and (version<= "31.1" emacs-version)
           (locate-library "vow") (locate-library "vowls"))
  (cort-deftest leaner-ts-mode/real-server-vowls
    '((:eq (leaner-ts-test--integration t) 22))))

;;; leaner-ts-integration-tests.el ends here
