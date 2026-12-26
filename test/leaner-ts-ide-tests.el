;;; leaner-ts-ide-tests.el --- Tests for optional Lean tools  -*- lexical-binding: t; -*-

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

(require 'ert)
(require 'leaner-ts-ide)
(require 'leaner-ts-diff)

(ert-deftest leaner-ts-diff-goals ()
  (with-temp-buffer
    (leaner-ts-diff--render
     ["case left\nn : Nat\nh : P\n⊢ P" "⊢ Q" "⊢ Q" "case right\n⊢ R"]
     ["⊢ Q" "case left\nn : Nat\nh : S\nk : P\n⊢ S" "case next\n⊢ T"])
    (should (equal (buffer-string)
                   (concat "Changed case left\n- h : P\n- ⊢ P\n+ h : S\n+ k : P\n+ ⊢ S\n\n"
                           "Closed goal\n- ⊢ Q\n\nClosed case right\n- case right\n- ⊢ R\n\n"
                           "Added goal\n+ case next\n+ ⊢ T\n\n")))
    (goto-char (point-min))
    (search-forward "- h")
    (should (eq (get-text-property (point) 'face) 'diff-removed))
    (search-forward "+ h")
    (should (eq (get-text-property (point) 'face) 'diff-added))
    (erase-buffer)
    (leaner-ts-diff--render ["⊢ P"] ["⊢ P"])
    (should (equal (buffer-string) "No goal changes\n"))))

(ert-deftest leaner-ts-diff-requests ()
  (with-temp-buffer
    (insert "𝕏 := by intro h; exact h -- done")
    (search-backward "exact")
    (let (positions result)
      (cl-letf (((symbol-function 'leaner-ts-lsp-current) (lambda () 'mock))
                ((symbol-function 'leaner-ts-lsp-document) (lambda (_) "file:///test"))
                ((symbol-function 'leaner-ts-lsp-request-async)
                 (lambda (_ method params success _error)
                   (should (eq method :$/lean/plainGoal))
                   (push (plist-get params :position) positions)
                   (funcall success (if (cdr positions) '(:goals []) '(:goals ["⊢ P"])))))
                ((symbol-function 'display-buffer)
                 (lambda (buffer &rest _) (setq result (with-current-buffer buffer (buffer-string))))))
        (leaner-ts-tactic-diff)
        (should (equal positions '((:line 0 :character 25) (:line 0 :character 18))))
        (should (equal result "Closed goal\n- ⊢ P\n\n"))))))

(ert-deftest leaner-ts-diff-stale-or-missing ()
  (with-temp-buffer
    (insert "  rfl")
    (let (callback)
      (cl-letf (((symbol-function 'leaner-ts-lsp-current) (lambda () 'mock))
                ((symbol-function 'leaner-ts-lsp-document) (lambda (_) "file:///test"))
                ((symbol-function 'leaner-ts-lsp-request-async)
                 (lambda (_ _method _params success _error) (setq callback success))))
        (leaner-ts-tactic-diff)
        (let ((first callback))
          (funcall first nil)
          (should (eq callback first))
          (insert " ")
          (funcall first '(:goals ["⊢ P"]))
          (should (eq callback first)))))))

(ert-deftest leaner-ts-ide-optional ()
  (with-temp-buffer
    (let ((reported 'missing))
      (cl-letf (((symbol-function 'executable-find) #'ignore)
                ((symbol-function 'leaner-ts-ide--run) (lambda (&rest _) (ert-fail "Started tool"))))
        (leaner-ts-leansail-ensure)
        (leaner-ts-format-buffer)
        (leaner-ts-fix-source)
        (leaner-ts-flymake (lambda (items) (setq reported items)))
        (should-not reported)
        (leaner-ts-leanwake-mode 1)
        (should-not leaner-ts-ide--status)
        (leaner-ts-leanwake-mode -1)))))

(ert-deftest leaner-ts-ide-commands ()
  (with-temp-buffer
    (insert "example  : True := by trivial")
    (let (command data)
      (cl-letf (((symbol-function 'executable-find) (lambda (name) (concat "/bin/" name)))
                ((symbol-function 'leaner-ts-eglot-ensure) (lambda (cmd) (setq command cmd)))
                ((symbol-function 'leaner-ts-ide--run)
                 (lambda (_ cmd callback) (setq command cmd) (funcall callback data))))
        (leaner-ts-leansail-ensure)
        (should (equal command '("/bin/leansail" "serve")))
        (setq data '(:Changed t :Source "example : True := by trivial"))
        (leaner-ts-format-buffer)
        (should (equal command '("/bin/leanwisp" "source" "format-source" "--stdin")))
        (should (equal (buffer-string) (plist-get data :Source)))
        (setq data '(:Changed t :Source "unsafe" :Applied [] :Rejected [(:Reason "new-axiom")]))
        (leaner-ts-fix-source)
        (should (equal command '("/bin/leankeel" "source" "fix-source" "--source" "file:///dev/stdin")))
        (should-not (equal (buffer-string) "unsafe"))
        (setq data '(:Changed t :Source "verified" :Applied [(:Rule "test")]))
        (leaner-ts-fix-source)
        (should (equal (buffer-string) "verified"))))))

(ert-deftest leaner-ts-ide-flymake ()
  (with-temp-buffer
    (insert "a\n𝕏h")
    (let (items)
      (cl-letf (((symbol-function 'executable-find) #'identity)
                ((symbol-function 'leaner-ts-ide--run)
                 (lambda (_ cmd callback)
                   (should (member "check-source" cmd))
                   (funcall callback
                            '(:Diagnostics
                              [(:Rule "r" :Level "deny" :Message "bad"
                                      :Range (:Start (:Line 2 :Column 1)
                                                     :End (:Line 2 :Column 2)))])))))
        (leaner-ts-flymake (lambda (ds) (setq items ds)))
        (should (= (flymake-diagnostic-beg (car items)) 4))
        (should (= (flymake-diagnostic-end (car items)) 5))
        (should (eq (flymake-diagnostic-type (car items)) :error))
        (should (equal (string-trim (flymake-diagnostic-text (car items))) "[r] bad"))))))

(ert-deftest leaner-ts-ide-leanwake ()
  (with-temp-buffer
    (setq buffer-file-name (expand-file-name "test/fixtures/lsp/Fixture.lean")
          default-directory (file-name-directory buffer-file-name))
    (let (done)
      (cl-letf (((symbol-function 'executable-find) #'identity)
                ((symbol-function 'leaner-ts-ide--run)
                 (lambda (_ cmd callback no-input)
                   (should no-input)
                   (should (equal (car (last cmd)) "Fixture.lean"))
                   (setq done callback))))
        (leaner-ts-leanwake-mode 1)
        (should (equal leaner-ts-ide--status " Lean: elaborating"))
        (funcall done '(:ElapsedNs 250000000 :FilesWithErrors 0))
        (should (equal leaner-ts-ide--status " Lean: 0.25s"))
        (funcall done '(:ElapsedNs 2 :FilesWithErrors 1))
        (should (equal leaner-ts-ide--status " Lean: errors"))
        (insert "x")
        (should-not leaner-ts-ide--status)
        (leaner-ts-leanwake-mode -1)
        (should-not (memq #'leaner-ts-ide--refresh after-save-hook))))))

(ert-deftest leaner-ts-ide-process ()
  (dolist (edit '(nil t))
    (with-temp-buffer
      (insert "{\"Source\":\"α\"}")
      (let (result)
        (leaner-ts-ide--run 'test '("cat") (lambda (data) (setq result data)))
        (when edit (insert "x"))
        (with-timeout (5 (ert-fail "Process timeout"))
          (while leaner-ts-ide--jobs (accept-process-output nil 0.05)))
        (should (equal result (unless edit '(:Source "α"))))))))

(ert-deftest leaner-ts-ide-diagnostic-exit ()
  (with-temp-buffer
    (insert "{\"Diagnostics\":[],\"Changed\":true,\"Source\":\"invalid\"}")
    (cl-letf (((symbol-function 'process-status) (lambda (_) 'exit))
              ((symbol-function 'process-exit-status) (lambda (_) 254)))
      (should (leaner-ts-ide--result 'check nil (current-buffer)))
      (should-not (leaner-ts-ide--result 'edit nil (current-buffer)))
      (insert "trailing garbage")
      (should-not (leaner-ts-ide--result 'check nil (current-buffer))))))

(ert-deftest leaner-ts-diff-bounds ()
  (with-temp-buffer
    (insert "  " #xB7 " exact h -- proof")
    (search-backward "exact")
    (should (equal (leaner-ts-diff--bounds) '(5 . 12)))
    (insert "\n")
    (let ((transient-mark-mode t))
      (push-mark 1 t t)
      (should (equal (leaner-ts-diff--bounds) '(1 . 6)))))
  (with-temp-buffer
    (insert "  -- comment")
    (should-error (leaner-ts-diff--bounds) :type 'user-error)))

;;; leaner-ts-ide-tests.el ends here
