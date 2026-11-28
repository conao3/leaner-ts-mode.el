;;; leaner-ts-features-tests.el --- Lean editing facilities  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Naoya Yamashita
;; Author: Naoya Yamashita <conao3@gmail.com>
;; Assisted-by: Codex:gpt-6.1-sol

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
(require 'leaner-ts-input)
(require 'leaner-ts-infoview)
(require 'leaner-ts-search)

(cort-deftest leaner-ts-mode/symbols
  '((:equal (cdr (assoc "alpha" leaner-ts--abbreviations)) "α")
    (:eq (> (length leaner-ts--abbreviations) 1800) t)
    (:equal (with-temp-buffer (leaner-ts-insert-symbol "<>") (list (buffer-string) (point)))
            '("⟨⟩" 2))
    (:equal (with-temp-buffer
              (insert "\\alpha")
              (add-hook 'completion-at-point-functions #'leaner-ts-symbol-completion-at-point nil t)
              (completion-at-point) (buffer-string)) "α")
    (:equal (with-temp-buffer
              (set-input-method "Leaner")
              (let ((unread-command-events (string-to-list "alpha ")))
                (concat (quail-input-method ?\\)))) "α")
    (:equal (with-temp-buffer
              (set-input-method "Leaner")
              (let* ((unread-command-events (string-to-list "<> "))
                     (events (quail-input-method ?\\)))
                (dolist (event events)
                  (let ((last-command-event event)) (self-insert-command 1)))
                (while (equal (car unread-command-events) '(no-record . left))
                  (pop unread-command-events) (left-char)))
              (list (buffer-string) (point))) '("⟨⟩" 2))
    (:eq (completion-metadata-get
          (completion-metadata "" #'leaner-ts--symbol-table nil) 'category) 'leaner-ts-abbrev)))

(cort-deftest leaner-ts-mode/tagged-text
  '((:equal (leaner-ts--tagged-text '(:append [(:text "p") (:tag [(:info (:p "1")) (:text " → q")])]))
            "p → q")
    (:equal (leaner-ts--rpc-refs '(:type (:tag [(:info (:p "2")) (:text "Nat")]) :ctx (:p "3")))
            '((:p "2") (:p "3")))
    (:equal (with-temp-buffer
              (leaner-ts--insert-tagged '(:tag [(:info (:p "4")) (:text "Nat")]))
              (list (buffer-substring-no-properties (point-min) (point-max))
                    (get-text-property 1 'leaner-ts-info) (and (button-at 1) t)))
            '("Nat" (:p "4") t))
    (:equal (leaner-ts--rpc-refs '(:type (:tag [(:info (:__rpcref "5")) (:text "Nat")])))
            '((:__rpcref "5")))
    (:eq (string-match-p "No goals" (leaner-ts--info-render nil nil [] 0)) 8)))

(defconst leaner-ts-test--goal
  '(:userName "left" :type (:text "q")
    :hyps [(:names ["α"] :type (:text "Type") :isType t)
           (:names ["inst"] :type (:text "Inhabited α") :isInstance t)
           (:names ["h✝"] :type (:text "p"))
           (:names ["n"] :type (:text "Nat") :val (:text "2"))])
  "A goal with every kind of assumption that display options hide.")

(defun leaner-ts-test--render-goal (&rest options)
  "Render `leaner-ts-test--goal' with OPTIONS bound to t."
  (cl-progv options (make-list (length options) t)
    (leaner-ts--info-render (list :goals (vector leaner-ts-test--goal)) nil [] 0)))

(defconst leaner-ts-test--try-this
  '(:tag [(:widget (:alt (:tag [(:expr (:text "[apply]")) (:text "")])
                    :wi (:id "Lean.Meta.Hint.textInsertionWidget" :javascriptHash "1"
                         :props (:acceptSuggestionProps (:hoverText "Apply suggestion" :kind "text"
                                                         :linkText "[apply]")
                                 :range (:start (:line 0 :character 2) :end (:line 0 :character 8))
                                 :suggestion "exact rfl"))))
          (:text "")])
  "A Try this message embed in the shape Lean 4.35 sends.")

(cort-deftest leaner-ts-mode/infoview-display-options
  '((:eq (and (string-match-p "α : Type" (leaner-ts-test--render-goal))
              (string-match-p "Goal 1 (left)" (leaner-ts-test--render-goal))
              (string-match-p "n : Nat := 2" (leaner-ts-test--render-goal)) t) t)
    (:eq (string-match-p "α : Type" (leaner-ts-test--render-goal 'leaner-ts-infoview-hide-type-assumptions)) nil)
    (:eq (string-match-p "inst" (leaner-ts-test--render-goal 'leaner-ts-infoview-hide-instance-assumptions)) nil)
    (:eq (string-match-p "h✝" (leaner-ts-test--render-goal 'leaner-ts-infoview-hide-inaccessible-assumptions)) nil)
    (:eq (string-match-p ":= 2" (leaner-ts-test--render-goal 'leaner-ts-infoview-hide-let-values)) nil)
    (:eq (string-match-p "(left)" (leaner-ts-test--render-goal 'leaner-ts-infoview-hide-goal-names)) nil)
    (:eq (< (string-match "⊢ q" (leaner-ts-test--render-goal 'leaner-ts-infoview-goal-first))
            (string-match "α : Type" (leaner-ts-test--render-goal 'leaner-ts-infoview-goal-first))) t)))

(cort-deftest leaner-ts-mode/infoview-messages
  '((:equal (mapcar (lambda (line)
                      (leaner-ts--diagnostic-on-line-p
                       '(:range (:start (:line 2 :character 4) :end (:line 4 :character 0))) line))
                    '(1 2 3 4))
            '(nil t t nil))
    (:eq (let ((text (leaner-ts--info-render
                      nil nil
                      [(:severity 1 :message (:text "far") :range (:start (:line 9 :character 0) :end (:line 9 :character 1)))
                       (:severity 2 :message (:text "near") :range (:start (:line 1 :character 0) :end (:line 1 :character 1)))]
                      1)))
           (and (string-match-p "All messages (1 errors, 1 warnings, 0 others)" text)
                (< (string-match "near" text (string-match "All messages" text))
                   (string-match "far" text (string-match "All messages" text)))
                (string-match-p "\\*\\* Warning\nnear" (substring text 0 (string-match "All messages" text)))
                t)) t)))

(cort-deftest leaner-ts-mode/infoview-try-this
  '((:equal (with-temp-buffer
              (leaner-ts--insert-tagged leaner-ts-test--try-this)
              (let ((button (button-at (point-min))))
                (list (buffer-string) (button-get button 'leaner-ts-edit))))
            '("[apply]" (:range (:start (:line 0 :character 2) :end (:line 0 :character 8)) :text "exact rfl")))
    (:equal (let ((source (generate-new-buffer " *lean source*")))
              (unwind-protect
                  (progn
                    (with-current-buffer source (insert "  exact?\n"))
                    (with-temp-buffer
                      (leaner-ts-infoview-mode)
                      (setq leaner-ts--info-source (with-current-buffer source (point-min-marker)))
                      (let ((inhibit-read-only t)) (leaner-ts--insert-tagged leaner-ts-test--try-this))
                      (leaner-ts--info-apply-edit (button-at (point-min))))
                    (with-current-buffer source (buffer-string)))
                (kill-buffer source)))
            "  exact rfl\n")))

(cort-deftest leaner-ts-mode/lsp-positions
  '((:equal (with-temp-buffer
              (insert "a𝔸b\nxy")
              (list (leaner-ts-lsp-point-to-position 4) (leaner-ts-lsp-point-to-position 6)
                    (leaner-ts-lsp-position-to-point '(:line 0 :character 3))
                    (leaner-ts-lsp-position-to-point '(:line 1 :character 1))))
            '((:line 0 :character 4) (:line 1 :character 1) 3 6))))

(cort-deftest leaner-ts-mode/lsp-independence
  '((:eq (or (featurep 'eglot) (featurep 'lsp-mode)) nil)
    (:equal (let ((table (make-hash-table :test #'equal)) (inner (make-hash-table :test #'equal)))
              (puthash "__rpcref" "3" inner)
              (puthash "info" inner table)
              (puthash "goals" (vector inner) table)
              (require 'leaner-ts-lsp-mode)
              (leaner-ts-lsp-mode--value table))
            '(:info (:__rpcref "3") :goals [(:__rpcref "3")]))
    (:eq (featurep 'lsp-mode) nil)))

(cort-deftest leaner-ts-mode/module-metadata
  '((:equal (leaner-ts--module-source "/work/pkg/.lake/build/lib/lean/" "Example/One")
            "/work/pkg/Example/One.lean")
    (:equal (leaner-ts--module-source "/toolchain/lib/lean/" "Init/Prelude")
            "/toolchain/src/lean/Init/Prelude.lean")
    (:eq (completion-metadata-get
          (completion-metadata "" (leaner-ts--module-table '(("Init" . "/Init.lean"))) nil)
          'category) 'leaner-ts-module)
    (:eq (completion-metadata-get
          (completion-metadata "" (leaner-ts--loogle-table '((:name "Nat.add" :type "Nat → Nat → Nat" :module "Init"))) nil)
          'category) 'leaner-ts-declaration)))

(cort-deftest leaner-ts-mode/infoview-state
  '((:equal (with-temp-buffer
              (leaner-ts-infoview-mode)
              (let ((inhibit-read-only t)) (insert "* Goals\n** One\n*** h : True\n"))
              (mapcar #'car (leaner-ts--info-index))) '("Goals" "One" "h : True"))
    (:eq (with-temp-buffer
           (leaner-ts-infoview-mode)
           (leaner-ts-infoview-freeze-mode 1)
           leaner-ts-infoview-freeze-mode) t)
    (:eq (let ((source (generate-new-buffer " *lean source*")))
           (unwind-protect
               (save-window-excursion
                 (switch-to-buffer source)
                 (insert "abc")
                 (with-temp-buffer
                   (leaner-ts-infoview-mode)
                   (setq leaner-ts--info-source (with-current-buffer source (point-min-marker)))
                   (ignore-errors (leaner-ts--info-refresh t))
                   (eq (marker-buffer leaner-ts--info-source) source)))
             (kill-buffer source))) t)))

;;; leaner-ts-features-tests.el ends here
