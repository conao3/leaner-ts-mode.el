;;; leaner-ts-features-tests.el --- Lean editing facilities  -*- lexical-binding: t; -*-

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
(require 'leaner-ts-input)
(require 'leaner-ts-infoview)
(require 'leaner-ts-search)
(require 'leaner-ts-vowls)

(cort-deftest leaner-ts-mode/symbols
  '((:equal (cdr (assoc "alpha" leaner-ts--abbreviations)) "α")
    (:equal (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt choices &rest _)
                         (car (all-completions "alpha  α  GREEK" choices)))))
              (leaner-ts--read-symbol))
            "alpha")
    (:equal (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt choices &rest _)
                         (and (test-completion "or" choices) "or"))))
              (leaner-ts--read-symbol))
            "or")
    (:equal (mapcar (lambda (input)
                      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "or")))
                        (leaner-ts--read-symbol))
                      (cdr (assoc (car (leaner-ts--sort-symbol-labels
                                        (mapcar #'car leaner-ts--symbol-choices) input))
                                  leaner-ts--symbol-choices)))
                    '("or" "a" "to" "G" "g" "foral"))
            '("or" "a" "to" "G" "g" "forall"))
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
    (:equal (substring-no-properties (leaner-ts--info-render nil nil [] 0)) "All messages (0)\n")
    (:eq (string-match-p "No goals" (leaner-ts--info-render '(:goals []) nil [] 0)) 13)))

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
              (string-match-p "^1 goal\ncase left$" (leaner-ts-test--render-goal))
              (string-match-p "n : Nat := 2" (leaner-ts-test--render-goal)) t) t)
    (:eq (string-match-p "α : Type" (leaner-ts-test--render-goal 'leaner-ts-infoview-hide-type-assumptions)) nil)
    (:eq (string-match-p "inst" (leaner-ts-test--render-goal 'leaner-ts-infoview-hide-instance-assumptions)) nil)
    (:eq (string-match-p "h✝" (leaner-ts-test--render-goal 'leaner-ts-infoview-hide-inaccessible-assumptions)) nil)
    (:eq (string-match-p ":= 2" (leaner-ts-test--render-goal 'leaner-ts-infoview-hide-let-values)) nil)
    (:eq (string-match-p "case left" (leaner-ts-test--render-goal 'leaner-ts-infoview-hide-goal-names)) nil)
    (:eq (< (string-match "⊢ q" (leaner-ts-test--render-goal 'leaner-ts-infoview-goal-first))
            (string-match "α : Type" (leaner-ts-test--render-goal 'leaner-ts-infoview-goal-first))) t)))

(cort-deftest leaner-ts-mode/infoview-diff
  '((:equal (mapcar (lambda (status)
                      (with-temp-buffer
                        (leaner-ts--insert-tagged
                         (list :tag (vector (list :diffStatus status) '(:text "p"))))
                        (get-text-property 1 'face)))
                    '("wasChanged" "wasInserted" "willInsert" "willChange" "willDelete" "wasDeleted"))
            '(diff-added diff-added diff-added diff-removed diff-removed diff-removed))
    (:eq (and (facep 'diff-added) (facep 'diff-removed) t) t)))

(cort-deftest leaner-ts-mode/infoview-outline
  '((:equal (with-temp-buffer
              (leaner-ts-infoview-mode)
              (let ((inhibit-read-only t))
                (insert (leaner-ts-test--render-goal)))
              (goto-char (point-max))
              (list (progn (leaner-ts--info-outline-search nil nil t) (leaner-ts--info-heading-key (point)))
                    (progn (leaner-ts--info-outline-search nil nil t) (leaner-ts--info-heading-key (point)))))
            '("All messages" "Tactic state > case left"))
    (:equal (with-temp-buffer
              (leaner-ts-infoview-mode)
              (let ((inhibit-read-only t))
                (insert (leaner-ts--info-render
                         nil nil [(:severity 1 :message (:text "boom")
                                   :range (:start (:line 3 :character 2) :end (:line 3 :character 3)))] 6))
                (setq leaner-ts--info-folded '("All messages" "All messages > Error line:4:3"))
                (leaner-ts--info-fold-headings leaner-ts--info-folded))
              (leaner-ts--info-folded-headings))
            '("All messages" "All messages > Error line:4:3"))
    (:equal (with-temp-buffer
              (leaner-ts-infoview-mode)
              (let ((inhibit-read-only t))
                (insert (leaner-ts--info-render
                         nil nil [(:severity 1 :message (:text "boom")
                                   :range (:start (:line 3 :character 2) :end (:line 3 :character 3)))] 3))
                (leaner-ts--info-fold-headings '("All messages"))
                (setq leaner-ts--info-folded (leaner-ts--info-folded-headings))
                (erase-buffer)
                (insert (leaner-ts--info-render
                         nil nil [(:severity 1 :message (:text "boom")
                                   :range (:start (:line 3 :character 2) :end (:line 3 :character 3)))] 3))
                (leaner-ts--info-fold-headings leaner-ts--info-folded))
              (list leaner-ts--info-folded
                    (outline-invisible-p (save-excursion (goto-char (point-min)) (search-forward "boom")))))
            '(("All messages") nil))))

(cort-deftest leaner-ts-mode/infoview-traces
  '((:equal (with-temp-buffer
              (leaner-ts--insert-tagged '(:append [(:text "a ") (:tag ["highlighted" (:text "match")])]))
              (list (buffer-string) (get-text-property 3 'face)))
            '("a match" leaner-ts-infoview-match))
    (:equal (with-temp-buffer
              (let ((message '(:tag [(:trace (:indent 0 :cls "C" :collapsed t :msg (:text "root")
                                              :children (:strict [(:tag [(:trace (:indent 1 :cls "D" :collapsed nil
                                                                                  :msg (:text "child") :children (:strict [])))
                                                                         (:text "")])])))
                                     (:text "")])))
                (leaner-ts--insert-message message message)
                (let ((collapsed (buffer-substring-no-properties (point-min) (point-max))))
                  (leaner-ts--info-expand-trace (button-at (text-property-not-all (point-min) (point-max) 'leaner-ts-strict nil)))
                  (goto-char (point-min))
                  (search-forward "child")
                  (pcase-let ((`(,value ,start ,end) (leaner-ts--info-message-bounds)))
                    (list collapsed (buffer-substring-no-properties (point-min) (point-max))
                          (and (eq value message) (= start (point-min)) (= end (point-max))))))))
            '("[C] root ▶\n" "[C] root\n  [D] child\n" t))))

(cort-deftest leaner-ts-mode/infoview-trace-search-order
  '((:equal
     (with-temp-buffer
       (leaner-ts--insert-message '(:text "original") '(:text "original"))
       (goto-char (point-min))
       (let ((leaner-ts--info-session (leaner-ts--make-session))
             callbacks)
         (cl-letf (((symbol-function 'leaner-ts--rpc-call)
                    (lambda (_session _position _method _params success _failure)
                      (push success callbacks))))
           (leaner-ts-infoview-search-trace "first")
           (leaner-ts-infoview-search-trace "second")
           (funcall (nth 0 callbacks) '(:text "second"))
           (funcall (nth 1 callbacks) '(:text "first"))
           (let ((last-search (buffer-string)))
             (leaner-ts-infoview-search-trace "third")
             (leaner-ts-infoview-search-trace "")
             (funcall (car callbacks) '(:text "third"))
             (list last-search (buffer-string))))))
     '("second" "original"))
    (:equal
     (with-temp-buffer
       (let ((message '(:tag [(:trace (:cls "C" :msg (:text "root") :children (:lazy (:p "1"))))
                              (:text "")]))
             (leaner-ts--info-session (leaner-ts--make-session))
             callback)
         (leaner-ts--insert-message message message)
         (goto-char (point-min))
         (cl-letf (((symbol-function 'leaner-ts--rpc-call)
                    (lambda (_session _position _method _params success _failure)
                      (setq callback success))))
           (leaner-ts--info-expand-trace
            (button-at (text-property-not-all (point-min) (point-max) 'leaner-ts-lazy nil)))
           (leaner-ts-infoview-search-trace "")
           (funcall callback [(:text "late children")]))
         (buffer-substring-no-properties (point-min) (point-max))))
     "[C] root ▶\n")))

(defconst leaner-ts-test--html-panel
  '(:id "ProofWidgets.HtmlDisplayPanel" :javascriptHash "1"
    :props (:html (:element ["b" [] [(:text "Hello ") (:element ["i" [] [(:text "widgets")]])]])))
  "A panel widget in the shape `#html' produces.")

(defconst leaner-ts-test--svg
  '(:element ["svg" [["width" "120"] ["height" "60"]]
              [(:element ["circle" [["cx" "30"] ["cy" "30"] ["r" "20"] ["fill" "red"]] []])
               (:element ["text" [["x" "1"]] [(:text "a<b")]])]])
  "An SVG tree in the shape ProofWidgets sends.")

(cort-deftest leaner-ts-mode/infoview-widgets
  '((:equal (substring-no-properties
             (leaner-ts--info-render nil nil [] 0 (vector leaner-ts-test--html-panel)))
            "HtmlDisplayPanel\nHello widgets\n\nAll messages (0)\n")
    (:equal (with-temp-buffer
              (leaner-ts--insert-html '(:element ["b" [] [(:text "Hello")]]))
              (get-text-property 1 'face))
            'bold)
    (:equal (leaner-ts--html-xml leaner-ts-test--svg)
            "<svg width=\"120\" height=\"60\" xmlns=\"http://www.w3.org/2000/svg\"><circle cx=\"30\" cy=\"30\" r=\"20\" fill=\"red\"></circle><text x=\"1\">a&lt;b</text></svg>")
    (:equal (with-temp-buffer
              (leaner-ts--insert-html '(:element ["ul" [] [(:element ["li" [] [(:text "one")]])
                                                         (:element ["li" [] [(:text "two")]])]]))
              (buffer-string))
            "• one\n• two\n")
    (:equal (substring-no-properties
             (leaner-ts--info-render nil nil [] 0 (vector '(:id "Some.Widget" :javascriptHash "2" :props nil))))
            "Widget\nLoading...\n\nAll messages (0)\n")
    (:equal (leaner-ts--widget-rpc-method
             "import*as e from\"react\";const m=\"Mathlib.Tactic.Conv.SelectionPanel.rpc\",g='false';")
            "Mathlib.Tactic.Conv.SelectionPanel.rpc")
    (:equal (leaner-ts--widget-rpc-method "const m=\"Foo.rpc._cancellable\",g='true';")
            "Foo.rpc")
    (:equal (leaner-ts--widget-rpc-method "import \"react\"; call(\"ProofWidgets.checkRequest\", \"Foo.bar\")")
            "Foo.bar")
    (:equal (leaner-ts--html-xml '(:element ["line" [["strokeWidth" 4] ["className" "a"] ["viewBox" "0 0 1 1"]
                                                     ["style" (:fontSize "12px")]] []]))
            "<line stroke-width=\"4\" class=\"a\" viewBox=\"0 0 1 1\" style=\"font-size: 12px;\"></line>")))

(cort-deftest leaner-ts-mode/infoview-selection
  '((:equal (leaner-ts--goals-location '("_uniq.1" target nil "/0/1"))
            '(:mvarId "_uniq.1" :loc (:target "/0/1")))
    (:equal (leaner-ts--goals-location '("_uniq.1" hypType "_uniq.2" "/1"))
            '(:mvarId "_uniq.1" :loc (:hypType ["_uniq.2" "/1"])))
    (:equal (mapcar (lambda (location)
                      (leaner-ts--location-within-p location '(:mvarId "_uniq.1" :loc (:target "/0"))))
                    '(("_uniq.1" target nil "/0") ("_uniq.1" target nil "/0/1") ("_uniq.1" target nil "/01")
                      ("_uniq.1" target nil "/1") ("_uniq.2" target nil "/0") ("_uniq.1" hypType "_uniq.3" "/0")))
            '(t t nil nil nil nil))
    (:equal (let ((source (generate-new-buffer " *lean source*")))
              (unwind-protect
                  (progn
                    (with-current-buffer source (insert "by\n  conv?\n"))
                    (with-temp-buffer
                      (leaner-ts-infoview-mode)
                      (setq leaner-ts--info-render-key (list source (buffer-chars-modified-tick source)))
                      (let ((inhibit-read-only t))
                        (leaner-ts--insert-html
                         '(:component ["1" "default"
                                       (:edit (:textDocument (:uri "file:///x.lean" :version 1)
                                               :edits [(:range (:start (:line 1 :character 2) :end (:line 1 :character 7))
                                                        :newText "skip")])
                                        :newSelection (:start (:line 1 :character 2) :end (:line 1 :character 6)))
                                       [(:text "Generate")]])))
                      (save-window-excursion
                        (leaner-ts--info-apply-edit-link (button-at (point-min)))
                        (list (with-current-buffer source (buffer-string))
                              (buffer-substring-no-properties (point) (mark))))))
                (kill-buffer source)))
            '("by\n  skip\n" "skip"))))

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
           (and (string-match-p "All messages (2)" text)
                (< (string-match "near" text (string-match "All messages" text))
                   (string-match "far" text (string-match "All messages" text)))
                (string-match-p "^Messages (1)\nWarning line:2:1\nnear" (substring text 0 (string-match "All messages" text)))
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
                      (setq leaner-ts--info-render-key (list source (buffer-chars-modified-tick source)))
                      (let ((inhibit-read-only t)) (leaner-ts--insert-tagged leaner-ts-test--try-this))
                      (leaner-ts--info-apply-edit (button-at (point-min))))
                    (with-current-buffer source (buffer-string)))
                (kill-buffer source)))
            "  exact rfl\n")))

(cort-deftest leaner-ts-mode/infoview-edit-source
  '((:equal
     (with-temp-buffer
       (let ((next-source (point-min-marker)))
         (insert "untouched")
         (with-temp-buffer
           (insert "日本語 𝔸x\n  exact?\n")
           (narrow-to-region (line-beginning-position) (point-max))
           (let ((source (current-buffer))
                 (edit '(:range (:start (:line 0 :character 6) :end (:line 0 :character 7))
                         :newText "α")))
             (with-temp-buffer
               (setq leaner-ts--info-source next-source
                     leaner-ts--info-render-key (list source (buffer-chars-modified-tick source)))
               (leaner-ts--info-apply-text-edits (list edit))
               (list (condition-case nil
                         (leaner-ts--info-apply-text-edits (list edit))
                       (user-error 'stale))
                     (with-current-buffer source
                       (list (buffer-narrowed-p) (save-restriction (widen) (buffer-string))))
                     (with-current-buffer (marker-buffer next-source) (buffer-string))))))))
     '(stale (t "日本語 𝔸α\n  exact?\n") "untouched"))
    (:equal
     (with-temp-buffer
       (insert "x")
       (let ((key (list (current-buffer) (buffer-chars-modified-tick)))
             (at-start '(:start (:line 0 :character 0) :end (:line 0 :character 0))))
         (with-temp-buffer
           (setq leaner-ts--info-render-key key)
           (with-current-buffer
               (leaner-ts--info-apply-text-edits
                (list (list :range at-start :newText "a") (list :range at-start :newText "b")))
             (buffer-string)))))
     "abx")))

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

(cort-deftest leaner-ts-mode/lsp-visit-narrowed
  '((:equal
     (let ((file (make-temp-file "leaner-ts-visit-" nil ".txt" "one\ntwo\nthree\n")))
       (unwind-protect
           (save-window-excursion
             (with-current-buffer (find-file-noselect file)
               (narrow-to-region (point-min) 4)
               (cl-letf (((symbol-function 'leaner-ts-lsp-uri-to-path) (lambda (_connection uri) uri)))
                 (leaner-ts-lsp-visit-location
                  nil (list :uri file :range '(:start (:line 2 :character 1) :end (:line 2 :character 2)))))
               (prog1 (list (line-number-at-pos nil t) (current-column))
                 (kill-buffer))))
         (delete-file file)))
     '(3 1))))

(defun leaner-ts-test--vowls-start (live)
  "Open an infoview whose start command attaches a vowls server.
Return the messages shown while the server is LIVE or still starting."
  (let ((source (generate-new-buffer " *lean source*"))
        (leaner-ts-vowls--connections (make-hash-table :test #'eq))
        (leaner-ts-lsp-connection-functions (list #'leaner-ts-vowls--current))
        servers fetched info)
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function 'vowls-buffer-servers) (lambda () servers))
                    ((symbol-function 'vowls-server-language-id) (lambda (_) "lean4"))
                    ((symbol-function 'vowls-server-live-p) (lambda (_) live))
                    ((symbol-function 'leaner-ts-lsp-position) #'ignore)
                    ((symbol-function 'leaner-ts--info-fetch) (lambda (&rest _) (setq fetched t))))
            (switch-to-buffer source)
            (leaner-ts-mode)
            (let ((leaner-ts-infoview-start-function (lambda () (setq servers '(lean)))))
              (setq info (leaner-ts-infoview)))
            (list fetched (buffer-local-value 'header-line-format info))))
      (when (buffer-live-p info) (kill-buffer info))
      (kill-buffer source))))

(cort-deftest leaner-ts-mode/infoview-start
  '((:equal (leaner-ts-test--vowls-start t) '(t nil))
    (:equal (leaner-ts-test--vowls-start nil) '(nil "The Lean server is not ready"))))

(defun leaner-ts-test--progress-text (live)
  "Return the mode line progress of a buffer whose vowls server is LIVE."
  (with-temp-buffer
    (leaner-ts-mode)
    (setq leaner-ts--processing 2)
    (let ((leaner-ts-vowls--connections (make-hash-table :test #'eq))
          (leaner-ts-lsp-connection-functions (list #'leaner-ts-vowls--current)))
      (cl-letf (((symbol-function 'vowls-buffer-servers) (lambda () '(lean)))
                ((symbol-function 'vowls-server-language-id) (lambda (_) "lean4"))
                ((symbol-function 'vowls-server-live-p) (lambda (_) live)))
        (eval (cadr mode-line-process) t)))))

(cort-deftest leaner-ts-mode/progress
  '((:equal (leaner-ts-test--progress-text t) " Lean:2")
    (:equal (leaner-ts-test--progress-text nil) nil)))

(defun leaner-ts-test--vowls-error (reason)
  "Return the error callback value for a request rejected with REASON."
  (cl-letf (((symbol-function 'vowls-request)
             (lambda (_server method params &rest args)
               (unless (equal (list method params args) '(:$/lean/rpc/call nil (:timeout 10)))
                 (error "Unexpected request"))
               reason))
            ((symbol-function 'vow-then)
             (lambda (value _success reject) (funcall reject value)))
            ((symbol-function 'vowls-error-message) (lambda (_) "Timed out")))
    (leaner-ts-lsp-request-async (leaner-ts-vowls--make-connection 'lean)
                                 :$/lean/rpc/call nil #'ignore #'identity)))

(defun leaner-ts-test--vowls-notifications ()
  "Return the processing counts seen by the Lean update hook."
  (with-temp-buffer
    (let* ((source (current-buffer))
           (leaner-ts-vowls--connections (make-hash-table :test #'eq))
           counts
           (leaner-ts-lsp-update-functions
            (list (lambda (buffer)
                    (when (eq source buffer) (push leaner-ts--processing counts))))))
      (cl-letf (((symbol-function 'vowls-buffer-servers) (lambda () '(other lean)))
                ((symbol-function 'vowls-server-language-id)
                 (lambda (server) (if (eq server 'lean) "lean4" "other")))
                ((symbol-function 'leaner-ts-lsp-uri-buffer)
                 (lambda (connection uri)
                   (and (eq connection (leaner-ts-vowls--current))
                        (equal uri "file:///Test.lean") source))))
        (dolist (server '(other lean))
          (leaner-ts-vowls--notification
           server '$/lean/fileProgress '(:textDocument (:uri "file:///Test.lean") :processing [a b]))
          (leaner-ts-vowls--notification
           server 'textDocument/publishDiagnostics '(:uri "file:///Test.lean"))
          (leaner-ts-vowls--notification server 'window/logMessage nil))
        (list (hash-table-count leaner-ts-vowls--connections) counts)))))

(cort-deftest leaner-ts-mode/vowls
  '((:eq (or (featurep 'vowls) (featurep 'vow)) nil)
    (:equal (leaner-ts-test--vowls-error '(vowls-server-error -32900 "Reconnect"))
            '(:code -32900 :message "Reconnect"))
    (:eq (cl-every (lambda (code)
                     (leaner-ts-lsp-reconnect-error-p
                      (leaner-ts-test--vowls-error (list 'vowls-server-error code "Retry"))))
                   '(-32900 -32901 -32902 -32801)) t)
    (:equal (leaner-ts-test--vowls-error '(vowls-timeout :$/lean/rpc/call))
            '(:message "Timed out"))
    (:equal (leaner-ts-test--vowls-notifications) '(1 (2 2)))
    (:eq (with-temp-buffer
           (leaner-ts-mode)
           (let ((exec-path nil))
             (condition-case err (leaner-ts-vowls-ensure)
               (user-error (string-prefix-p "Lake must" (cadr err))))))
         t)))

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
              (let ((inhibit-read-only t)) (insert (leaner-ts-test--render-goal)))
              (mapcar #'car (leaner-ts--info-index))) '("Tactic state" "case left" "All messages (0)"))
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

(cort-deftest leaner-ts-mode/infoview-lifecycle
  '((:equal
     (with-temp-buffer
       (let ((source (point-min-marker)))
         (with-temp-buffer
           (leaner-ts-infoview-mode)
           (let* ((info (current-buffer))
                  (keepalive (run-at-time 60 nil #'ignore))
                  (session (leaner-ts--make-session :timer keepalive))
                  (pending (leaner-ts--make-session))
                  (update (run-at-time 60 nil #'ignore))
                  (highlight (make-overlay 1 1)))
             (save-window-excursion
               (delete-other-windows)
               (let ((one (split-window-vertically))
                     (two (split-window-horizontally)))
                 (set-window-buffer one info)
                 (set-window-buffer two info)
                 (setq leaner-ts--info-source source
                       leaner-ts--info-session session
                       leaner-ts--info-pending pending
                       leaner-ts--info-update-timer update
                       leaner-ts--info-fetch-start (float-time)
                       leaner-ts--info-highlight highlight)
                 (leaner-ts--info-start-timer)
                 (let ((idle leaner-ts--info-timer))
                   (leaner-ts-infoview-freeze-mode 1)
                   (delete-window one)
                   (leaner-ts--info-idle info)
                   (let ((still-visible (eq session leaner-ts--info-session)))
                     (delete-window two)
                     (leaner-ts--info-idle info)
                     (list still-visible
                           (leaner-ts--session-closed pending)
                           (leaner-ts--session-closed session)
                           (not (or leaner-ts--info-timer leaner-ts--info-update-timer
                                    leaner-ts--info-fetch-start leaner-ts--info-session
                                    leaner-ts--info-pending (overlay-buffer highlight)
                                    (memq idle timer-idle-list)
                                    (memq keepalive timer-list)
                                    (memq update timer-list))))))))))))
     '(t t t t))
    (:eq
     (with-temp-buffer
       (leaner-ts-infoview-mode)
       (let ((session (leaner-ts--make-session)))
         (setq leaner-ts--info-session session leaner-ts--info-serial 1)
         (fundamental-mode)
         (leaner-ts-infoview-mode)
         (and (leaner-ts--session-closed session) (> leaner-ts--info-serial 1))))
     t)
    (:equal
     (with-temp-buffer
       (let ((source (generate-new-buffer " *lean source*"))
             (session (leaner-ts--make-session)))
         (unwind-protect
             (progn
               (leaner-ts-infoview-mode)
               (with-current-buffer source
                 (add-hook 'kill-buffer-hook #'leaner-ts--info-source-killed nil t))
               (setq leaner-ts--info-source (with-current-buffer source (point-min-marker))
                     leaner-ts--info-session session)
               (leaner-ts--info-start-timer)
               (leaner-ts-infoview-freeze-mode 1)
               (kill-buffer source)
               (list (marker-buffer leaner-ts--info-source) leaner-ts--info-timer
                     leaner-ts--info-session (leaner-ts--session-closed session)))
           (when (buffer-live-p source) (kill-buffer source)))))
     '(nil nil nil t))
    (:equal
     (with-temp-buffer
       (leaner-ts-infoview-mode)
       (let ((inhibit-read-only t))
         (insert (propertize "ab" 'display "old")))
       (narrow-to-region 2 3)
       (leaner-ts--info-install (propertize "ab" 'face 'bold) nil nil nil)
       (list (buffer-narrowed-p)
             (get-text-property (point-min) 'display)
             (get-text-property (point-min) 'face)))
     '(t nil bold))))

(cort-deftest leaner-ts-mode/infoview-copy-goal
  '((:equal
     (with-temp-buffer
       (leaner-ts-infoview-mode)
       (let ((kill-ring nil)
             (interprogram-cut-function nil)
             (text (leaner-ts--info-render
                    '(:goals [(:userName "left" :hyps [(:names ["p"] :type "Prop")] :type "True")
                              (:userName "right" :type (:append [(:text "p") (:text " → p")]))])
                    '(:type "Nat") nil 0)))
         (leaner-ts--info-install text nil nil nil)
         (goto-char (point-min))
         (search-forward "case left")
         (beginning-of-line)
         (outline-hide-entry)
         (leaner-ts-infoview-copy-goal)
         (goto-char (point-min))
         (search-forward "⊢ p → p")
         (leaner-ts-infoview-copy-goal t)
         (search-forward "⊢ Nat")
         (leaner-ts-infoview-copy-goal)
         (goto-char (point-min))
         (list kill-ring
               (condition-case nil
                   (leaner-ts-infoview-copy-goal)
                 (user-error t)))))
     '(("⊢ Nat" "p → p" "case left\np : Prop\n⊢ True") t))))

(cort-deftest leaner-ts-mode/infoview-change-source
  '((:equal
     (let ((old (generate-new-buffer " *lean old source*"))
           (new (generate-new-buffer " *lean new source*")))
       (unwind-protect
           (with-temp-buffer
             (leaner-ts-infoview-mode)
             (leaner-ts--info-set-source old 1)
             (let ((serial leaner-ts--info-serial)
                   (session (leaner-ts--make-session))
                   (pending (leaner-ts--make-session)))
               (leaner-ts--info-install (leaner-ts-test--render-goal) session nil 'old)
               (setq leaner-ts--info-pending pending
                     leaner-ts--info-selection '(old)
                     leaner-ts--info-rendered "Old goals"
                     header-line-format "Old source")
               (leaner-ts--info-set-source new 1)
               (list (eq new (marker-buffer leaner-ts--info-source))
                     (not (leaner-ts--info-valid-p
                           (current-buffer) serial old (buffer-chars-modified-tick old)))
                     (leaner-ts--session-closed session)
                     (leaner-ts--session-closed pending)
                     (buffer-string)
                     leaner-ts--info-selection
                     leaner-ts--info-rendered
                     header-line-format)))
         (kill-buffer old)
         (kill-buffer new)))
     '(t t t t "" nil nil nil))))

(defun leaner-ts-test--hover-text ()
  "Return the popup text of a term, and whether its parts keep references."
  (with-temp-buffer
    (leaner-ts--hover-insert
     '(:exprExplicit (:tag [(:info (:p "1")) (:append [(:tag [(:info (:p "2")) (:text "f")]) (:text " x")])])
       :type (:tag [(:info (:p "3")) (:text "Nat")])
       :doc " Doubles a number. "))
    (list (buffer-string)
          (plist-get (get-text-property 1 'leaner-ts-info) :p)
          (plist-get (get-text-property 3 'leaner-ts-info) :p)
          (plist-get (get-text-property 7 'leaner-ts-info) :p))))

(cort-deftest leaner-ts-mode/infoview-hover
  '((:equal (leaner-ts-test--hover-text) '("f x : Nat\n\nDoubles a number." "2" "1" "3"))
    (:equal (with-temp-buffer
              (leaner-ts--hover-insert '(:type (:text "Prop")))
              (buffer-string)) "Prop")
    (:equal (with-temp-buffer
              (insert-text-button "f" 'type 'leaner-ts-term)
              (get-text-property 1 'mouse-face))
            nil)
    (:eq (let ((source (generate-new-buffer " *lean source*")))
           (unwind-protect
               (save-window-excursion
                 (delete-other-windows)
                 (switch-to-buffer source)
                 (let ((window (selected-window)))
                   (with-temp-buffer
                     (leaner-ts-infoview-mode)
                     (setq leaner-ts--info-source (with-current-buffer source (point-min-marker)))
                     (eq (leaner-ts--info-source-window (current-buffer)) window))))
             (kill-buffer source)))
         t)
    (:equal (let ((leaner-ts-infoview-hover nil))
              (leaner-ts--hover-help-echo (selected-window) nil 1))
            "RET: definition; move point here for type and documentation")
    (:equal (let ((window (selected-window)))
              (list (leaner-ts--hover-kept-level
                     `((:level 1 :window ,window :start 10 :end 15 :buffer nil)) (cons window 12))
                    (leaner-ts--hover-kept-level
                     `((:level 1 :window ,window :start 10 :end 15 :buffer nil)) (cons window 15))
                    (leaner-ts--hover-kept-level
                     `((:level 1 :window ,window :start 10 :end 15 :buffer nil)
                       (:level 2 :window ,window :start 1 :end 3 :buffer ,(window-buffer window)))
                     (cons window 40))
                    (leaner-ts--hover-kept-level
                     `((:level 1 :window ,window :start 10 :end 15 :buffer nil)) nil)))
            '(1 0 2 0))
    (:equal (list (leaner-ts--hover-poshandler
                   '(:position [100 40 60] :posframe-width 200 :posframe-height 80
                     :parent-frame-width 800 :parent-frame-height 600))
                  (leaner-ts--hover-poshandler
                   '(:position [700 540 560] :posframe-width 200 :posframe-height 80
                     :parent-frame-width 800 :parent-frame-height 600)))
            '((100 . 60) (600 . 460)))
    (:equal (with-temp-buffer
              (leaner-ts--insert-markdown
               "Natural numbers.\n\nSpecial-cased by the kernel and\nthe compiler ([GMP](https://gmplib.org/)); `Nat` is **fast**.\n\n* one\n  more\n* two\n\n```lean\nexample : 1 = 1 := rfl\n  indented\n```")
              (list (buffer-string)
                    (let ((case-fold-search nil))
                      (get-text-property (1+ (string-match "Nat\\b" (buffer-string))) 'face))
                    (and (button-at (1+ (string-search "GMP" (buffer-string)))) t)))
            '("Natural numbers.\n\nSpecial-cased by the kernel and the compiler (GMP); Nat is fast.\n\n* one more\n* two\n\nexample : 1 = 1 := rfl\n  indented"
              leaner-ts-infoview-code t))))

(cort-deftest leaner-ts-features/module-capf-no-project
  '((:eq
     (let ((dir (make-temp-file "leaner-ts-no-project-" t)))
       (unwind-protect
           (with-temp-buffer
             (setq default-directory (file-name-as-directory dir))
             (insert "import Ma")
             (cl-letf (((symbol-function 'read-directory-name)
                        (lambda (&rest _) (error "Unexpected directory prompt")))
                       ((symbol-function 'read-file-name)
                        (lambda (&rest _) (error "Unexpected file prompt")))
                       ((symbol-function 'completing-read)
                        (lambda (&rest _) (error "Unexpected completing-read prompt")))
                       ((symbol-function 'project-prompt-project-dir)
                        (lambda (&rest _) (error "Unexpected project prompt"))))
               (leaner-ts-module-completion-at-point)))
         (delete-directory dir t)))
     nil)
    (:equal
     (let ((dir (make-temp-file "leaner-ts-lake-missing-" t))
           calls)
       (unwind-protect
           (let ((project-list-file (expand-file-name "projects.eld" dir)))
             (write-region "" nil (expand-file-name "lakefile.toml" dir))
             (with-temp-buffer
               (setq default-directory (file-name-as-directory dir))
               (add-hook 'project-find-functions #'leaner-ts--project-find nil t)
               (insert "import Ma")
               (cl-letf (((symbol-function 'process-file)
                          (lambda (&rest args)
                            (push args calls)
                            (signal 'file-missing '("Searching for program" "No such file or directory" "lake")))))
                 (list (leaner-ts-module-completion-at-point) calls))))
         (delete-directory dir t)))
     '(nil (("lake" nil t nil "env"))))))

(cort-deftest leaner-ts-features/module-capf-imports
  '((:equal
     (cl-letf (((symbol-function 'project-current) (lambda (&rest _) '(leaner-ts . "/work/")))
               ((symbol-function 'leaner-ts--modules) (lambda (&rest _) '(("Main" . "/work/Main.lean")))))
       (mapcar (lambda (line)
                 (with-temp-buffer
                   (insert line)
                   (when-let* ((capf (leaner-ts-module-completion-at-point)))
                     (buffer-substring (nth 0 capf) (nth 1 capf)))))
               '("import Ma" "public import Ma" "meta import Ma" "public meta import all Ma"
                 "import all Ma" "open Ma")))
     '("Ma" "Ma" "Ma" "Ma" "Ma" nil))))

(cort-deftest leaner-ts-features/eldoc-goal-without-server
  '((:eq
     (with-temp-buffer
       (leaner-ts-mode)
       (let ((leaner-ts-lsp-connection-functions nil))
         (leaner-ts-eldoc-goal #'ignore)))
     nil)))

(cort-deftest leaner-ts-features/find-module-empty-input
  '((:eq
     (cl-letf (((symbol-function 'leaner-ts--modules)
                (lambda (&optional _refresh) '(("Init" . "/Init.lean"))))
               ((symbol-function 'completing-read)
                (lambda (&rest _) "")))
       (condition-case nil
           (progn (leaner-ts-find-module) nil)
         (user-error t)))
     t)
    (:eq
     (cl-letf (((symbol-function 'leaner-ts--modules)
                (lambda (&optional _refresh) '(("Init" . "/Init.lean"))))
               ((symbol-function 'completing-read)
                (lambda (&rest _) "Missing")))
       (condition-case nil
           (progn (leaner-ts-find-module) nil)
         (user-error t)))
     t)))

(cort-deftest leaner-ts-features/module-cache-shared-across-buffers
  '((:equal
     (let ((dir (make-temp-file "leaner-ts-module-cache-" t))
           (scans 0)
           (leaner-ts--module-cache (make-hash-table :test #'equal)))
       (unwind-protect
           (let ((project-list-file (expand-file-name "projects.eld" dir)))
             (write-region "" nil (expand-file-name "lakefile.toml" dir))
             (write-region "" nil (expand-file-name "Foo.lean" dir))
             (cl-letf (((symbol-function 'process-file)
                        (lambda (&rest _)
                          (setq scans (1+ scans))
                          (insert "LEAN_PATH=" (expand-file-name ".lake/build/lib/lean" dir) "\n")
                          0)))
               (cl-flet ((modules (&optional refresh)
                           (with-temp-buffer
                             (setq default-directory (file-name-as-directory dir))
                             (add-hook 'project-find-functions #'leaner-ts--project-find nil t)
                             (mapcar (lambda (module)
                                       (cons (car module) (file-relative-name (cdr module) dir)))
                                     (leaner-ts--modules refresh)))))
                 (let ((first (modules)))
                   (write-region "" nil (expand-file-name "Bar.lean" dir))
                   (let* ((second (modules))
                          (cached-scans scans))
                     (list first second cached-scans (modules t) (modules) scans))))))
         (delete-directory dir t)))
     '((("Foo" . "Foo.lean")) (("Foo" . "Foo.lean")) 1
       (("Bar" . "Bar.lean") ("Foo" . "Foo.lean"))
       (("Bar" . "Bar.lean") ("Foo" . "Foo.lean")) 2))))

(defun leaner-ts-test--index (files environment)
  "Index a project of empty FILES, using ENVIRONMENT as Lake's output.
Replace each %s in ENVIRONMENT with the project directory."
  (let ((dir (file-name-as-directory (make-temp-file "leaner-ts-index-" t)))
        (leaner-ts--module-cache (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (dolist (file files)
            (let ((path (expand-file-name file dir)))
              (make-directory (file-name-directory path) t)
              (write-region "" nil path nil 'silent)))
          (cl-letf (((symbol-function 'process-file)
                     (lambda (&rest _)
                       (insert (string-replace "%s" (directory-file-name dir) environment))
                       0)))
            (mapcar (lambda (module) (cons (car module) (file-relative-name (cdr module) dir)))
                    (leaner-ts--modules nil dir))))
      (delete-directory dir t))))

(cort-deftest leaner-ts-features/module-index-empty-path-components
  '((:equal
     (mapcar (lambda (path)
               (leaner-ts-test--index '("Foo.lean" ".lake/build/lib/lean/Foo.olean"
                                        ".lake/build/lib/lean/Built.olean")
                                      (concat "LEAN_PATH=" path "\n")))
             '("L" ":.lake/build/lib/lean" ".lake/build/lib/lean::/missing"
               ".lake/build/lib/lean:" ""))
     '((("Foo" . "Foo.lean"))
       (("Built" . "Built.lean") ("Foo" . "Foo.lean"))
       (("Built" . "Built.lean") ("Foo" . "Foo.lean"))
       (("Built" . "Built.lean") ("Foo" . "Foo.lean"))
       (("Foo" . "Foo.lean"))))))

(cort-deftest leaner-ts-features/module-index-source-directories
  '((:equal
     (leaner-ts-test--index
      '("src/Foo.lean" "src/Foo/New.lean" "Foo.lean" "scripts/Tool.lean"
        "app/App.lean" ".lake/build/lib/lean/Foo.olean"
        ".lake/packages/dep/lib/Dep/One.lean"
        ".lake/packages/dep/.lake/build/lib/lean/Dep/One.olean"
        "toolchain/lib/lean/Init.olean")
      (concat "LEAN_PATH=%s/.lake/packages/dep/.lake/build/lib/lean:%s/.lake/build/lib/lean:%s/toolchain/lib/lean\n"
              "LEAN_SRC_PATH=%s/.lake/packages/dep/lib:%s/src:%s/src/../app\n"))
     '(("App" . "app/App.lean")
       ("Dep.One" . ".lake/packages/dep/lib/Dep/One.lean")
       ("Foo" . "src/Foo.lean")
       ("Foo.New" . "src/Foo/New.lean")
       ("Init" . "toolchain/src/lean/Init.lean")
       ("scripts.Tool" . "scripts/Tool.lean")))))

(cort-deftest leaner-ts-features/module-annotations
  '((:equal
     (let* ((modules (append (cl-loop for i below 100
                                      collect (cons (format "M%d" i) (format "/M%d.lean" i)))
                             '(("M0" . "/shadowed.lean"))))
            (annotate (completion-metadata-get
                       (completion-metadata "" (leaner-ts--module-table modules) nil)
                       'annotation-function)))
       (list (cl-loop for i below 100
                      always (equal (funcall annotate (format "M%d" i)) (format "  /M%d.lean" i)))
             (funcall annotate "M0")
             (funcall annotate "Missing")))
     '(t "  /M0.lean" "  "))))

;;; leaner-ts-features-tests.el ends here
