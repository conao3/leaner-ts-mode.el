;;; leaner-ts-mode-tests.el --- Test definitions for leaner-ts-mode  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/leaner-ts-mode.el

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

;; Test definitions for `leaner-ts-mode'.


;;; Code:

(require 'cort)
(require 'leaner-ts-mode)

(when-let* ((directory (getenv "LEANER_TS_GRAMMAR_DIR")))
  (add-to-list 'treesit-extra-load-path directory))

(unless (treesit-language-available-p 'leanflat)
  (error "Install the Lean grammar before running the editing tests"))

(defmacro leaner-ts-test--buffer (text &rest body)
  "Insert TEXT, activate the mode, and evaluate BODY in a temporary buffer."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (leaner-ts-mode)
     ,@body))

(defun leaner-ts-test--indent (text)
  "Return TEXT after indenting it as Lean."
  (leaner-ts-test--buffer text
    (indent-region (point-min) (point-max))
    (buffer-string)))

(cort-deftest leaner-ts-mode/editing
  '((:eq (leaner-ts-test--buffer "def value := 10\n" major-mode) 'leaner-ts-mode)
    (:eq (leaner-ts-test--buffer "" (leaner-ts-mode) (length (treesit-parser-list))) 1)
    (:equal (leaner-ts-test--buffer "def value := 10\n"
              (goto-char (point-min)) (comment-region (point-min) (point-max))
              (buffer-string))
            "-- def value := 10\n")
    (:eq (leaner-ts-test--buffer "/- outer /- nested -/ text -/\ndef value := 10\n"
           (nth 4 (syntax-ppss 20))) 2)
    (:eq (leaner-ts-test--buffer "def quote : Char := '\"'\ndef value := 10\n"
           (nth 3 (syntax-ppss (1- (point-max))))) nil)))

(defun leaner-ts-test--symbol (text)
  "Return the symbol at the end of TEXT in Lean mode."
  (leaner-ts-test--buffer text
    (goto-char (point-max)) (thing-at-point 'symbol t)))

(cort-deftest leaner-ts-mode/symbol-syntax
  '((:eq (leaner-ts-test--symbol "def value : Nat :=") nil)
    (:eq (leaner-ts-test--symbol "#eval a &&") nil)
    (:eq (leaner-ts-test--symbol "#eval a <|>") nil)
    (:equal (leaner-ts-test--symbol "#eval a+foo_bar'") "foo_bar'")))

(defun leaner-ts-test--complete (text)
  "Return TEXT after completing at its end in Lean mode."
  (leaner-ts-test--buffer text
    (goto-char (point-max)) (completion-at-point) (buffer-string)))

(cort-deftest leaner-ts-mode/keyword-completion
  '((:equal (leaner-ts-test--complete "exam") "example")
    (:equal (leaner-ts-test--complete "namespace A\n\ntheor") "namespace A\n\ntheorem")
    (:equal (leaner-ts-test--complete "@[simp] private theor") "@[simp] private theorem")
    (:equal (leaner-ts-test--complete "nonc") "noncomputable")
    (:equal (leaner-ts-test--complete "#ev") "#eval")
    (:equal (leaner-ts-test--complete "deri") "deriving")
    (:equal (leaner-ts-test--complete "scoped nota") "scoped notation")
    (:eq (leaner-ts-test--buffer "#check exam"
           (goto-char (point-max)) (leaner-ts-keyword-completion-at-point))
         nil)
    (:equal (leaner-ts-test--complete "def x := exam") "def x := exam")
    (:equal (leaner-ts-test--complete "example : True := by\n  exam")
            "example : True := by\n  exam")
    (:equal (leaner-ts-test--complete "/-\nexam") "/-\nexam")
    (:eq (leaner-ts-test--buffer ""
           (add-hook 'completion-at-point-functions #'ignore nil t)
           (car completion-at-point-functions))
         'leaner-ts-keyword-completion-at-point)
    (:equal (leaner-ts-test--buffer "examplea"
              (add-hook 'completion-at-point-functions
                        (lambda () (list (line-beginning-position) (point) '("exampleab")))
                        nil t)
              (goto-char (point-max)) (completion-at-point) (buffer-string))
            "examplea")))

(cort-deftest leaner-ts-mode/indentation
  '((:equal (leaner-ts-test--indent "structure Pair where\nfirst : Nat\nsecond : Nat\n")
            "structure Pair where\n  first : Nat\n  second : Nat\n")
    (:equal (leaner-ts-test--indent "example : True := by\ntrivial\n")
            "example : True := by\n  trivial\n")
    (:equal (leaner-ts-test--indent "def main : IO Unit := do\nIO.println 42\nIO.println 43\n")
            "def main : IO Unit := do\n  IO.println 42\n  IO.println 43\n")
    (:equal (leaner-ts-test--indent "example : True := by -- explanation\ntrivial\n")
            "example : True := by -- explanation\n  trivial\n")
    (:equal (leaner-ts-test--indent "example : True := by -- 日本語 𝔸\ntrivial\n")
            "example : True := by -- 日本語 𝔸\n  trivial\n")
    (:equal (leaner-ts-test--indent "def text := \"日本語 by\"\ndef next := 1\n")
            "def text := \"日本語 by\"\ndef next := 1\n")
    (:equal (leaner-ts-test--indent "def text := \"by\"\ndef next := 1\n")
            "def text := \"by\"\ndef next := 1\n")
    (:equal (leaner-ts-test--indent "example : True ∧ True := by\nconstructor\n· trivial\n· trivial\n")
            "example : True ∧ True := by\n  constructor\n  · trivial\n  · trivial\n")
    (:equal (leaner-ts-test--indent "example : True := by\n  have h : True := by\n    trivial\n  exact h\n")
            "example : True := by\n  have h : True := by\n    trivial\n  exact h\n")
    (:equal (leaner-ts-test--indent "def pick (n : Nat) : Nat :=\nmatch n with\n| 0 =>\n1\n| k =>\nk\n")
            "def pick (n : Nat) : Nat :=\n  match n with\n  | 0 =>\n    1\n  | k =>\n    k\n")
    (:equal (leaner-ts-test--indent "def point := {\nx := 1\ny := 2\n}\n")
            "def point := {\n  x := 1\n  y := 2\n}\n")
    (:equal (leaner-ts-test--indent "example :\nTrue :=\nTrue.intro\n")
            "example :\n    True :=\n  True.intro\n")
    (:equal (leaner-ts-test--indent "example : True := by\n  · have h : True := by\ntrivial\n")
            "example : True := by\n  · have h : True := by\n      trivial\n")
    (:equal (leaner-ts-test--buffer "structure Data where\nx : Nat\n"
              (setq-local leaner-ts-indent-offset 4)
              (indent-region (point-min) (point-max)) (buffer-string))
            "structure Data where\n    x : Nat\n")
    (:equal (leaner-ts-test--indent "example : True := by\n  trivial\n\n#check True\n")
            "example : True := by\n  trivial\n\n#check True\n")))

(defun leaner-ts-test--type (text)
  "Return the result of typing TEXT in Lean mode.
Omit the indentation of TEXT, so that the mode supplies it."
  (leaner-ts-test--buffer ""
    (let ((electric-indent-mode nil))
      (electric-indent-mode 1)
      (dolist (char (string-to-list (replace-regexp-in-string "\n +" "\n" text)))
        (let ((last-command-event char))
          (call-interactively (if (eq char ?\n) #'newline #'self-insert-command)))))
    (buffer-string)))

(defmacro leaner-ts-test--typed (&rest texts)
  "Return cort cases that type each of TEXTS and expect the same text."
  `',(mapcar (lambda (text) `(:equal (leaner-ts-test--type ,text) ,text)) texts))

(cort-deftest leaner-ts-mode/clause-indentation
  (leaner-ts-test--typed
   "def f (a : Nat) : Nat :=\n  if a = 0 then\n    1\n  else if a = 1 then\n    2\n  else\n    3"
   "def f (a b : Nat) : Nat :=\n  if a = 0 then\n    if b = 0 then\n      1\n    else\n      2\n  else\n    3"
   "def f (a : Nat) : Nat :=\n  if a = 0\n  then 1\n  else 2"
   "def d : Request → String\n  | .deposit n => \"d\"\n  | .inspect => \"i\""
   "def d (r : Option Nat) : Nat :=\n  match r with\n  | some n =>\n    n + 1\n  | none =>\n    0"
   "theorem t (h : p ∨ q) : q ∨ p := by\n  cases h with\n  | inl hp =>\n    exact Or.inr hp\n  | inr hq =>\n    exact Or.inl hq"
   "def m : IO Unit := do\n  try\n    IO.println 1\n  catch e =>\n    IO.println e\n  finally\n    IO.println 2"
   "def m : IO Unit := do\n  let some x := e\n    | return"
   "def f (n : Nat) : Nat :=\n  g n\nwhere\n  g : Nat → Nat\n    | 0 => 0\n    | n + 1 => n"
   "def f (n : Nat) : Nat :=\n  match n with\n  | 0 => 0\n  | n + 1 => f n\ntermination_by n"))

(cort-deftest leaner-ts-mode/layout-indentation
  '((:equal (leaner-ts-test--indent "def f (a : Nat) : Nat :=\nif a = 0 then\n1\nelse\n2\n")
            "def f (a : Nat) : Nat :=\n  if a = 0 then\n    1\n  else\n    2\n")
    (:equal (leaner-ts-test--indent "def f (a : Nat) : Nat :=\n  if a = 0 then\n    1\n    else\n    2\n")
            "def f (a : Nat) : Nat :=\n  if a = 0 then\n    1\n  else\n    2\n")
    (:equal (leaner-ts-test--indent "theorem t\n(h : p)\n(k : q) :\np := by\nexact h\n")
            "theorem t\n    (h : p)\n    (k : q) :\n    p := by\n  exact h\n")
    (:equal (leaner-ts-test--indent "example : p := by\n  simp [a,\n    b]\nexact h\n")
            "example : p := by\n  simp [a,\n    b]\n  exact h\n")
    (:equal (leaner-ts-test--indent "def m := run (do\nif a then\nf\ng)\n")
            "def m := run (do\n  if a then\n    f\n    g)\n")
    (:equal (leaner-ts-test--indent "example : p := by\n  · cases h with\n    | a => simp\n    | b => simp\n")
            "example : p := by\n  · cases h with\n    | a => simp\n    | b => simp\n")
    (:equal (leaner-ts-test--indent "example : p := by\n  match h with\n    | a => simp\n    | b => simp\n")
            "example : p := by\n  match h with\n    | a => simp\n    | b => simp\n")
    (:equal (leaner-ts-test--indent "def f (x : A) : A :=\n  x\n  |>.g\n")
            "def f (x : A) : A :=\n  x\n  |>.g\n")
    (:equal (leaner-ts-test--type "def f : Nat :=\n  elsewhere") "def f : Nat :=\n  elsewhere")))

(cort-deftest leaner-ts-mode/declarations
  '((:equal
     (leaner-ts-test--buffer
         "namespace Outer\nsection Vars\nvariable (n : Nat)\n/-- A definition. -/\n@[simp] private def twice (n : Nat) := n + n\nend Vars\nnamespace Inner\ntheorem ok : True := by\n  trivial\nend Inner\nend Outer\n"
       (mapcar #'car (funcall imenu-create-index-function)))
     '("Outer.twice" "Outer.Inner.ok"))
    (:equal
     (leaner-ts-test--buffer
         "/-\ndef fake := 1\n-/\ndef text := \"theorem fake : True := by trivial\"\n-- def hidden := 3\ndef real := 2\n"
       (mapcar #'car (leaner-ts--imenu)))
     '("text" "real"))
    (:equal
     (leaner-ts-test--buffer "@[simp, inline] def twice := 2\n"
       (mapcar #'car (leaner-ts--imenu)))
     '("twice"))
    (:equal
     (leaner-ts-test--buffer "def first := 1\n"
       (leaner-ts--imenu)
       (goto-char (point-max)) (insert "def second := 2\n")
       (mapcar #'car (leaner-ts--imenu)))
     '("first" "second"))
    (:equal
     (leaner-ts-test--buffer "/-- Documentation. -/\n@[simp]\nprivate def first := 1\n\ndef second := 2\n"
       (goto-char (point-max))
       (beginning-of-defun) (beginning-of-defun)
       (list (point) (funcall add-log-current-defun-function)))
     '(1 "first"))
    (:equal
     (leaner-ts-test--buffer "def first := 1\n#check first\ndef second := 2\n"
       (goto-char (point-min)) (end-of-defun)
       (buffer-substring-no-properties (point-min) (point)))
     "def first := 1\n")
    (:equal
     (leaner-ts-test--buffer "namespace Scope\ndef first := 1\nend Scope\n"
       (goto-char (point-min)) (outline-next-heading)
       (list (line-number-at-pos) (funcall outline-level)))
     '(2 2))
    (:equal
     (leaner-ts-test--buffer "namespace Scope\ndef first := 1\ndef second := 2\nend Scope\n"
       (goto-char (point-max))
       (list (progn (leaner-ts--outline-search nil nil t) (line-number-at-pos))
             (progn (leaner-ts--outline-search nil nil t) (line-number-at-pos))))
     '(3 2))))

(cort-deftest leaner-ts-mode/font-lock
  '((:eq
     (leaner-ts-test--buffer "def answer := 42\n"
       (font-lock-ensure) (get-text-property 5 'face))
     font-lock-function-name-face)
    (:eq
     (leaner-ts-test--buffer "structure Data where\n  n : Nat\n"
       (font-lock-ensure) (get-text-property 11 'face))
     font-lock-type-face)
    (:eq
     (leaner-ts-test--buffer "example : True := by sorry\n"
       (font-lock-ensure) (goto-char (point-min)) (search-forward "sorry")
       (get-text-property (- (point) 5) 'face))
     font-lock-warning-face)
    (:eq
     (leaner-ts-test--buffer "/-- Read me. -/\ndef name := \"Lean\"\n"
       (font-lock-ensure) (get-text-property 6 'face))
     font-lock-doc-face)
    (:eq
     (leaner-ts-test--buffer "-- theorem fake := sorry\n"
       (font-lock-ensure) (get-text-property 12 'face))
     font-lock-comment-face)))

(cort-deftest leaner-ts-mode/newline
  '((:equal
     (leaner-ts-test--buffer "example : True := by"
       (goto-char (point-max)) (newline-and-indent) (buffer-string))
     "example : True := by\n  ")
    (:equal
     (leaner-ts-test--buffer "def total : List Nat → Nat\n\nend Outer\n"
       (goto-char (point-min)) (end-of-line) (newline-and-indent) (buffer-string))
     "def total : List Nat → Nat\n  \n\nend Outer\n")
    (:equal
     (leaner-ts-test--buffer "def n : Nat := 1"
       (goto-char (point-max)) (newline-and-indent) (current-column))
     0)
    (:equal
     (leaner-ts-test--buffer "structure Box where\n  value : Nat"
       (goto-char (point-max)) (newline-and-indent) (buffer-string))
     "structure Box where\n  value : Nat\n  ")
    (:equal
     (leaner-ts-test--buffer "example : True := by\n\nend Outer\n"
       (goto-char (point-min)) (end-of-line) (newline-and-indent) (buffer-string))
     "example : True := by\n  \n\nend Outer\n")
    (:equal
     (leaner-ts-test--buffer "example : True := by\n  skip\n\nexample : True := by\n  trivial\n"
       (goto-char (point-min)) (forward-line 1) (end-of-line) (newline-and-indent) (buffer-string))
     "example : True := by\n  skip\n  \n\nexample : True := by\n  trivial\n")
    (:equal
     (leaner-ts-test--buffer ""
       (indent-for-tab-command) (buffer-string))
     "")
    (:equal
     (leaner-ts-test--buffer "def name := \"by\""
       (goto-char (point-max)) (newline-and-indent) (buffer-string))
     "def name := \"by\"\n")))

(cort-deftest leaner-ts-mode/layout-regressions
  '((:equal
     (leaner-ts-test--indent "example : 1 = 1 := calc\n1 = 1 := by\nrfl\n")
     "example : 1 = 1 := calc\n  1 = 1 := by\n    rfl\n")
    (:equal
     (leaner-ts-test--indent "example : True := by\n  /- outer\n\n /- nested -/ outer -/\ntrivial\n")
     "example : True := by\n  /- outer\n\n /- nested -/ outer -/\n  trivial\n")
    (:equal
     (leaner-ts-test--indent "example : True := by\n  have h :\nTrue := by\n        trivial\n  exact h\n")
     "example : True := by\n  have h :\n      True := by\n        trivial\n  exact h\n")
    (:equal
     (leaner-ts-test--buffer
         "def text := \"line one\nexample : True := by\nline three\"\n/-- Read me. /- nested -/ doc -/\ndef ἀριθμός := 42\n"
       (font-lock-ensure)
       (goto-char (point-min))
       (search-forward "example")
       (let ((string-face (get-text-property (1- (point)) 'face)))
         (search-forward "Read me")
         (let ((doc-face (get-text-property (1- (point)) 'face)))
           (search-forward "ἀριθμός")
           (list string-face doc-face
                 (get-text-property (1- (point)) 'face)
                 (mapcar #'car (leaner-ts--imenu))))))
     '(font-lock-string-face font-lock-doc-face font-lock-function-name-face ("text" "ἀριθμός")))))

(cort-deftest leaner-ts-mode/lexical-navigation
  '((:equal
     (leaner-ts-test--buffer
         "namespace Outer\ndef _root_.ἀριθμός := 0\ninstance Inhabited Nat where\n  default := 0\ninstance named (n : Nat) : Inhabited Nat where\n  default := n\nend Outer\n"
       (mapcar #'car (leaner-ts--imenu)))
     '("ἀριθμός" "Outer.named"))
    (:equal
     (leaner-ts-test--buffer
         "namespace Scope\ndef first := 1\n/-- Second. -/\ndef second :=\n  2\ndef third := 3\nend Scope\n"
       (let ((start (progn (goto-char (point-min)) (forward-line 2) (point)))
             (end (progn (goto-char (point-min)) (forward-line 5) (point))))
         (narrow-to-region start end)
         (goto-char (point-min))
         (list (mapcar #'car (leaner-ts--imenu))
               (funcall add-log-current-defun-function)
               (leaner-ts-beginning-of-defun)
               (leaner-ts-end-of-defun)
               (buffer-substring-no-properties (point-min) (point))
               (leaner-ts--outline-search nil nil nil))))
     '(("Scope.second") "Scope.second" nil t "/-- Second. -/\ndef second :=\n  2" nil))
    (:equal
     (leaner-ts-test--buffer "namespace Scope\n  def item := 1\nend Scope\n"
       (goto-char (point-min))
       (forward-line 1)
       (let ((before (leaner-ts--outline-level)))
         (setq-local leaner-ts-indent-offset 4)
         (list before (leaner-ts--outline-level))))
     '(3 2))))

(defun leaner-ts-test--names (text)
  "Return the qualified declaration names of the Lean source TEXT."
  (leaner-ts-test--buffer text (mapcar #'car (leaner-ts--imenu))))

(cort-deftest leaner-ts-mode/scope-components
  '((:equal (leaner-ts-test--names
             "namespace A.B\ndef x := 1\nend B\ndef y := 1\nend A\ndef z := 1\n")
            '("A.B.x" "A.y" "z"))
    (:equal (leaner-ts-test--names
             "namespace A\nnamespace B\nsection\ndef x := 1\nend\nend A.B\ndef y := 1\n")
            '("A.B.x" "y"))
    (:equal (leaner-ts-test--names
             "namespace A\nsection B.C\nend C\nend B\ndef x := 1\nend A\ndef y := 1\n")
            '("A.x" "y"))
    (:equal (leaner-ts-test--names
             "namespace «A.B».C\ndef x := 1\nend C\ndef y := 1\nend «A.B»\ndef z := 1\n")
            '("«A.B».C.x" "«A.B».y" "z"))
    (:equal (leaner-ts-test--names
             "namespace A\nnamespace B\nend\nfoo.bar 1\ndef x := 1\n")
            '("A.x"))
    (:equal (leaner-ts-test--buffer "namespace A.B\ndef x := 1\nend A.B\n"
              (goto-char (point-min)) (forward-line 1) (leaner-ts--outline-level))
            2)))

(cort-deftest leaner-ts-mode/declaration-names
  '((:equal (leaner-ts-test--names
             "class inductive One : Prop where\n  | mk\nclass abbrev Two := Inhabited Nat\nclass Three where\n")
            '("One" "Two" "Three"))
    (:equal (leaner-ts-test--names
             "instance (priority := low) one : Inhabited Nat := ⟨1⟩\ninstance (priority := (100)) Inhabited Nat := ⟨1⟩\ninstance two.{u} (a : Type u) : Inhabited (List a) := ⟨[]⟩\ninstance (n : Nat) : Inhabited Nat := ⟨n⟩\n")
            '("one" "two"))
    (:equal (leaner-ts-test--names
             "initialize registerTraceClass `foo\ninitialize counter : IO.Ref Nat ← IO.mkRef 0\nbuiltin_initialize registerTraceClass `bar\n")
            '("counter"))))

(cort-deftest leaner-ts-mode/declaration-prefixes
  '((:equal (leaner-ts-test--names
             "/-- One. -/ def one := 1\n/-- Two.\n-/ @[simp] theorem two : True := trivial\n@[aesop safe [constructors, cases]] inductive Three\n@[simp,\n  inline] def four := 4\nfoo[0] def five := 5\n")
            '("one" "two" "Three" "four"))
    (:equal (leaner-ts-test--names
             (mapconcat (lambda (modifier) (format "%s def %s_def := 1\n" modifier modifier))
                        '("private" "public" "protected" "noncomputable" "partial"
                          "unsafe" "nonrec" "local" "scoped" "meta")
                        ""))
            '("private_def" "public_def" "protected_def" "noncomputable_def" "partial_def"
              "unsafe_def" "nonrec_def" "local_def" "scoped_def" "meta_def"))
    (:equal
     (leaner-ts-test--buffer
         "def first := 1\n\n/-- Second. -/\n@[to_additive (attr := simp)]\n@[aesop safe [cases]]\ntheorem second : True := trivial\n"
       (goto-char (point-max)) (beginning-of-defun)
       (list (line-number-at-pos)
             (progn (goto-char (point-min)) (end-of-defun) (point))))
     '(3 16))))

(defun leaner-ts-test--lake-project ()
  "Check project discovery and compilation within nested Lake projects."
  (let ((root (make-temp-file "leaner-ts-project-" t)))
    (unwind-protect
        (let ((child (expand-file-name "src/exercise/" root)))
          (make-directory (expand-file-name "Library/" child) t)
          (with-temp-file (expand-file-name "lean-toolchain" root)
            (insert "leanprover/lean4:v4.35.0\n"))
          (with-temp-file (expand-file-name "lakefile.toml" child)
            (insert "name = \"exercise\"\n"))
          (make-directory (expand-file-name "Library/lakefile.lean" child))
          (with-temp-buffer
            (setq default-directory (expand-file-name "Library/" child))
            (leaner-ts-mode)
            (list (equal (project-root (project-current)) child)
                  (equal compile-command (concat "lake -d " (shell-quote-argument child) " build"))
                  (equal (project-root (leaner-ts--project-find root))
                         (file-name-as-directory root)))))
      (delete-directory root t))))

(cort-deftest leaner-ts-mode/project
  '((:equal (leaner-ts-test--lake-project) '(t t t))))

(cort-deftest leaner-ts-mode/keymap
  '((:eq (lookup-key leaner-ts-mode-map (kbd "C-c C-v")) #'leaner-ts-infoview)
    (:eq (lookup-key leaner-ts-mode-map (kbd "C-c C-g")) nil)))

;;; leaner-ts-mode-tests.el ends here
