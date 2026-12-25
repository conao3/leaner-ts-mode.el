;;; leaner-ts-infoview.el --- Lean editing facilities  -*- lexical-binding: t; -*-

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
(require 'button)
(require 'diff-mode)
(require 'eldoc)
(require 'imenu)
(require 'outline)
(require 'posframe)
(require 'seq)
(require 'xml)
(require 'leaner-ts-mode)
(require 'leaner-ts-lsp)

(defcustom leaner-ts-infoview-delay 0.3
  "Idle seconds before refreshing the Lean infoview."
  :type 'number
  :group 'leaner-ts)

(defcustom leaner-ts-infoview-start-function #'leaner-ts-eglot-ensure
  "Command starting the Lean server when the infoview finds no connection."
  :type '(choice (function-item leaner-ts-eglot-ensure)
                 (function-item leaner-ts-lsp-mode-ensure)
                 (function-item leaner-ts-vowls-ensure)
                 function)
  :group 'leaner-ts)

(defcustom leaner-ts-infoview-goal-first nil
  "Non-nil means display each goal before its assumptions."
  :type 'boolean
  :group 'leaner-ts)

(defcustom leaner-ts-infoview-hide-type-assumptions nil
  "Non-nil means hide assumptions that are types."
  :type 'boolean
  :group 'leaner-ts)

(defcustom leaner-ts-infoview-hide-instance-assumptions nil
  "Non-nil means hide type class instance assumptions."
  :type 'boolean
  :group 'leaner-ts)

(defcustom leaner-ts-infoview-hide-inaccessible-assumptions nil
  "Non-nil means hide assumptions whose names are inaccessible."
  :type 'boolean
  :group 'leaner-ts)

(defcustom leaner-ts-infoview-hide-let-values nil
  "Non-nil means hide the values of `let' assumptions."
  :type 'boolean
  :group 'leaner-ts)

(defcustom leaner-ts-infoview-hide-goal-names nil
  "Non-nil means hide the case names of goals."
  :type 'boolean
  :group 'leaner-ts)

(defcustom leaner-ts-infoview-display-action
  '((display-buffer-reuse-window display-buffer-in-direction)
    (direction . right)
    (window-width . 0.4))
  "Action used to display a new infoview; `display-buffer-alist' overrides it."
  :type 'sexp
  :group 'leaner-ts)

(defcustom leaner-ts-infoview-folded-sections '("All messages")
  "Sections of a new infoview whose bodies start hidden."
  :type '(repeat string)
  :group 'leaner-ts)

(defcustom leaner-ts-infoview-show-all-messages t
  "Non-nil means list every message of the file below the cursor's messages."
  :type 'boolean
  :group 'leaner-ts)

(defcustom leaner-ts-infoview-hover t
  "Non-nil means show a popup for the term under the mouse in the infoview.
The popup shows the term, its type and its documentation.  Terms in the
popup show their own popups, and clicking a term visits its definition.
The popup needs a frame where `posframe-workable-p' is non-nil."
  :type 'boolean
  :group 'leaner-ts)

(defcustom leaner-ts-infoview-hover-delay 0.3
  "Seconds the mouse rests on a term before its popup appears."
  :type 'number
  :group 'leaner-ts)

(defface leaner-ts-infoview-hover '((t :inherit default))
  "Face whose background colors the hover popup of the Lean infoview."
  :group 'leaner-ts)

(defface leaner-ts-infoview-hover-border '((t :inherit shadow))
  "Face whose foreground colors the border of the hover popup."
  :group 'leaner-ts)

(defconst leaner-ts-infoview--display-options
  '(leaner-ts-infoview-goal-first
    leaner-ts-infoview-hide-type-assumptions
    leaner-ts-infoview-hide-instance-assumptions
    leaner-ts-infoview-hide-inaccessible-assumptions
    leaner-ts-infoview-hide-let-values
    leaner-ts-infoview-hide-goal-names
    leaner-ts-infoview-show-all-messages)
  "Options that `leaner-ts-infoview-toggle-option' toggles per infoview.")

(defvar leaner-ts-infoview-widget-functions
  '(("Lean.Meta.Hint.textInsertionWidget" . leaner-ts--widget-text-insertion)
    ("Lean.Meta.Hint.tryThisDiffWidget" . leaner-ts--widget-suggestion)
    ("Lean.Meta.Tactic.TryThis.tryThisWidget" . leaner-ts--widget-suggestions))
  "Alist from Lean widget module names to Emacs renderers.
Each renderer is called with the widget props and its alternative text,
inserts the widget at point, and returns non-nil.  Other widgets are
displayed by their alternative text.")

(defvar-local leaner-ts--info-source nil
  "Marker identifying the source location for this infoview.")
(defvar-local leaner-ts--info-pinned nil
  "Non-nil when the infoview follows a fixed source marker.")
(defvar-local leaner-ts--info-session nil
  "RPC session owning the currently displayed references.")
(defvar-local leaner-ts--info-pending nil
  "RPC session currently preparing an updated display.")
(defvar-local leaner-ts--info-position nil
  "LSP position associated with the displayed RPC data.")
(defvar-local leaner-ts--info-last-key nil
  "Last requested source, modification tick, point and connection.")
(defvar-local leaner-ts--info-render-key nil
  "Source, modification tick, point and connection of the displayed data.")
(defvar-local leaner-ts--info-serial 0
  "Generation number for rejecting stale asynchronous responses.")
(put 'leaner-ts--info-serial 'permanent-local t)
(defvar-local leaner-ts--info-timer nil
  "Idle timer for this infoview.")
(defvar-local leaner-ts--info-update-timer nil
  "Timer refreshing this infoview after the server reported new results.")
(defvar-local leaner-ts--info-fetch-start nil
  "Time at which the request in flight started, or nil when none is.")
(defvar-local leaner-ts--info-selection nil
  "Goal locations selected in this infoview, as Lean `GoalsLocation' plists.")

(defvar-local leaner-ts--info-selection-position nil
  "Source position for which `leaner-ts--info-selection' was made.")

(defvar-local leaner-ts--info-folded nil
  "Keys of the headings whose bodies this infoview keeps hidden.")

(defvar-local leaner-ts--info-rendered nil
  "Text of the last rendering from the server, before local expansions.")
(defvar-local leaner-ts--info-highlight nil
  "Overlay highlighting the expression at point.")
(defvar leaner-ts--render-info nil
  "Dynamically bound reference for the innermost rendered expression.")

(defvar leaner-ts--render-path nil
  "References of the expressions around the rendered text, innermost first.")

(defvar leaner-ts--render-location nil
  "Goal and part (hypothesis type or target) of the text being rendered.
The value is (MVARID KIND FVARID) with KIND `hypType' or `target'.")

(defvar leaner-ts--render-subexpr nil
  "Subexpression position of the innermost expression being rendered.")

(defvar leaner-ts--render-selection nil
  "Goal locations selected in the infoview being rendered.")

(defvar leaner-ts--widget-methods (make-hash-table :test #'equal)
  "RPC method names of widget modules, keyed by JavaScript hash.")

(defvar leaner-ts--render-headings t
  "Non-nil when rendered goals become outline headings.")

(defvar leaner-ts--render-source nil
  "Name of the source buffer shown in message locations.")

(defvar leaner-ts-infoview-freeze-mode)

(defface leaner-ts-infoview-section '((t :inherit bold))
  "Face for section headings in the Lean infoview."
  :group 'leaner-ts)

(defface leaner-ts-infoview-goal-count '((t :inherit (bold font-lock-function-name-face)))
  "Face for the number of goals in the Lean infoview."
  :group 'leaner-ts)

(defface leaner-ts-infoview-case '((t :inherit (bold font-lock-keyword-face)))
  "Face for the `case' keyword of goal names in the Lean infoview."
  :group 'leaner-ts)

(defface leaner-ts-infoview-hypothesis '((t :inherit (bold font-lock-variable-name-face)))
  "Face for hypothesis names in the Lean infoview."
  :group 'leaner-ts)

(defface leaner-ts-infoview-inaccessible '((t :inherit shadow))
  "Face for inaccessible hypothesis names in the Lean infoview."
  :group 'leaner-ts)

(defface leaner-ts-infoview-turnstile '((t :inherit font-lock-keyword-face))
  "Face for the turnstile before a goal in the Lean infoview."
  :group 'leaner-ts)

(defface leaner-ts-infoview-match '((t :inherit match))
  "Face for text matching a trace search in the Lean infoview."
  :group 'leaner-ts)

(defface leaner-ts-infoview-selected '((t :inherit region))
  "Face for subexpressions selected for widgets in the Lean infoview."
  :group 'leaner-ts)

(defface leaner-ts-infoview-term-highlight '((t :inherit highlight))
  "Face for the expression at point in the Lean infoview."
  :group 'leaner-ts)

(define-button-type 'leaner-ts-term
  'face nil
  'mouse-face nil
  'follow-link t
  'help-echo #'leaner-ts--hover-help-echo
  'action #'leaner-ts--info-definition)

(defun leaner-ts--tagged-text (value)
  "Return the plain text contained in Lean tagged VALUE."
  (cond
   ((stringp value) value)
   ((plist-member value :text) (plist-get value :text))
   ((plist-member value :append)
    (mapconcat #'leaner-ts--tagged-text (plist-get value :append) ""))
   ((plist-member value :tag) (leaner-ts--tagged-text (aref (plist-get value :tag) 1)))
   (t "")))

(defun leaner-ts--insert-text (text)
  "Insert TEXT with an expression button when a reference is available."
  (if (and leaner-ts--render-info (not (string-empty-p text)))
      (let ((location (and leaner-ts--render-location leaner-ts--render-subexpr
                           (append leaner-ts--render-location (list leaner-ts--render-subexpr))))
            (start (point)))
        (insert-text-button text 'type 'leaner-ts-term 'leaner-ts-info leaner-ts--render-info
                            'leaner-ts-path leaner-ts--render-path
                            'leaner-ts-location location)
        (when (and location (seq-some (lambda (selected) (leaner-ts--location-within-p location selected))
                                      leaner-ts--render-selection))
          (add-face-text-property start (point) 'leaner-ts-infoview-selected)))
    (insert text)))

(defun leaner-ts--goals-location (location)
  "Return the Lean `GoalsLocation' for the rendered LOCATION.
LOCATION is (MVARID KIND FVARID SUBEXPR-POS)."
  (pcase-let ((`(,mvar ,kind ,fvar ,pos) location))
    (list :mvarId mvar
          :loc (if (eq kind 'hypType) (list :hypType (vector fvar pos)) (list :target pos)))))

(defun leaner-ts--location-within-p (location selected)
  "Return non-nil when the rendered LOCATION lies inside the SELECTED location."
  (let* ((goals (leaner-ts--goals-location location))
         (loc (plist-get goals :loc))
         (other (plist-get selected :loc))
         (pos (if (plist-member loc :target) (plist-get loc :target)
                (seq-elt (plist-get loc :hypType) 1)))
         (root (cond ((and (plist-member loc :target) (plist-member other :target))
                      (plist-get other :target))
                     ((and (plist-member loc :hypType) (plist-member other :hypType)
                           (equal (seq-elt (plist-get loc :hypType) 0)
                                  (seq-elt (plist-get other :hypType) 0)))
                      (seq-elt (plist-get other :hypType) 1)))))
    (and root (equal (plist-get goals :mvarId) (plist-get selected :mvarId))
         (or (equal root "/") (equal root pos) (string-prefix-p (concat root "/") pos)))))

(defun leaner-ts--insert-tagged (value)
  "Render Lean tagged VALUE, preserving partial-expression references."
  (cond
   ((stringp value) (leaner-ts--insert-text value))
   ((plist-member value :text) (leaner-ts--insert-text (plist-get value :text)))
   ((plist-member value :append)
    (mapc #'leaner-ts--insert-tagged (plist-get value :append)))
   ((plist-member value :tag)
    (let* ((tag (plist-get value :tag))
           (meta (aref tag 0))
           (body (aref tag 1))
           (start (point)))
      (cond
       ((equal meta "highlighted")
        (leaner-ts--insert-tagged body)
        (add-face-text-property start (point) 'leaner-ts-infoview-match))
       ((plist-member meta :expr) (leaner-ts--insert-tagged (plist-get meta :expr)))
       ((plist-member meta :goal)
        (let ((leaner-ts--render-headings nil))
          (unless (bolp) (insert "\n"))
          (leaner-ts--insert-goal (plist-get meta :goal))))
       ((plist-member meta :widget) (leaner-ts--insert-widget (plist-get meta :widget)))
       ((plist-member meta :trace) (leaner-ts--insert-trace (plist-get meta :trace)))
       ((plist-get meta :info)
        (let* ((leaner-ts--render-info (plist-get meta :info))
               (leaner-ts--render-path (cons leaner-ts--render-info leaner-ts--render-path))
               (leaner-ts--render-subexpr (or (plist-get meta :subexprPos) leaner-ts--render-subexpr)))
          (leaner-ts--insert-tagged body)))
       (t (leaner-ts--insert-tagged body)))
      (when-let* ((diff (plist-get meta :diffStatus)))
        (add-face-text-property start (point)
                                (if (member diff '("wasChanged" "wasInserted" "willInsert"))
                                    'diff-added
                                  'diff-removed)
                                t))))))

(defun leaner-ts--insert-heading (level &rest strings)
  "Insert STRINGS as a line that is an outline heading at LEVEL.
With a nil LEVEL, or while rendering a message, insert a plain line."
  (let ((start (point)))
    (apply #'insert strings)
    (when (and level leaner-ts--render-headings)
      (put-text-property start (point) 'leaner-ts-heading level))
    (insert "\n")))

(define-button-type 'leaner-ts-edit
  'follow-link t
  'help-echo "RET: apply this suggestion to the source"
  'action #'leaner-ts--info-apply-edit)

(defun leaner-ts--insert-edit (label range text &optional help)
  "Insert LABEL as a button replacing RANGE of the source with TEXT.
HELP is shown when the mouse is over the button."
  (insert-text-button label 'type 'leaner-ts-edit
                      'leaner-ts-edit (list :range range :text text)
                      'help-echo (or help (format "RET: replace with %s" text))))

(defun leaner-ts--widget-text-insertion (props alt)
  "Insert a `textInsertionWidget' with PROPS and alternative text ALT."
  (let* ((accept (plist-get props :acceptSuggestionProps))
         (label (pcase (plist-get accept :kind)
                  ("text" (plist-get accept :linkText))
                  (_ (let ((text (leaner-ts--tagged-text alt)))
                       (if (string-empty-p text) "[apply]" text))))))
    (leaner-ts--insert-edit label (plist-get props :range) (plist-get props :suggestion)
                            (plist-get accept :hoverText))
    t))

(defun leaner-ts--widget-suggestion (props alt)
  "Insert a single suggestion widget with PROPS and alternative text ALT."
  (let ((text (leaner-ts--tagged-text alt)))
    (leaner-ts--insert-edit (if (string-empty-p text) (plist-get props :suggestion) text)
                            (plist-get props :range) (plist-get props :suggestion))
    t))

(defun leaner-ts--widget-suggestions (props _alt)
  "Insert every suggestion of a legacy Try this widget with PROPS."
  (cl-loop for suggestion across (plist-get props :suggestions) for index from 0
           do (when (> index 0) (insert "\n"))
           (when-let* ((pre (plist-get suggestion :preInfo))) (insert pre))
           (leaner-ts--insert-edit (plist-get suggestion :suggestion) (plist-get props :range)
                                   (plist-get suggestion :suggestion))
           (when-let* ((post (plist-get suggestion :postInfo))) (insert post)))
  t)

(defun leaner-ts--insert-widget (embed)
  "Insert the widget EMBED, falling back to its alternative text."
  (let* ((instance (plist-get embed :wi))
         (renderer (alist-get (plist-get instance :id) leaner-ts-infoview-widget-functions
                              nil nil #'equal)))
    (unless (and renderer (funcall renderer (plist-get instance :props) (plist-get embed :alt)))
      (leaner-ts--insert-tagged (plist-get embed :alt)))))

(defvar leaner-ts-infoview-panel-widget-functions
  '(("ProofWidgets.HtmlDisplayPanel" . leaner-ts--panel-html-display))
  "Alist from Lean panel widget module names to Emacs renderers.
Each renderer is called with the widget instance, the goals and the term
goal, and inserts the widget at point.")

(defface leaner-ts-infoview-code '((t :inherit fixed-pitch))
  "Face for code in widgets of the Lean infoview."
  :group 'leaner-ts)

(defun leaner-ts--html-attribute (attrs name)
  "Return the attribute NAME from the ProofWidgets ATTRS pairs."
  (cadr (seq-find (lambda (pair) (equal (seq-elt pair 0) name)) attrs)))

(defconst leaner-ts--svg-camel-attributes
  '("viewBox" "preserveAspectRatio" "gradientUnits" "gradientTransform" "patternUnits"
    "patternContentUnits" "patternTransform" "markerWidth" "markerHeight" "markerUnits"
    "refX" "refY" "textLength" "lengthAdjust" "pathLength" "stdDeviation" "spreadMethod"
    "clipPathUnits" "maskUnits" "maskContentUnits" "filterUnits" "primitiveUnits")
  "SVG attribute names that keep their camel case.")

(defun leaner-ts--html-attribute-name (name)
  "Return the SVG or HTML attribute for the React property NAME."
  (cond ((equal name "className") "class")
        ((member name leaner-ts--svg-camel-attributes) name)
        (t (let ((case-fold-search nil))
             (replace-regexp-in-string "[A-Z]" (lambda (c) (concat "-" (downcase c))) name t t)))))

(defun leaner-ts--html-attribute-value (value)
  "Return the string form of the attribute VALUE."
  (cond ((stringp value) value)
        ((numberp value) (number-to-string value))
        ((eq value t) "true")
        ((memq value '(nil :json-false)) "false")
        ((and (consp value) (keywordp (car value)))
         (mapconcat (lambda (pair)
                      (format "%s: %s;" (leaner-ts--html-attribute-name
                                         (substring (symbol-name (car pair)) 1))
                              (leaner-ts--html-attribute-value (cadr pair))))
                    (seq-partition value 2) " "))
        (t (format "%s" value))))

(defun leaner-ts--html-xml (html)
  "Return the ProofWidgets HTML tree as an XML string."
  (cond
   ((plist-member html :text) (xml-escape-string (plist-get html :text)))
   ((plist-member html :element)
    (let* ((element (plist-get html :element))
           (tag (seq-elt element 0)))
      (concat "<" tag
              (mapconcat (lambda (pair)
                           (format " %s=\"%s\"" (leaner-ts--html-attribute-name (seq-elt pair 0))
                                   (xml-escape-string
                                    (leaner-ts--html-attribute-value (seq-elt pair 1)))))
                         (seq-elt element 1) "")
              (if (and (string= tag "svg")
                       (not (leaner-ts--html-attribute (seq-elt element 1) "xmlns")))
                  " xmlns=\"http://www.w3.org/2000/svg\"" "")
              ">"
              (mapconcat #'leaner-ts--html-xml (seq-elt element 2) "")
              "</" tag ">")))
   (t "")))

(defun leaner-ts--insert-svg (html)
  "Insert the ProofWidgets SVG element HTML as an image, or a placeholder."
  (if (and (display-images-p) (image-type-available-p 'svg))
      (insert-image (create-image (leaner-ts--html-xml html) 'svg t :ascent 'center) "[SVG]")
    (insert (propertize "[SVG]" 'face 'shadow))))

(defun leaner-ts--html-block (body)
  "Insert BODY on lines of its own, continuing a line that has only a bullet."
  (unless (looking-back "^[ •]*" (line-beginning-position)) (insert "\n"))
  (funcall body)
  (unless (bolp) (insert "\n")))

(defun leaner-ts--insert-html (html)
  "Insert the ProofWidgets HTML tree."
  (cond
   ((plist-member html :text) (insert (plist-get html :text)))
   ((plist-member html :element)
    (let* ((element (plist-get html :element))
           (tag (seq-elt element 0))
           (attrs (seq-elt element 1))
           (children (seq-elt element 2))
           (start (point))
           (inner (lambda () (seq-doseq (child children) (leaner-ts--insert-html child)))))
      (pcase tag
        ("svg" (leaner-ts--insert-svg html))
        ("br" (insert "\n"))
        ("hr" (leaner-ts--html-block (lambda () (insert (make-string 20 ?─)))))
        ("li" (leaner-ts--html-block (lambda () (insert "• ") (funcall inner))))
        ((or "p" "div" "ul" "ol" "pre" "details" "summary" "table" "tr"
             "h1" "h2" "h3" "h4" "h5" "h6" "blockquote")
         (leaner-ts--html-block inner)
         (when (string-match-p "\\`h[1-6]\\'" tag)
           (add-face-text-property start (point) 'bold)))
        ("a"
         (let ((href (leaner-ts--html-attribute attrs "href")))
           (funcall inner)
           (when (stringp href)
             (make-text-button start (point) 'follow-link t 'help-echo href
                               'action (lambda (_) (browse-url href))))))
        (_ (funcall inner)
           (pcase tag
             ((or "b" "strong") (add-face-text-property start (point) 'bold))
             ((or "i" "em") (add-face-text-property start (point) 'italic))
             ("code" (add-face-text-property start (point) 'leaner-ts-infoview-code)))))))
   ((plist-member html :component)
    (let ((component (plist-get html :component)))
      (leaner-ts--insert-component (seq-elt component 2) (seq-elt component 3))))
   (t nil)))

(defun leaner-ts--insert-component (props children)
  "Insert a ProofWidgets component with PROPS and CHILDREN, known by its props."
  (cond
   ((plist-member props :edit) (leaner-ts--insert-edit-link props children))
   ((plist-member props :html) (leaner-ts--insert-html (plist-get props :html)))
   ((plist-member props :fmt) (leaner-ts--insert-tagged (plist-get props :fmt)))
   ((plist-member props :expr)
    (leaner-ts--insert-pending (list :method "ProofWidgets.ppExprTagged"
                                     :params (list :expr (plist-get props :expr)))))
   ((plist-member props :msg)
    (leaner-ts--insert-pending (list :method "Lean.Widget.InteractiveDiagnostics.msgToInteractive"
                                     :params (list :msg (plist-get props :msg) :indent 0))))
   ((plist-member props :filtered)
    (let ((start (point)))
      (leaner-ts--insert-html (plist-get props :summary))
      (add-face-text-property start (point) 'bold))
    (unless (bolp) (insert "\n"))
    (leaner-ts--insert-html (if (eq (plist-get props :initiallyFiltered) t)
                                (plist-get props :filtered)
                              (plist-get props :all))))
   ((plist-member props :contents) (insert (format "%s" (plist-get props :contents))))
   (t (seq-doseq (child children) (leaner-ts--insert-html child)))))

(defun leaner-ts--insert-edit-link (props children)
  "Insert a `MakeEditLink' with PROPS whose label is CHILDREN."
  (let ((start (point)))
    (seq-doseq (child children) (leaner-ts--insert-html child))
    (when (= start (point)) (insert (or (plist-get props :title) "[edit]")))
    (make-text-button start (point) 'follow-link t
                      'leaner-ts-edit-link props
                      'help-echo (or (plist-get props :title) "RET: apply this edit to the source")
                      'action #'leaner-ts--info-apply-edit-link)))

(defun leaner-ts--panel-html-display (widget _goals _term)
  "Insert the HTML of the panel WIDGET."
  (leaner-ts--insert-html (plist-get (plist-get widget :props) :html))
  (unless (bolp) (insert "\n")))

(defun leaner-ts--panel-widget-title (widget)
  "Return the section title of the panel WIDGET."
  (or (plist-get widget :name)
      (car (last (split-string (plist-get widget :id) "\\.")))))

(defun leaner-ts--insert-panel-widget (widget goals term)
  "Insert the panel WIDGET as a section, given the GOALS and TERM at point."
  (leaner-ts--info-section (leaner-ts--panel-widget-title widget))
  (if-let* ((renderer (alist-get (plist-get widget :id) leaner-ts-infoview-panel-widget-functions
                                 nil nil #'equal)))
      (funcall renderer widget goals term)
    (leaner-ts--insert-pending (list :panel widget :goals goals :term term)))
  (unless (bolp) (insert "\n"))
  (insert "\n"))

(defun leaner-ts--insert-pending (spec)
  "Insert a placeholder that `leaner-ts--info-load-pending' fills from SPEC."
  (insert (propertize "Loading..." 'face 'shadow 'leaner-ts-pending spec)))

(defun leaner-ts--hypothesis-names (hyp)
  "Return the names of HYP shown under the current display options."
  (let ((names (append (plist-get hyp :names) nil)))
    (if leaner-ts-infoview-hide-inaccessible-assumptions
        (seq-remove (lambda (name) (string-search "✝" name)) names)
      names)))

(defun leaner-ts--insert-hypothesis (hyp)
  "Insert HYP as a line unless display options hide it."
  (let ((names (leaner-ts--hypothesis-names hyp)))
    (unless (or (null names)
                (and leaner-ts-infoview-hide-type-assumptions (eq (plist-get hyp :isType) t))
                (and leaner-ts-infoview-hide-instance-assumptions (eq (plist-get hyp :isInstance) t)))
      (insert (mapconcat (lambda (name)
                           (propertize name 'face (if (string-search "✝" name)
                                                      'leaner-ts-infoview-inaccessible
                                                    'leaner-ts-infoview-hypothesis)))
                         names " ")
              " : ")
      (let ((leaner-ts--render-location
             (and leaner-ts--render-location
                  (list (car leaner-ts--render-location) 'hypType
                        (seq-elt (plist-get hyp :fvarIds) 0)))))
        (leaner-ts--insert-tagged (plist-get hyp :type)))
      (when-let* ((value (and (not leaner-ts-infoview-hide-let-values) (plist-get hyp :val))))
        (insert " := ") (leaner-ts--insert-tagged value))
      (insert "\n"))))

(defun leaner-ts--insert-goal (goal &optional level)
  "Insert GOAL, with its case name as an outline heading at LEVEL."
  (let ((leaner-ts--render-location (and (plist-get goal :mvarId)
                                         (list (plist-get goal :mvarId) 'target nil)))
        (start (point)))
    (leaner-ts--insert-goal-1 goal level)
    (when (< start (point))
      (put-text-property start (point) 'leaner-ts-goal
                         (list (leaner-ts--tagged-text (plist-get goal :type)))))))

(defun leaner-ts--insert-goal-1 (goal level)
  "Insert GOAL with its case name as an outline heading at LEVEL."
  (when-let* ((name (and (not leaner-ts-infoview-hide-goal-names) (plist-get goal :userName))))
    (leaner-ts--insert-heading level (propertize "case" 'face 'leaner-ts-infoview-case) " " name))
  (let ((target (lambda ()
                  (insert (propertize (string-trim-right (or (plist-get goal :goalPrefix) "⊢ "))
                                      'face 'leaner-ts-infoview-turnstile)
                          " ")
                  (leaner-ts--insert-tagged (plist-get goal :type))
                  (insert "\n"))))
    (when leaner-ts-infoview-goal-first (funcall target))
    (mapc #'leaner-ts--insert-hypothesis (plist-get goal :hyps))
    (unless leaner-ts-infoview-goal-first (funcall target))))

(defun leaner-ts--insert-trace (trace)
  "Insert a TRACE node with strict or lazy children."
  (let ((children (plist-get trace :children))
        (indent (make-string (* 2 (or (plist-get trace :indent) 0)) ?\s))
        start)
    (unless (bolp) (insert "\n"))
    (setq start (point))
    (insert indent (propertize (format "[%s] " (plist-get trace :cls)) 'face 'shadow))
    (leaner-ts--insert-tagged (plist-get trace :msg))
    (put-text-property start (point) 'wrap-prefix (concat indent "    "))
    (cond
     ((and (plist-member children :strict) (not (eq (plist-get trace :collapsed) t)))
      (insert "\n")
      (mapc #'leaner-ts--insert-tagged (plist-get children :strict)))
     ((plist-member children :strict)
      (insert " ")
      (insert-text-button "▶" 'follow-link t
                          'leaner-ts-strict (plist-get children :strict)
                          'help-echo "RET: expand this trace"
                          'action #'leaner-ts--info-expand-trace)
      (insert "\n"))
     ((plist-member children :lazy)
      (insert " ")
      (insert-text-button "▶" 'follow-link t
                          'leaner-ts-lazy (plist-get children :lazy)
                          'help-echo "RET: expand this trace"
                          'action #'leaner-ts--info-expand-trace)
      (insert "\n"))
     (t (insert "\n")))))

(defun leaner-ts--diagnostic-on-line-p (diagnostic line)
  "Return non-nil when DIAGNOSTIC covers LINE, as the Lean server decides."
  (let* ((range (or (plist-get diagnostic :fullRange) (plist-get diagnostic :range)))
         (start (plist-get (plist-get range :start) :line))
         (end (plist-get range :end))
         (stop (if (eql (plist-get end :character) 0)
                   (plist-get end :line)
                 (1+ (plist-get end :line)))))
    (or (and (<= line start) (< start (1+ line)))
        (and (<= start line) (< line stop)))))

(defun leaner-ts--diagnostic-label (diagnostic)
  "Return the severity label of DIAGNOSTIC with its face."
  (pcase (plist-get diagnostic :severity)
    (1 (propertize "Error" 'face 'error))
    (2 (propertize "Warning" 'face 'warning))
    (3 (propertize "Information" 'face 'success))
    (_ "Message")))

(defun leaner-ts--insert-diagnostic (diagnostic level)
  "Insert DIAGNOSTIC under a heading at outline LEVEL with its source location."
  (let* ((start (plist-get (plist-get diagnostic :range) :start))
         (location (format "%s:%d:%d" (or leaner-ts--render-source "line")
                           (1+ (plist-get start :line)) (1+ (plist-get start :character)))))
    (leaner-ts--insert-heading
     level (leaner-ts--diagnostic-label diagnostic) " "
     (with-temp-buffer
       (insert-text-button location 'follow-link t 'leaner-ts-source start
                           'help-echo "RET: go to this message in the source"
                           'action #'leaner-ts--info-visit-source)
       (buffer-string))))
  (leaner-ts--insert-message (plist-get diagnostic :message) (plist-get diagnostic :message))
  (unless (bolp) (insert "\n"))
  (insert "\n"))

(defun leaner-ts--insert-message (message value)
  "Insert VALUE as the body of MESSAGE and record MESSAGE on that text."
  (let ((start (point))
        (leaner-ts--render-headings nil))
    (leaner-ts--insert-tagged value)
    (put-text-property start (point) 'leaner-ts-message message)))

(defun leaner-ts--info-render (goals term diagnostics line &optional widgets)
  "Render GOALS, TERM, WIDGETS and the file's DIAGNOSTICS for the cursor LINE.
The display options of the current infoview apply."
  (let ((leaner-ts--render-source
         (and leaner-ts--info-source (marker-buffer leaner-ts--info-source)
              (buffer-name (marker-buffer leaner-ts--info-source))))
        (leaner-ts--render-selection leaner-ts--info-selection))
    (cl-progv leaner-ts-infoview--display-options
        (mapcar #'symbol-value leaner-ts-infoview--display-options)
      (with-temp-buffer
        (leaner-ts--info-render-1 goals term diagnostics line widgets)))))

(defun leaner-ts--info-section (title)
  "Insert the section heading TITLE."
  (leaner-ts--insert-heading 1 (propertize title 'face 'leaner-ts-infoview-section)))

(defun leaner-ts--info-render-1 (goals term diagnostics line &optional widgets)
  "Insert GOALS, TERM, WIDGETS and DIAGNOSTICS for LINE and return the text."
  (when goals
    (let ((list (plist-get goals :goals)))
      (leaner-ts--info-section "Tactic state")
      (insert (propertize (pcase (length list)
                            (0 "No goals")
                            (1 "1 goal")
                            (n (format "%d goals" n)))
                          'face 'leaner-ts-infoview-goal-count)
              "\n")
      (seq-doseq (goal list)
        (leaner-ts--insert-goal goal 2)
        (insert "\n"))
      (when (seq-empty-p list) (insert "\n"))))
  (when term
    (leaner-ts--info-section "Expected type")
    (leaner-ts--insert-goal term 2)
    (insert "\n"))
  (seq-doseq (widget widgets)
    (leaner-ts--insert-panel-widget widget goals term))
  (let ((here (seq-filter (lambda (diagnostic) (leaner-ts--diagnostic-on-line-p diagnostic line))
                          diagnostics)))
    (when here
      (leaner-ts--info-section (format "Messages (%d)" (length here)))
      (dolist (diagnostic here) (leaner-ts--insert-diagnostic diagnostic 2))))
  (when leaner-ts-infoview-show-all-messages
    (leaner-ts--info-section (format "All messages (%d)" (length diagnostics)))
    (dolist (diagnostic
             (seq-sort-by (lambda (diagnostic)
                            (abs (- line (plist-get (plist-get (plist-get diagnostic :range) :start)
                                                    :line))))
                          #'< (append diagnostics nil)))
      (leaner-ts--insert-diagnostic diagnostic 2)))
  (when (= (point-min) (point-max))
    (insert "No information at this position.\n"))
  (goto-char (point-min))
  (while (re-search-forward "\n\n\n+" nil t) (replace-match "\n\n"))
  (buffer-string))

(defun leaner-ts--info-install (text session position key)
  "Install rendered TEXT with SESSION, POSITION and KEY, retaining view state."
  (save-restriction
    (widen)
    (leaner-ts--info-install-widened text session position key)))

(defun leaner-ts--info-install-widened (text session position key)
  "Install TEXT with SESSION, POSITION and KEY in the widened infoview."
  (let ((inhibit-read-only t)
        (old-point (point))
        (windows (mapcar (lambda (window) (list window (window-start window) (window-point window)))
                         (get-buffer-window-list (current-buffer) nil t))))
    (leaner-ts--rpc-close leaner-ts--info-session)
    (setq leaner-ts--info-session session leaner-ts--info-pending nil
          leaner-ts--info-position position leaner-ts--info-render-key key)
    (if (equal (buffer-substring-no-properties (point-min) (point-max))
               (substring-no-properties text))
        (with-silent-modifications
          (let ((pos 0))
            (while (< pos (length text))
              (let ((next (next-property-change pos text (length text))))
                (set-text-properties (1+ pos) (1+ next) (text-properties-at pos text))
                (setq pos next)))))
      (let ((folded (if (= (point-min) (point-max))
                        leaner-ts-infoview-folded-sections
                      (leaner-ts--info-folded-headings))))
        (setq leaner-ts--info-folded folded)
        (erase-buffer)
        (insert text)
        (leaner-ts--info-fold-headings folded)))
    (goto-char (min old-point (point-max)))
    (dolist (state windows)
      (when (window-live-p (car state))
        (set-window-start (car state) (min (nth 1 state) (point-max)) t)
        (set-window-point (car state) (min (nth 2 state) (point-max)))))))

(defun leaner-ts--info-valid-p (buffer serial source tick)
  "Check BUFFER, SERIAL, SOURCE and TICK against a pending response."
  (and (buffer-live-p buffer) (buffer-live-p source)
       (= tick (buffer-chars-modified-tick source))
       (with-current-buffer buffer (= serial leaner-ts--info-serial))))

(defun leaner-ts--info-fetch-finished (buffer serial)
  "Record in BUFFER that the request numbered SERIAL is no longer in flight."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (= serial leaner-ts--info-serial) (setq leaner-ts--info-fetch-start nil)))))

(defun leaner-ts--info-fetch (buffer source position key &optional keep)
  "Fetch the data for BUFFER at SOURCE's POSITION using request KEY.
With KEEP, leave the displayed view and its session in place when the
new rendering has the same source context and text as the last one."
  (with-current-buffer source
    (add-hook 'kill-buffer-hook #'leaner-ts--info-source-killed nil t))
  (let* ((serial (with-current-buffer buffer
                   (unless (equal position leaner-ts--info-selection-position)
                     (setq leaner-ts--info-selection nil
                           leaner-ts--info-selection-position position))
                   (setq leaner-ts--info-fetch-start (float-time))
                   (cl-incf leaner-ts--info-serial)))
         (tick (buffer-chars-modified-tick source))
         (connection (with-current-buffer source (leaner-ts-lsp-current)))
         (uri (plist-get (plist-get position :textDocument) :uri))
         (valid (lambda ()
                  (or (leaner-ts--info-valid-p buffer serial source tick)
                      (progn (leaner-ts--info-fetch-finished buffer serial) nil)))))
    (cl-labels
        ((failed (session error)
           (leaner-ts--rpc-close session)
           (leaner-ts--info-fetch-finished buffer serial)
           (when (funcall valid)
             (with-current-buffer buffer
               (setq leaner-ts--info-pending nil
                     header-line-format (format "Lean: %s" (plist-get error :message)))
               (when (leaner-ts-lsp-reconnect-error-p error)
                 (setq leaner-ts--info-last-key nil)))))
         (request (session)
           (if (not (funcall valid)) (leaner-ts--rpc-close session)
             (with-current-buffer buffer
               (leaner-ts--rpc-close leaner-ts--info-pending)
               (setq leaner-ts--info-pending session))
             (leaner-ts--rpc-call
              session position "Lean.Widget.getInteractiveGoals" position
              (lambda (goals)
                (if (not (funcall valid)) (leaner-ts--rpc-close session)
                  (leaner-ts--rpc-call
                   session position "Lean.Widget.getInteractiveTermGoal" position
                   (lambda (term)
                     (if (not (funcall valid)) (leaner-ts--rpc-close session)
                       (let ((line (plist-get (plist-get position :position) :line)))
                         (leaner-ts--rpc-call
                          session position "Lean.Widget.getInteractiveDiagnostics"
                          (if (with-current-buffer buffer leaner-ts-infoview-show-all-messages)
                              (make-hash-table)
                            (list :lineRange (list :start line :end (1+ line))))
                          (lambda (diagnostics)
                            (if (not (funcall valid)) (leaner-ts--rpc-close session)
                              (cl-flet
                                  ((show (widgets)
                                     (if (not (funcall valid)) (leaner-ts--rpc-close session)
                                       (with-current-buffer buffer
                                         (setq header-line-format
                                               (format "%s:%d:%d" (buffer-name source) (1+ line)
                                                       (1+ (plist-get (plist-get position :position)
                                                                      :character))))
                                         (let ((text (leaner-ts--info-render
                                                      goals term diagnostics line
                                                      (plist-get widgets :widgets))))
                                           (if (and keep leaner-ts--info-session
                                                    (equal key leaner-ts--info-render-key)
                                                    (equal (substring-no-properties text)
                                                           leaner-ts--info-rendered))
                                               (progn (leaner-ts--rpc-close session)
                                                      (setq leaner-ts--info-pending nil))
                                             (setq leaner-ts--info-rendered (substring-no-properties text))
                                             (leaner-ts--info-install text session position key)
                                             (leaner-ts--info-load-pending))))
                                       (leaner-ts--info-fetch-finished buffer serial))))
                                (leaner-ts--rpc-call
                                 session position "Lean.Widget.getWidgets" (plist-get position :position)
                                 #'show (lambda (_error) (show nil))))))
                          (lambda (error) (failed session error))))))
                   (lambda (error) (failed session error)))))
              (lambda (error) (failed session error))))))
      (with-current-buffer buffer (setq leaner-ts--info-last-key key))
      (leaner-ts--rpc-connect connection uri #'request (lambda (error) (failed nil error))))))

(defun leaner-ts--info-refresh (&optional force keep)
  "Refresh this infoview from its source, or unconditionally with FORCE.
KEEP is passed to `leaner-ts--info-fetch'."
  (unless (and leaner-ts-infoview-freeze-mode (not force))
    (let ((selected (window-buffer (selected-window))))
      (when (and (not leaner-ts--info-pinned)
                 (with-current-buffer selected (derived-mode-p 'leaner-ts-mode)))
        (leaner-ts--info-set-source selected (window-point (selected-window)))))
    (when-let* ((source (and leaner-ts--info-source (marker-buffer leaner-ts--info-source))))
      (let ((buffer (current-buffer))
            (source-point (marker-position leaner-ts--info-source)))
        (unless leaner-ts--info-pinned
          (when-let* ((window (get-buffer-window source t)))
            (setq source-point (window-point window))
            (set-marker leaner-ts--info-source source-point source)))
        (condition-case error
            (with-current-buffer source
              (save-excursion
                (save-restriction
                  (widen)
                  (goto-char source-point)
                  (let* ((connection (leaner-ts-lsp-current))
                         (key (list source (buffer-chars-modified-tick) (point) connection)))
                    (unless (and (not force)
                                 (with-current-buffer buffer (equal key leaner-ts--info-last-key)))
                      (leaner-ts--info-fetch buffer source (leaner-ts-lsp-position) key keep))))))
          (user-error (setq header-line-format (error-message-string error))))))))

(defun leaner-ts--info-idle (buffer)
  "Refresh BUFFER from its idle timer."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (cond
       ((not (and leaner-ts--info-source (marker-buffer leaner-ts--info-source)))
        (setq header-line-format "Lean source buffer closed")
        (leaner-ts--info-cleanup))
       ((get-buffer-window buffer t) (leaner-ts--info-refresh))
       (t (leaner-ts--info-cleanup))))))

(defun leaner-ts--info-revert (&rest _)
  "Refresh the current infoview explicitly."
  (leaner-ts--info-refresh t))

(defun leaner-ts--info-cancel-fetch ()
  "Invalidate in-flight responses and release any unfinished RPC session."
  (cl-incf leaner-ts--info-serial)
  (when (timerp leaner-ts--info-update-timer) (cancel-timer leaner-ts--info-update-timer))
  (leaner-ts--rpc-close leaner-ts--info-pending)
  (setq leaner-ts--info-pending nil leaner-ts--info-update-timer nil
        leaner-ts--info-fetch-start nil leaner-ts--info-last-key nil))

(defun leaner-ts--info-set-source (source position)
  "Follow SOURCE at POSITION, discarding state tied to a different buffer."
  (unless (and leaner-ts--info-source (eq (marker-buffer leaner-ts--info-source) source))
    (leaner-ts--info-cancel-fetch)
    (when (overlayp leaner-ts--info-highlight)
      (delete-overlay leaner-ts--info-highlight))
    (leaner-ts--info-install "" nil nil nil)
    (setq leaner-ts--info-rendered nil leaner-ts--info-selection nil
          leaner-ts--info-selection-position nil header-line-format nil))
  (unless leaner-ts--info-source (setq leaner-ts--info-source (make-marker)))
  (set-marker leaner-ts--info-source position source))

(defun leaner-ts--info-cleanup ()
  "Cancel this infoview's timers and release its RPC data and overlay."
  (leaner-ts--info-cancel-fetch)
  (when (timerp leaner-ts--info-timer) (cancel-timer leaner-ts--info-timer))
  (when (overlayp leaner-ts--info-highlight)
    (delete-overlay leaner-ts--info-highlight))
  (leaner-ts--rpc-close leaner-ts--info-session)
  (setq leaner-ts--info-timer nil leaner-ts--info-session nil
        leaner-ts--info-render-key nil leaner-ts--info-position nil))

(defun leaner-ts--info-start-timer ()
  "Start the current infoview's idle timer if its source is live."
  (when (and (not (timerp leaner-ts--info-timer))
             leaner-ts--info-source (marker-buffer leaner-ts--info-source))
    (setq leaner-ts--info-timer
          (run-with-idle-timer leaner-ts-infoview-delay t #'leaner-ts--info-idle (current-buffer)))))

(defun leaner-ts--info-window-changed (window)
  "Resume polling when WINDOW displays this infoview again."
  (when (eq (window-buffer window) (current-buffer))
    (leaner-ts--info-start-timer)))

(defun leaner-ts--info-windows-changed (_frame)
  "Schedule cleanup for active infoviews that lost their last window."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and leaner-ts--info-timer (not leaner-ts--info-update-timer)
                 (not (get-buffer-window buffer t)))
        (setq leaner-ts--info-update-timer
              (run-at-time 0 nil #'leaner-ts--info-update buffer))))))

(add-hook 'window-buffer-change-functions #'leaner-ts--info-windows-changed)

(defun leaner-ts--info-source-killed ()
  "Release any infoviews that still follow the buffer being killed."
  (let ((source (current-buffer)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and leaner-ts--info-source (eq source (marker-buffer leaner-ts--info-source)))
          (leaner-ts--info-cleanup)
          (set-marker leaner-ts--info-source nil)
          (setq header-line-format "Lean source buffer closed"))))))

(defun leaner-ts--info-headings ()
  "Return the start positions of the outline headings in this infoview."
  (let ((pos (point-min)) headings)
    (while (setq pos (text-property-not-all pos (point-max) 'leaner-ts-heading nil))
      (push pos headings)
      (setq pos (or (next-single-property-change pos 'leaner-ts-heading) (point-max))))
    (nreverse headings)))

(defun leaner-ts--info-outline-search (&optional bound move backward looking-at)
  "Search for an infoview heading using BOUND, MOVE, BACKWARD and LOOKING-AT."
  (let* ((origin (point))
         (headings (leaner-ts--info-headings))
         (pos (cl-find-if
               (lambda (pos)
                 (cond
                  (looking-at (= pos origin))
                  (backward (and (< pos origin) (>= pos (or bound (point-min)))))
                  (t (and (>= pos origin) (< pos (or bound (point-max)))))))
               (if backward (reverse headings) headings))))
    (if pos
        (progn
          (cond (looking-at)
                (backward (goto-char pos))
                (t (goto-char pos) (end-of-line)))
          (set-match-data (list pos (save-excursion (goto-char pos) (line-end-position))))
          t)
      (when move (goto-char (or bound (if backward (point-min) (point-max)))))
      nil)))

(defun leaner-ts--info-outline-level ()
  "Return the outline level of the infoview heading at point."
  (or (get-text-property (line-beginning-position) 'leaner-ts-heading) 1))

(defun leaner-ts--info-heading-text (pos)
  "Return the heading text at POS without a trailing count."
  (replace-regexp-in-string
   " ([0-9]+)\\'" ""
   (buffer-substring-no-properties pos (save-excursion (goto-char pos) (line-end-position)))))

(defun leaner-ts--info-heading-key (pos)
  "Return the texts of the heading at POS and its parents, joined by \" > \"."
  (let ((level (get-text-property pos 'leaner-ts-heading))
        (texts (list (leaner-ts--info-heading-text pos))))
    (dolist (heading (reverse (leaner-ts--info-headings)))
      (when (and (< heading pos) (< (get-text-property heading 'leaner-ts-heading) level))
        (setq level (get-text-property heading 'leaner-ts-heading))
        (push (leaner-ts--info-heading-text heading) texts)))
    (string-join texts " > ")))

(defun leaner-ts--info-folded-headings ()
  "Return the keys of the headings whose bodies are hidden.
A heading without a body, or inside a hidden parent, keeps the state
recorded in `leaner-ts--info-folded'."
  (let ((headings (leaner-ts--info-headings)))
    (seq-keep (lambda (pos)
                (let* ((key (leaner-ts--info-heading-key pos))
                       (level (get-text-property pos 'leaner-ts-heading))
                       (end (save-excursion (goto-char pos) (line-end-position)))
                       (next (or (cl-find-if (lambda (heading)
                                               (and (> heading pos)
                                                    (<= (get-text-property heading 'leaner-ts-heading)
                                                        level)))
                                             headings)
                                 (point-max))))
                  (when (if (or (outline-invisible-p pos)
                                (string-blank-p (buffer-substring-no-properties end next)))
                            (member key leaner-ts--info-folded)
                          (outline-invisible-p (save-excursion (goto-char pos) (line-end-position 2))))
                    key)))
              headings)))

(defun leaner-ts--info-fold-headings (keys)
  "Hide the bodies of the headings whose keys are in KEYS."
  (save-excursion
    (dolist (pos (leaner-ts--info-headings))
      (when (member (leaner-ts--info-heading-key pos) keys)
        (goto-char pos)
        (outline-hide-subtree)))))

(defun leaner-ts--info-index ()
  "Return an Imenu index of the infoview headings."
  (mapcar (lambda (pos)
            (cons (buffer-substring-no-properties
                   pos (save-excursion (goto-char pos) (line-end-position)))
                  pos))
          (leaner-ts--info-headings)))

(defun leaner-ts--info-term-span ()
  "Return the region of the innermost expression at point, or nil."
  (when-let* ((path (get-text-property (point) 'leaner-ts-path))
              (ref (car path)))
    (let ((start (point)) (end (point)))
      (while (and (> start (point-min))
                  (memq ref (get-text-property (1- start) 'leaner-ts-path)))
        (setq start (1- start)))
      (while (and (< end (point-max))
                  (memq ref (get-text-property end 'leaner-ts-path)))
        (setq end (1+ end)))
      (cons start end))))

(defun leaner-ts--info-highlight-term ()
  "Highlight the innermost expression at point."
  (if-let* ((span (leaner-ts--info-term-span)))
      (progn
        (unless (overlayp leaner-ts--info-highlight)
          (setq leaner-ts--info-highlight (make-overlay 1 1))
          (overlay-put leaner-ts--info-highlight 'face 'leaner-ts-infoview-term-highlight))
        (move-overlay leaner-ts--info-highlight (car span) (cdr span)))
    (when (overlayp leaner-ts--info-highlight) (delete-overlay leaner-ts--info-highlight))))

(defvar-keymap leaner-ts-infoview-mode-map
  :doc "Keymap for the Lean infoview."
  :parent special-mode-map
  "g" #'revert-buffer
  "f" #'leaner-ts-infoview-freeze-mode
  "t" #'leaner-ts-infoview-toggle-option
  "s" #'leaner-ts-infoview-search-trace
  "m" #'leaner-ts-infoview-select
  "U" #'leaner-ts-infoview-clear-selection
  "S-<down-mouse-1>" #'ignore
  "S-<mouse-1>" #'leaner-ts-infoview-select-mouse
  "p" #'leaner-ts-infoview-pin
  "w" #'leaner-ts-infoview-copy-goal
  "M-." #'leaner-ts--info-definition)

(defun leaner-ts-infoview-copy-goal (&optional target-only)
  "Copy the displayed goal or expected type at point to the kill ring.
The copied plain text includes the case and hypotheses shown in the
infoview, even if the case is folded.  With prefix argument TARGET-ONLY,
copy only the target expression."
  (interactive "P")
  (let* ((pos (line-beginning-position))
         (goal (get-text-property pos 'leaner-ts-goal)))
    (unless goal (user-error "Move point to a goal or expected type first"))
    (kill-new (if target-only
                  (substring-no-properties (car goal))
                (string-trim-right
                 (buffer-substring-no-properties
                  (previous-single-property-change (1+ pos) 'leaner-ts-goal nil (point-min))
                  (next-single-property-change pos 'leaner-ts-goal nil (point-max))))))
    (message "Copied Lean %s" (if target-only "target" "goal"))))

(define-derived-mode leaner-ts-infoview-mode special-mode "Lean Info"
  "Display Lean goals, terms and diagnostics with interactive subexpressions."
  (setq-local outline-search-function #'leaner-ts--info-outline-search
              outline-level #'leaner-ts--info-outline-level
              outline-minor-mode-use-buttons t
              outline-minor-mode-highlight nil
              imenu-create-index-function #'leaner-ts--info-index
              revert-buffer-function #'leaner-ts--info-revert)
  (outline-minor-mode 1)
  (add-hook 'post-command-hook #'leaner-ts--info-highlight-term nil t)
  (visual-line-mode 1)
  (add-hook 'eldoc-documentation-functions #'leaner-ts--info-eldoc nil t)
  (eldoc-mode 1)
  (add-hook 'window-buffer-change-functions #'leaner-ts--info-window-changed nil t)
  (add-hook 'change-major-mode-hook #'leaner-ts--info-cleanup nil t)
  (add-hook 'kill-buffer-hook #'leaner-ts--info-cleanup nil t))

;;;###autoload
(define-minor-mode leaner-ts-infoview-freeze-mode
  "Freeze automatic updates of this Lean infoview."
  :lighter " Frozen"
  (unless (derived-mode-p 'leaner-ts-infoview-mode)
    (setq leaner-ts-infoview-freeze-mode nil)
    (user-error "Freeze is available in a Lean infoview buffer"))
  (if leaner-ts-infoview-freeze-mode
      (leaner-ts--info-cancel-fetch)
    (leaner-ts--info-refresh t)))

(defun leaner-ts--info-create (source pinned name)
  "Create an infoview for SOURCE with PINNED state and buffer NAME."
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'leaner-ts-infoview-mode) (leaner-ts-infoview-mode))
      (leaner-ts--info-set-source (marker-buffer source) (marker-position source))
      (setq leaner-ts--info-pinned pinned))
    (when (display-buffer buffer leaner-ts-infoview-display-action)
      (with-current-buffer buffer
        (leaner-ts--info-start-timer)
        (leaner-ts--info-refresh t)))
    buffer))

;;;###autoload
(defun leaner-ts-infoview ()
  "Display automatically updated Lean goals for the current source buffer.
When the buffer has no Lean server, call `leaner-ts-infoview-start-function'.
The view is filled once the server is ready."
  (interactive)
  (unless (derived-mode-p 'leaner-ts-mode)
    (user-error "This command requires a Lean source buffer"))
  (unless (run-hook-with-args-until-success 'leaner-ts-lsp-connection-functions)
    (funcall leaner-ts-infoview-start-function))
  (leaner-ts--info-create (point-marker) nil "*leaner-ts-info*"))

;;;###autoload
(defun leaner-ts-infoview-pin ()
  "Open an infoview pinned to the current Lean source location."
  (interactive)
  (unless (or (derived-mode-p 'leaner-ts-mode) (derived-mode-p 'leaner-ts-infoview-mode))
    (user-error "Pin a location from a Lean source or infoview buffer"))
  (let* ((source (if (derived-mode-p 'leaner-ts-infoview-mode)
                     leaner-ts--info-source (point-marker)))
         (buffer (and source (marker-buffer source))))
    (unless buffer (user-error "The Lean source buffer has been closed"))
    (leaner-ts--info-create
     source t (generate-new-buffer-name
               (format "*leaner-ts-info: %s:%d*" (buffer-name buffer)
                       (with-current-buffer buffer (line-number-at-pos source)))))))

(defun leaner-ts--info-eldoc (callback &rest _)
  "Pass the partial term at point with its type and documentation to CALLBACK."
  (when-let* ((ref (get-text-property (point) 'leaner-ts-info))
              (session leaner-ts--info-session))
    (let ((buffer (current-buffer))
          (text (when-let* ((span (leaner-ts--info-term-span)))
                  (buffer-substring-no-properties (car span) (cdr span)))))
      (leaner-ts--rpc-call
       session leaner-ts--info-position "Lean.Widget.InteractiveDiagnostics.infoToInteractive" ref
       (lambda (popup)
         (unwind-protect
             (when (and (buffer-live-p buffer)
                        (with-current-buffer buffer (eq session leaner-ts--info-session)))
               (let ((expr (if (plist-get popup :exprExplicit)
                               (leaner-ts--tagged-text (plist-get popup :exprExplicit))
                             text))
                     (type (and (plist-get popup :type)
                                (leaner-ts--tagged-text (plist-get popup :type)))))
                 (funcall callback
                          (string-join
                           (delq nil (list (cond ((and expr type) (concat expr " : " type))
                                                 (t (or type expr)))
                                           (plist-get popup :doc)))
                           "\n\n"))))
           (leaner-ts--rpc-release-value session popup)))
       (lambda (error)
         (leaner-ts--info-rpc-error buffer error)
         (funcall callback nil)))
      t)))

(defvar leaner-ts--hover-popups nil
  "Hover popups on screen, outermost first.
Each element is a plist with :level, :buffer, :window, :start, :end,
:session, :value, :overlay and :kept, the time the mouse was last on the
popup or on its term.")

(defvar leaner-ts--hover-target nil
  "Term waiting for its popup, as (WINDOW START END LEVEL REF).")

(defvar leaner-ts--hover-fetching nil
  "Term whose popup is being fetched, in the form of `leaner-ts--hover-target'.")

(defvar leaner-ts--hover-timer nil
  "Timer showing the popup of `leaner-ts--hover-target'.")

(defvar leaner-ts--hover-poll nil
  "Timer hiding the popups and the highlight that the mouse has left.")

(defvar leaner-ts--hover-highlight nil
  "Overlay highlighting the innermost term under the mouse.")

(defvar leaner-ts--hover-serial 0
  "Generation number for rejecting stale hover responses.")

(defconst leaner-ts--hover-grace 0.4
  "Seconds a popup stays after the mouse leaves it and its term.")

(defvar-local leaner-ts--hover-level 0
  "Depth of the popup shown in this buffer, or 0 in an infoview.")

(defvar-local leaner-ts--hover-infoview nil
  "Infoview owning the popup shown in this buffer.")

(defvar-keymap leaner-ts-hover-mode-map
  :doc "Keymap for Lean infoview hover popups."
  "<down-mouse-1>" #'ignore)

(define-derived-mode leaner-ts-hover-mode special-mode "Lean Hover"
  "Display the type and documentation of a term in the Lean infoview."
  (setq-local mode-line-format nil
              header-line-format nil
              cursor-type nil)
  (visual-line-mode 1))

(defun leaner-ts--hover-help-echo (window _object pos)
  "Highlight the term at POS in WINDOW and request its popup.
Return the help text shown when popups are unavailable."
  (leaner-ts--hover-mark window pos)
  (if (not (and leaner-ts-infoview-hover (posframe-workable-p)))
      "RET: definition; move point here for type and documentation"
    (leaner-ts--hover-request window pos)
    nil))

(defun leaner-ts--hover-mark (window pos)
  "Highlight the innermost term at POS in WINDOW while the mouse is on it."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (when-let* ((span (save-excursion (goto-char pos) (leaner-ts--info-term-span))))
        (unless (overlayp leaner-ts--hover-highlight)
          (setq leaner-ts--hover-highlight (make-overlay 1 1))
          (overlay-put leaner-ts--hover-highlight 'face 'leaner-ts-infoview-term-highlight))
        (move-overlay leaner-ts--hover-highlight (car span) (cdr span) (current-buffer))
        (overlay-put leaner-ts--hover-highlight 'window window)
        (leaner-ts--hover-start-poll)))))

(defun leaner-ts--hover-start-poll ()
  "Start watching the mouse unless it is already watched."
  (unless (timerp leaner-ts--hover-poll)
    (setq leaner-ts--hover-poll (run-with-timer 0.1 0.1 #'leaner-ts--hover-check))))

(defun leaner-ts--hover-request (window pos)
  "Show the popup of the term at POS in WINDOW after the hover delay."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (when-let* ((ref (get-text-property pos 'leaner-ts-info))
                  (span (save-excursion (goto-char pos) (leaner-ts--info-term-span))))
        (let ((target (list window (car span) (cdr span) (1+ leaner-ts--hover-level) ref)))
          (unless (or (equal target leaner-ts--hover-target)
                      (equal target leaner-ts--hover-fetching)
                      (seq-some (lambda (popup)
                                  (and (eq (plist-get popup :window) window)
                                       (eql (plist-get popup :start) (car span))
                                       (eql (plist-get popup :end) (cdr span))))
                                leaner-ts--hover-popups))
            (setq leaner-ts--hover-target target)
            (when (timerp leaner-ts--hover-timer) (cancel-timer leaner-ts--hover-timer))
            (setq leaner-ts--hover-timer
                  (run-with-timer leaner-ts-infoview-hover-delay nil #'leaner-ts--hover-fire))))))))

(defun leaner-ts--hover-mouse ()
  "Return (WINDOW . POS) of the text under the mouse, or nil."
  (pcase (mouse-pixel-position)
    (`(,(and frame (pred framep)) ,(and x (pred integerp)) . ,(and y (pred integerp)))
     (let ((posn (posn-at-x-y x y frame)))
       (when (and (windowp (posn-window posn)) (not (posn-area posn)) (posn-point posn))
         (cons (posn-window posn) (posn-point posn)))))))

(defun leaner-ts--hover-on-p (mouse window start end)
  "Return non-nil when MOUSE is on the text from START to END in WINDOW."
  (and mouse (eq (car mouse) window) (<= start (cdr mouse)) (< (cdr mouse) end)))

(defun leaner-ts--hover-kept-level (popups mouse)
  "Return the deepest level of POPUPS kept open by MOUSE, or 0.
MOUSE keeps a popup open while it is on the popup or on the term the popup
describes."
  (let ((level 0))
    (dolist (popup popups level)
      (when (or (leaner-ts--hover-on-p mouse (plist-get popup :window)
                                       (plist-get popup :start) (plist-get popup :end))
                (and mouse (eq (window-buffer (car mouse)) (plist-get popup :buffer))))
        (setq level (max level (plist-get popup :level)))))))

(defun leaner-ts--hover-fire ()
  "Request the popup of `leaner-ts--hover-target' if the mouse is still on it."
  (pcase-let* ((target leaner-ts--hover-target)
               (`(,window ,start ,end ,_ ,ref) target))
    (setq leaner-ts--hover-timer nil
          leaner-ts--hover-target nil)
    (when (and target (window-live-p window)
               (leaner-ts--hover-on-p (leaner-ts--hover-mouse) window start end))
      (with-current-buffer (window-buffer window)
        (let ((session leaner-ts--info-session)
              (position leaner-ts--info-position)
              (infoview (or leaner-ts--hover-infoview (current-buffer)))
              (serial (cl-incf leaner-ts--hover-serial)))
          (when session
            (setq leaner-ts--hover-fetching target)
            (leaner-ts--rpc-call
             session position "Lean.Widget.InteractiveDiagnostics.infoToInteractive" ref
             (lambda (popup)
               (when (= serial leaner-ts--hover-serial) (setq leaner-ts--hover-fetching nil))
               (if (and (= serial leaner-ts--hover-serial)
                        (leaner-ts--hover-session-live-p infoview session)
                        (leaner-ts--hover-on-p (leaner-ts--hover-mouse) window start end))
                   (leaner-ts--hover-show target session position infoview popup)
                 (leaner-ts--rpc-release-value session popup)))
             (lambda (error)
               (when (= serial leaner-ts--hover-serial) (setq leaner-ts--hover-fetching nil))
               (leaner-ts--info-rpc-error infoview error)))))))))

(defun leaner-ts--hover-session-live-p (infoview session)
  "Return non-nil when INFOVIEW still displays the references of SESSION."
  (and (buffer-live-p infoview)
       (eq (buffer-local-value 'leaner-ts--info-session infoview) session)))

(defun leaner-ts--hover-insert (popup)
  "Insert the term, type and documentation of the Lean InfoPopup POPUP."
  (let ((leaner-ts--render-info nil)
        (leaner-ts--render-path nil)
        (leaner-ts--render-location nil)
        (leaner-ts--render-subexpr nil)
        (leaner-ts--render-selection nil)
        (leaner-ts--render-headings nil)
        (expr (plist-get popup :exprExplicit))
        (type (plist-get popup :type))
        (doc (and (stringp (plist-get popup :doc)) (string-trim (plist-get popup :doc)))))
    (when expr (leaner-ts--insert-tagged expr))
    (when (and expr type) (insert " : "))
    (when type (leaner-ts--insert-tagged type))
    (when (and doc (not (string-empty-p doc)))
      (unless (bobp) (insert "\n\n"))
      (leaner-ts--insert-markdown doc))))

(defun leaner-ts--insert-markdown-inline (text)
  "Insert TEXT, rendering Markdown code spans, links and strong emphasis."
  (let ((pos 0))
    (while (string-match "`\\([^`]+\\)`\\|\\[\\([^]]+\\)\\](\\([^)]+\\))\\|\\*\\*\\([^*]+\\)\\*\\*" text pos)
      (insert (substring text pos (match-beginning 0)))
      (let ((start (point))
            (code (match-string 1 text))
            (label (match-string 2 text))
            (url (match-string 3 text))
            (strong (match-string 4 text)))
        (cond
         (code (insert code) (add-face-text-property start (point) 'leaner-ts-infoview-code))
         (label (insert-text-button label 'follow-link t 'help-echo url
                                    'action (lambda (_) (browse-url url))))
         (t (insert strong) (add-face-text-property start (point) 'bold))))
      (setq pos (match-end 0)))
    (insert (substring text pos))))

(defun leaner-ts--insert-markdown (doc)
  "Insert the Markdown DOC, joining the lines of each paragraph.
Fenced code blocks keep their lines; list items and headings start new
lines."
  (let ((fence nil) (paragraph nil))
    (cl-flet ((flush ()
                (when paragraph
                  (unless (or (bobp) (bolp)) (insert "\n"))
                  (leaner-ts--insert-markdown-inline (string-join (nreverse paragraph) " "))
                  (setq paragraph nil))))
      (dolist (line (split-string doc "\n"))
        (cond
         ((string-match-p "\\`[ \t]*```" line)
          (flush)
          (setq fence (not fence)))
         (fence
          (unless (or (bobp) (bolp)) (insert "\n"))
          (let ((start (point)))
            (insert line)
            (add-face-text-property start (point) 'leaner-ts-infoview-code)))
         ((string-blank-p line)
          (flush)
          (unless (bobp)
            (while (not (looking-back "\n\n" (- (point) 2))) (insert "\n"))))
         ((string-match-p "\\`[ \t]*\\([-*+] \\|[0-9]+[.)] \\|#+ \\)" line)
          (flush)
          (push (string-trim line) paragraph))
         (t (push (string-trim line) paragraph))))
      (flush))))

(defun leaner-ts--hover-poshandler (info)
  "Place the popup below its term, or above it when there is no room.
INFO is the plist that `posframe-show' passes; its :position is a vector
\[X TOP BOTTOM] of the term in the parent frame."
  (let* ((anchor (plist-get info :position))
         (width (plist-get info :posframe-width))
         (height (plist-get info :posframe-height))
         (frame-width (plist-get info :parent-frame-width))
         (frame-height (plist-get info :parent-frame-height)))
    (cons (max 0 (min (aref anchor 0) (- frame-width width)))
          (if (and (> (+ (aref anchor 2) height) frame-height)
                   (>= (- (aref anchor 1) height) 0))
              (- (aref anchor 1) height)
            (aref anchor 2)))))

(defun leaner-ts--hover-anchor (window start)
  "Return [X TOP BOTTOM] of START in WINDOW relative to its top-level frame."
  (when-let* ((posn (posn-at-point start window))
              (xy (posn-x-y posn)))
    (let* ((edges (window-inside-pixel-edges window))
           (x (+ (nth 0 edges) (car xy)))
           (y (+ (nth 1 edges) (cdr xy)))
           (height (or (cdr (posn-object-width-height posn)) (frame-char-height (window-frame window))))
           (frame (window-frame window)))
      (while (frame-parent frame)
        (let ((origin (frame-position frame)))
          (setq x (+ x (car origin)) y (+ y (cdr origin)) frame (frame-parent frame))))
      (vector x y (+ y height)))))

(defun leaner-ts--hover-show (target session position infoview popup)
  "Show POPUP of SESSION for TARGET, a term of INFOVIEW at POSITION."
  (pcase-let ((`(,window ,start ,end ,level ,_) target))
    (leaner-ts--hover-hide level)
    (let ((buffer (get-buffer-create (format " *leaner-ts-hover-%d*" level)))
          (root (if (= level 1) window (plist-get (car leaner-ts--hover-popups) :window))))
      (with-current-buffer buffer
        (unless (derived-mode-p 'leaner-ts-hover-mode) (leaner-ts-hover-mode))
        (setq leaner-ts--hover-level level
              leaner-ts--hover-infoview infoview
              leaner-ts--info-session session
              leaner-ts--info-position position)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (leaner-ts--hover-insert popup)
          (goto-char (point-min))))
      (if-let* (((window-live-p root))
                ((> (buffer-size buffer) 0))
                (anchor (leaner-ts--hover-anchor window start)))
          (let ((overlay (make-overlay start end (window-buffer window))))
            (overlay-put overlay 'face 'leaner-ts-infoview-term-highlight)
            (overlay-put overlay 'window window)
            (with-selected-window root
              (let ((posframe-mouse-banish-function #'ignore))
                (posframe-show buffer
                               :position anchor
                               :poshandler #'leaner-ts--hover-poshandler
                               :max-width 80
                               :max-height 20
                               :internal-border-width 6
                               :right-fringe 8
                               :border-width 1
                               :border-color (face-foreground 'leaner-ts-infoview-hover-border nil t)
                               :background-color (face-background 'leaner-ts-infoview-hover nil t))))
            (with-current-buffer buffer
              (setq-local fringe-indicator-alist '((continuation nil nil))))
            (setq leaner-ts--hover-popups
                  (append leaner-ts--hover-popups
                          (list (list :level level :buffer buffer :window window
                                      :start start :end end :session session :value popup
                                      :overlay overlay :kept (float-time)))))
            (leaner-ts--hover-start-poll))
        (leaner-ts--rpc-release-value session popup)))))

(defun leaner-ts--hover-hide (level)
  "Hide the popups at LEVEL and deeper, and release their references."
  (setq leaner-ts--hover-popups
        (seq-remove (lambda (popup)
                      (when (>= (plist-get popup :level) level)
                        (posframe-hide (plist-get popup :buffer))
                        (delete-overlay (plist-get popup :overlay))
                        (leaner-ts--rpc-release-value (plist-get popup :session) (plist-get popup :value))
                        t))
                    leaner-ts--hover-popups)))

(defun leaner-ts--hover-check ()
  "Hide the highlight and the popups that the mouse has left.
A popup stays for `leaner-ts--hover-grace' seconds after the mouse leaves
it and its term."
  (let ((mouse (leaner-ts--hover-mouse)))
    (when (and (overlayp leaner-ts--hover-highlight) (overlay-buffer leaner-ts--hover-highlight)
               (not (leaner-ts--hover-on-p mouse (overlay-get leaner-ts--hover-highlight 'window)
                                           (overlay-start leaner-ts--hover-highlight)
                                           (overlay-end leaner-ts--hover-highlight))))
      (delete-overlay leaner-ts--hover-highlight))
    (when leaner-ts--hover-popups (leaner-ts--hover-check-popups mouse))
    (unless (or leaner-ts--hover-popups
                (and (overlayp leaner-ts--hover-highlight) (overlay-buffer leaner-ts--hover-highlight)))
      (cancel-timer leaner-ts--hover-poll)
      (setq leaner-ts--hover-poll nil))))

(defun leaner-ts--hover-check-popups (mouse)
  "Hide the popups that MOUSE left more than `leaner-ts--hover-grace' ago."
  (let* ((kept (leaner-ts--hover-kept-level leaner-ts--hover-popups mouse))
         (now (float-time))
         (root (car leaner-ts--hover-popups)))
    (if (not (and leaner-ts-infoview-hover root
                  (window-live-p (plist-get root :window))
                  (with-current-buffer (window-buffer (plist-get root :window))
                    (leaner-ts--hover-session-live-p (or leaner-ts--hover-infoview (current-buffer))
                                                     (plist-get root :session)))))
        (leaner-ts--hover-hide 1)
      (dolist (popup leaner-ts--hover-popups)
        (when (<= (plist-get popup :level) kept)
          (plist-put popup :kept now)))
      (when-let* ((expired (seq-find (lambda (popup)
                                       (> (- now (plist-get popup :kept)) leaner-ts--hover-grace))
                                     leaner-ts--hover-popups)))
        (leaner-ts--hover-hide (plist-get expired :level))))))

(defun leaner-ts--hover-leave ()
  "Hide every popup and select the window of the outermost popup's term."
  (let ((window (plist-get (car leaner-ts--hover-popups) :window)))
    (setq leaner-ts--hover-target nil)
    (leaner-ts--hover-hide 1)
    (when (window-live-p window)
      (select-frame-set-input-focus (window-frame window))
      (select-window window))))

(defun leaner-ts--info-rpc-error (buffer error)
  "Schedule a refresh of BUFFER when ERROR reports an expired RPC session."
  (when (and (buffer-live-p buffer) (leaner-ts-lsp-reconnect-error-p error))
    (with-current-buffer buffer (setq leaner-ts--info-last-key nil))))

(defun leaner-ts--info-source-window (buffer)
  "Return a window showing the source of the infoview BUFFER, or nil."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when-let* ((source (and (markerp leaner-ts--info-source) (marker-buffer leaner-ts--info-source))))
        (get-buffer-window source)))))

(defun leaner-ts--info-definition (&optional button)
  "Visit the definition referenced by BUTTON or the term at point."
  (interactive)
  (let ((ref (if button (button-get button 'leaner-ts-info)
               (get-text-property (point) 'leaner-ts-info)))
        (session leaner-ts--info-session)
        (position leaner-ts--info-position)
        (buffer (or leaner-ts--hover-infoview (current-buffer)))
        (popup leaner-ts--hover-infoview))
    (unless (and ref session) (user-error "There is no Lean term at point"))
    (leaner-ts--rpc-call
     session position "Lean.Widget.getGoToLocation"
     (list :kind "definition" :info ref)
     (lambda (locations)
       (when popup (leaner-ts--hover-leave))
       (if (length> locations 0)
           (let ((window (leaner-ts--info-source-window buffer)))
             (when window (select-window window))
             (leaner-ts-lsp-visit-location (leaner-ts--session-connection session) (aref locations 0)))
         (message "No definition location for this term")))
     (lambda (error)
       (when popup (leaner-ts--hover-leave))
       (leaner-ts--info-rpc-error buffer error)
       (message "Lean definition: %s" (plist-get error :message))))))

(defun leaner-ts--info-trace-button-region (button)
  "Return the region of BUTTON with its leading space and trailing newline."
  (let ((start (button-start button))
        (end (button-end button)))
    (list (if (eq (char-before start) ?\s) (1- start) start)
          (if (eq (char-after end) ?\n) (1+ end) end))))

(defun leaner-ts--info-replace-trace-button (start end children)
  "Replace the button from START to END with CHILDREN in the same message."
  (let ((inhibit-read-only t))
    (save-excursion
      (save-restriction
        (widen)
        (let ((message (get-text-property start 'leaner-ts-message)))
          (delete-region start end)
          (goto-char start)
          (mapc #'leaner-ts--insert-tagged children)
          (when message
            (put-text-property start (point) 'leaner-ts-message message)))))))

(defun leaner-ts--info-expand-trace (button)
  "Expand the trace represented by BUTTON."
  (if-let* ((children (button-get button 'leaner-ts-strict)))
      (pcase-let ((`(,start ,end) (leaner-ts--info-trace-button-region button)))
        (leaner-ts--info-replace-trace-button start end children))
    (leaner-ts--info-expand-lazy-trace button)))

(defun leaner-ts--info-expand-lazy-trace (button)
  "Expand the lazy trace represented by BUTTON."
  (pcase-let ((`(,start ,end) (leaner-ts--info-trace-button-region button)))
    (leaner-ts--info-trace-rpc
     start end "Lean.Widget.lazyTraceChildrenToInteractive" (button-get button 'leaner-ts-lazy)
     #'leaner-ts--info-replace-trace-button "trace")))

(defun leaner-ts--info-message-bounds ()
  "Return the message at point and the region of its body."
  (when-let* ((message (get-text-property (point) 'leaner-ts-message)))
    (list message
          (if (and (> (point) (point-min))
                   (eq (get-text-property (1- (point)) 'leaner-ts-message) message))
              (previous-single-property-change (point) 'leaner-ts-message nil (point-min))
            (point))
          (next-single-property-change (point) 'leaner-ts-message nil (point-max)))))

(defun leaner-ts--info-replace-message (message start end value)
  "Replace the body of MESSAGE between START and END with VALUE."
  (let ((inhibit-read-only t))
    (save-excursion
      (delete-region start end)
      (goto-char start)
      (leaner-ts--insert-message message value))))

(defun leaner-ts--info-trace-rpc (start end method params render label)
  "Call METHOD with PARAMS and RENDER its reply between START and END.
Use LABEL in an error message.  Ignore replies for replaced text or
superseded requests."
  (let ((buffer (current-buffer))
        (session leaner-ts--info-session)
        (beginning (copy-marker start))
        (limit (copy-marker end t)))
    (unless session (user-error "Refresh the infoview before using a trace"))
    (with-silent-modifications
      (put-text-property start (1+ start) 'leaner-ts-trace-request beginning))
    (cl-labels
        ((finish (action)
           (unwind-protect
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (save-restriction
                     (widen)
                     (let ((pos (marker-position beginning)))
                       (when (and (eq session leaner-ts--info-session)
                                  (eq (get-text-property pos 'leaner-ts-trace-request) beginning))
                         (with-silent-modifications
                           (remove-text-properties pos (1+ pos) '(leaner-ts-trace-request nil)))
                         (funcall action pos (marker-position limit))
                         t)))))
             (set-marker beginning nil)
             (set-marker limit nil))))
      (leaner-ts--rpc-call
       session leaner-ts--info-position method params
       (lambda (result)
         (unless (finish (lambda (beg end) (funcall render beg end result)))
           (leaner-ts--rpc-release-value session result)))
       (lambda (error)
         (finish (lambda (_beg _end)
                   (leaner-ts--info-rpc-error buffer error)
                   (message "Lean %s: %s" label (plist-get error :message)))))))))

(defun leaner-ts-infoview-search-trace (query)
  "Highlight QUERY in the message at point and expand the traces containing it.
An empty QUERY shows the message as Lean reported it."
  (interactive (list (read-string "Search trace: ")))
  (pcase-let ((`(,message ,start ,end) (or (leaner-ts--info-message-bounds)
                                           (user-error "Move point to a Lean message"))))
    (if (string-empty-p query)
        (leaner-ts--info-replace-message message start end message)
      (leaner-ts--info-trace-rpc
       start end "Lean.Widget.highlightMatches" (list :query query :msg message)
       (lambda (beg end value) (leaner-ts--info-replace-message message beg end value))
       "trace search"))))

(defun leaner-ts--widget-rpc-method (source)
  "Return the RPC method called by a `mk_rpc_widget%' JavaScript SOURCE, or nil."
  (let ((name
         (if (string-match "=\"\\([^\"]+\\)\",[[:alnum:]_$]+='\\(?:true\\|false\\)'" source)
             (match-string 1 source)
           (let ((pos 0) found)
             (while (and (not found)
                         (string-match "\"\\([[:alpha:]_][^\" \n]*\\.[^\" \n]+\\)\"" source pos))
               (let ((candidate (match-string 1 source)))
                 (setq pos (match-end 0))
                 (unless (or (string-prefix-p "react" candidate) (string-prefix-p "@" candidate)
                             (member candidate '("ProofWidgets.checkRequest" "ProofWidgets.cancelRequest")))
                   (setq found candidate))))
             found))))
    (and name (string-remove-suffix "._cancellable" name))))

(defun leaner-ts--info-panel-params (spec position selection)
  "Return the props passed to the panel widget in SPEC at POSITION with SELECTION."
  (let* ((widget (plist-get spec :panel))
         (goals (plist-get spec :goals))
         (term (plist-get spec :term)))
    (append (list :pos (append (plist-get position :position)
                               (list :uri (plist-get (plist-get position :textDocument) :uri)))
                  :goals (or (plist-get goals :goals) [])
                  :selectedLocations (vconcat selection))
            (and term (list :termGoal term))
            (plist-get widget :props))))

(defun leaner-ts--info-fill-pending (marker end session render)
  "Replace the placeholder from MARKER to END of SESSION by calling RENDER."
  (when (and (buffer-live-p (marker-buffer marker))
             (with-current-buffer (marker-buffer marker) (eq session leaner-ts--info-session)))
    (with-current-buffer (marker-buffer marker)
      (let ((inhibit-read-only t))
        (save-excursion
          (delete-region marker end)
          (goto-char marker)
          (let ((leaner-ts--render-headings nil)) (funcall render))
          (when (and (bolp) (not (bobp)) (eq (char-after) ?\n))
            (delete-char 1))))
      (leaner-ts--info-load-pending)))
  (set-marker marker nil) (set-marker end nil))

(defun leaner-ts--info-load-pending ()
  "Fetch the contents of the widget placeholders in this infoview."
  (let ((session leaner-ts--info-session)
        (position leaner-ts--info-position)
        (selection leaner-ts--info-selection)
        (pos (point-min)))
    (while (setq pos (text-property-not-all pos (point-max) 'leaner-ts-pending nil))
      (let* ((spec (get-text-property pos 'leaner-ts-pending))
             (end (or (next-single-property-change pos 'leaner-ts-pending) (point-max)))
             (start-marker (copy-marker pos))
             (end-marker (copy-marker end t))
             (failed (lambda (error)
                       (leaner-ts--info-fill-pending
                        start-marker end-marker session
                        (lambda () (insert (propertize (format "%s" (plist-get error :message))
                                                       'face 'error)))))))
        (with-silent-modifications (put-text-property pos end 'leaner-ts-pending nil))
        (setq pos end)
        (if-let* ((method (plist-get spec :method)))
            (leaner-ts--rpc-call
             session position method (plist-get spec :params)
             (lambda (value)
               (leaner-ts--info-fill-pending start-marker end-marker session
                                             (lambda () (leaner-ts--insert-tagged value))))
             failed)
          (let* ((widget (plist-get spec :panel))
                 (hash (plist-get widget :javascriptHash))
                 (call (lambda (method)
                         (if (not method)
                             (leaner-ts--info-fill-pending
                              start-marker end-marker session
                              (lambda ()
                                (insert (propertize (format "%s needs JavaScript to display.\n"
                                                            (plist-get widget :id))
                                                    'face 'shadow))))
                           (leaner-ts--rpc-call
                            session position method
                            (leaner-ts--info-panel-params spec position selection)
                            (lambda (html)
                              (leaner-ts--info-fill-pending start-marker end-marker session
                                                            (lambda () (leaner-ts--insert-html html))))
                            failed)))))
            (if (gethash hash leaner-ts--widget-methods)
                (funcall call (gethash hash leaner-ts--widget-methods))
              (leaner-ts--rpc-call
               session position "Lean.Widget.getWidgetSource"
               (list :hash hash :pos (plist-get position :position))
               (lambda (source)
                 (let ((method (leaner-ts--widget-rpc-method (or (plist-get source :sourcetext) ""))))
                   (puthash hash method leaner-ts--widget-methods)
                   (funcall call method)))
               failed))))))))

(defun leaner-ts--info-render-source ()
  "Return the live source of the displayed infoview data."
  (let ((source (car leaner-ts--info-render-key)))
    (unless (buffer-live-p source)
      (user-error "Refresh the infoview to see current Lean results"))
    source))

(defun leaner-ts--info-apply-text-edits (edits)
  "Apply the LSP text EDITS to the source of the displayed infoview data."
  (let ((source (leaner-ts--info-render-source))
        (tick (nth 1 leaner-ts--info-render-key)))
    (with-current-buffer source
      (unless (= tick (buffer-chars-modified-tick))
        (user-error "Lean source changed since the infoview last refreshed"))
      (save-excursion
        (save-restriction
          (widen)
          (let ((regions (mapcar (lambda (edit)
                                   (let ((range (plist-get edit :range)))
                                     (list (leaner-ts-lsp-position-to-point (plist-get range :start))
                                           (leaner-ts-lsp-position-to-point (plist-get range :end))
                                           (plist-get edit :newText))))
                                 edits)))
            (atomic-change-group
              (dolist (region (nreverse (sort regions (lambda (a b) (< (car a) (car b))))))
                (delete-region (nth 0 region) (nth 1 region))
                (goto-char (nth 0 region))
                (insert (nth 2 region))))))))
    source))

(defun leaner-ts--info-apply-edit-link (button)
  "Apply the edit of the `MakeEditLink' BUTTON and select its new range."
  (let* ((props (button-get button 'leaner-ts-edit-link))
         (source (leaner-ts--info-apply-text-edits
                  (append (plist-get (plist-get props :edit) :edits) nil)))
         (selection (plist-get props :newSelection))
         (window (get-buffer-window source)))
    (if window (select-window window) (pop-to-buffer source))
    (when selection
      (let ((start (leaner-ts-lsp-position-to-point (plist-get selection :start)))
            (end (leaner-ts-lsp-position-to-point (plist-get selection :end))))
        (unless (<= (point-min) start end (point-max)) (widen))
        (goto-char start)
        (unless (= end (point)) (push-mark end t t))))))

(defun leaner-ts-infoview-select ()
  "Toggle the selection of the subexpression at point for panel widgets."
  (interactive)
  (let ((location (get-text-property (point) 'leaner-ts-location)))
    (unless location (user-error "Move point to a subexpression of a goal"))
    (unless (equal leaner-ts--info-selection-position leaner-ts--info-position)
      (setq leaner-ts--info-selection nil
            leaner-ts--info-selection-position leaner-ts--info-position))
    (let ((goals (leaner-ts--goals-location location)))
      (setq leaner-ts--info-selection
            (if (member goals leaner-ts--info-selection)
                (remove goals leaner-ts--info-selection)
              (append leaner-ts--info-selection (list goals))))
      (leaner-ts--info-refresh t))))

(defun leaner-ts-infoview-select-mouse (event)
  "Toggle the selection of the subexpression clicked in EVENT."
  (interactive "e")
  (mouse-set-point event)
  (leaner-ts-infoview-select))

(defun leaner-ts-infoview-clear-selection ()
  "Clear the subexpressions selected for panel widgets."
  (interactive)
  (setq leaner-ts--info-selection nil)
  (leaner-ts--info-refresh t))

(defun leaner-ts--info-apply-edit (button)
  "Apply the source edit carried by BUTTON."
  (let* ((edit (button-get button 'leaner-ts-edit))
         (source (leaner-ts--info-apply-text-edits
                  (list (list :range (plist-get edit :range) :newText (plist-get edit :text))))))
    (when-let* ((window (get-buffer-window source)))
      (select-window window))))

(defun leaner-ts--info-visit-source (button)
  "Move to the source position of the message carried by BUTTON."
  (let ((source (leaner-ts--info-render-source))
        (start (button-get button 'leaner-ts-source)))
    (pop-to-buffer source)
    (let ((position (leaner-ts-lsp-position-to-point start)))
      (unless (<= (point-min) position (point-max)) (widen))
      (goto-char position))))

(defun leaner-ts-infoview-toggle-option (option)
  "Toggle the display OPTION in this infoview and redraw it."
  (interactive
   (list (intern (completing-read "Toggle: " leaner-ts-infoview--display-options nil t))))
  (unless (derived-mode-p 'leaner-ts-infoview-mode)
    (user-error "Toggle display options in a Lean infoview buffer"))
  (unless (memq option leaner-ts-infoview--display-options)
    (user-error "Unknown infoview option %s" option))
  (set (make-local-variable option) (not (symbol-value option)))
  (message "%s %s" option (if (symbol-value option) "on" "off"))
  (leaner-ts--info-refresh t))

(defun leaner-ts--info-update (buffer)
  "Fetch BUFFER again once its request in flight has finished."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq leaner-ts--info-update-timer nil)
      (cond
       ((not (get-buffer-window buffer t)) (leaner-ts--info-cleanup))
       ((and leaner-ts--info-fetch-start (< (- (float-time) leaner-ts--info-fetch-start) 10))
        (setq leaner-ts--info-update-timer
              (run-with-timer leaner-ts-infoview-delay nil #'leaner-ts--info-update buffer)))
       (t
        (setq leaner-ts--info-last-key nil)
        (if (and leaner-ts--info-source (marker-buffer leaner-ts--info-source))
            (leaner-ts--info-refresh nil t)
          (leaner-ts--info-idle buffer)))))))

(defun leaner-ts--info-source-updated (source)
  "Refresh the infoviews of SOURCE after the server reported new results."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'leaner-ts-infoview-mode)
                 (get-buffer-window buffer t)
                 leaner-ts--info-source (eq (marker-buffer leaner-ts--info-source) source)
                 (not leaner-ts-infoview-freeze-mode))
        (when (timerp leaner-ts--info-update-timer) (cancel-timer leaner-ts--info-update-timer))
        (setq leaner-ts--info-update-timer
              (run-with-timer leaner-ts-infoview-delay nil #'leaner-ts--info-update buffer))))))

(add-hook 'leaner-ts-lsp-update-functions #'leaner-ts--info-source-updated)

(defun leaner-ts-eldoc-goal (callback &rest _)
  "Pass a one-line goal at the source position to CALLBACK."
  (when-let* ((connection (run-hook-with-args-until-success 'leaner-ts-lsp-connection-functions))
              ((leaner-ts-lsp-live-p connection)))
    (let ((position (leaner-ts-lsp-position)))
      (leaner-ts-lsp-request-async
       connection :$/lean/plainGoal position
       (lambda (goal)
         (funcall callback (car (split-string (or (plist-get goal :rendered) "") "\n" t))))
       (lambda (_error) (funcall callback nil)))
      t)))

(provide 'leaner-ts-infoview)

;;; leaner-ts-infoview.el ends here
