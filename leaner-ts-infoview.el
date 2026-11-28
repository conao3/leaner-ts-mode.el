;;; leaner-ts-infoview.el --- Lean editing facilities  -*- lexical-binding: t; -*-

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

(require 'cl-lib)
(require 'button)
(require 'eldoc)
(require 'imenu)
(require 'outline)
(require 'seq)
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

(defcustom leaner-ts-infoview-show-all-messages t
  "Non-nil means list every message of the file below the cursor's messages."
  :type 'boolean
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
(defvar-local leaner-ts--info-serial 0
  "Generation number for rejecting stale asynchronous responses.")
(defvar-local leaner-ts--info-timer nil
  "Idle timer for this infoview.")
(defvar-local leaner-ts--info-update-timer nil
  "Timer refreshing this infoview after the server reported new results.")
(defvar-local leaner-ts--info-fetch-start nil
  "Time at which the request in flight started, or nil when none is.")
(defvar-local leaner-ts--info-rendered nil
  "Text of the last rendering from the server, before local expansions.")
(defvar leaner-ts--render-info nil
  "Dynamically bound reference for the innermost rendered expression.")

(defvar leaner-ts-infoview-freeze-mode)

(define-button-type 'leaner-ts-term
  'follow-link t
  'help-echo "RET: definition; move point here for type and documentation"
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
      (insert-text-button text 'type 'leaner-ts-term 'leaner-ts-info leaner-ts--render-info)
    (insert text)))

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
       ((plist-member meta :expr) (leaner-ts--insert-tagged (plist-get meta :expr)))
       ((plist-member meta :goal) (leaner-ts--insert-goal (plist-get meta :goal) "Goal" 3))
       ((plist-member meta :widget) (leaner-ts--insert-widget (plist-get meta :widget)))
       ((plist-member meta :trace) (leaner-ts--insert-trace (plist-get meta :trace)))
       (t (let ((leaner-ts--render-info (or (plist-get meta :info) leaner-ts--render-info)))
            (leaner-ts--insert-tagged body))))
      (when-let* ((diff (plist-get meta :diffStatus)))
        (add-face-text-property start (point)
                                (pcase diff
                                  ((or "wasInserted" "willInsert") 'diff-added)
                                  ((or "wasDeleted" "willDelete") 'diff-removed)
                                  (_ 'font-lock-warning-face)) t))))))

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

(defun leaner-ts--hypothesis-names (hyp)
  "Return the names of HYP shown under the current display options."
  (let ((names (append (plist-get hyp :names) nil)))
    (if leaner-ts-infoview-hide-inaccessible-assumptions
        (seq-remove (lambda (name) (string-search "✝" name)) names)
      names)))

(defun leaner-ts--insert-hypothesis (hyp level)
  "Insert HYP as an outline entry at LEVEL unless display options hide it."
  (let ((names (leaner-ts--hypothesis-names hyp)))
    (unless (or (null names)
                (and leaner-ts-infoview-hide-type-assumptions (eq (plist-get hyp :isType) t))
                (and leaner-ts-infoview-hide-instance-assumptions (eq (plist-get hyp :isInstance) t)))
      (insert (make-string level ?*) " " (string-join names " ") " : ")
      (leaner-ts--insert-tagged (plist-get hyp :type))
      (when-let* ((value (and (not leaner-ts-infoview-hide-let-values) (plist-get hyp :val))))
        (insert " := ") (leaner-ts--insert-tagged value))
      (insert "\n"))))

(defun leaner-ts--insert-goal (goal title level)
  "Insert GOAL under TITLE as an outline heading at LEVEL."
  (insert (make-string level ?*) " " title)
  (when-let* ((name (and (not leaner-ts-infoview-hide-goal-names) (plist-get goal :userName))))
    (insert " (" name ")"))
  (insert "\n")
  (let ((target (lambda ()
                  (insert (make-string (1+ level) ?*) " " (or (plist-get goal :goalPrefix) "⊢ "))
                  (leaner-ts--insert-tagged (plist-get goal :type))
                  (insert "\n"))))
    (when leaner-ts-infoview-goal-first (funcall target))
    (mapc (lambda (hyp) (leaner-ts--insert-hypothesis hyp (1+ level))) (plist-get goal :hyps))
    (unless leaner-ts-infoview-goal-first (funcall target)))
  (insert "\n"))

(defun leaner-ts--insert-trace (trace)
  "Insert a TRACE node with strict or lazy children."
  (let ((children (plist-get trace :children)))
    (insert "\n*** " (plist-get trace :cls) "\n")
    (leaner-ts--insert-tagged (plist-get trace :msg))
    (insert "\n")
    (cond
     ((plist-member children :strict)
      (mapc #'leaner-ts--insert-tagged (plist-get children :strict)))
     ((plist-member children :lazy)
      (insert-text-button "Expand trace" 'follow-link t
                          'leaner-ts-lazy (plist-get children :lazy)
                          'action #'leaner-ts--info-expand-trace)
      (insert "\n")))))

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
  "Return the severity label of DIAGNOSTIC."
  (pcase (plist-get diagnostic :severity)
    (1 "Error") (2 "Warning") (3 "Information") (_ "Message")))

(defun leaner-ts--insert-diagnostic (diagnostic level &optional location)
  "Insert DIAGNOSTIC at outline LEVEL, with a source LOCATION button if non-nil."
  (insert (make-string level ?*) " " (leaner-ts--diagnostic-label diagnostic))
  (when location
    (let ((start (plist-get (plist-get diagnostic :range) :start)))
      (insert " ")
      (insert-text-button (format "line %d" (1+ (plist-get start :line)))
                          'follow-link t 'leaner-ts-source start
                          'help-echo "RET: go to this message in the source"
                          'action #'leaner-ts--info-visit-source)))
  (insert "\n")
  (leaner-ts--insert-tagged (plist-get diagnostic :message))
  (insert "\n\n"))

(defun leaner-ts--info-render (goals term diagnostics line)
  "Render GOALS, TERM and the file's DIAGNOSTICS for the cursor LINE.
The display options of the current infoview apply."
  (cl-progv leaner-ts-infoview--display-options
      (mapcar #'symbol-value leaner-ts-infoview--display-options)
    (with-temp-buffer
      (leaner-ts--info-render-1 goals term diagnostics line))))

(defun leaner-ts--info-render-1 (goals term diagnostics line)
  "Insert GOALS, TERM and DIAGNOSTICS for LINE and return the text."
  (insert "* Goals\n")
  (if (length> (plist-get goals :goals) 0)
      (cl-loop for goal across (plist-get goals :goals) for index from 1
               do (leaner-ts--insert-goal goal (format "Goal %d" index) 2))
    (insert "No goals at this position.\n\n"))
  (when term
    (insert "* Expected type\n")
    (leaner-ts--insert-goal term "Term" 2))
  (insert "* Messages\n")
  (let ((here (seq-filter (lambda (diagnostic) (leaner-ts--diagnostic-on-line-p diagnostic line))
                          diagnostics)))
    (if here
        (dolist (diagnostic here) (leaner-ts--insert-diagnostic diagnostic 2))
      (insert "No messages on this line.\n\n")))
  (when leaner-ts-infoview-show-all-messages
    (let ((counts (mapcar (lambda (severity)
                            (seq-count (lambda (diagnostic)
                                         (eql (plist-get diagnostic :severity) severity))
                                       diagnostics))
                          '(1 2))))
      (insert (format "* All messages (%d errors, %d warnings, %d others)\n"
                      (nth 0 counts) (nth 1 counts)
                      (- (length diagnostics) (nth 0 counts) (nth 1 counts))))
      (dolist (diagnostic
               (seq-sort-by (lambda (diagnostic)
                              (abs (- line (plist-get (plist-get (plist-get diagnostic :range) :start)
                                                      :line))))
                            #'< (append diagnostics nil)))
        (leaner-ts--insert-diagnostic diagnostic 2 t))))
  (buffer-string))

(defun leaner-ts--info-install (text session position)
  "Install rendered TEXT backed by SESSION and POSITION, retaining view state."
  (let ((inhibit-read-only t)
        (old-point (point))
        (windows (mapcar (lambda (window) (list window (window-start window) (window-point window)))
                         (get-buffer-window-list (current-buffer) nil t))))
    (leaner-ts--rpc-close leaner-ts--info-session)
    (setq leaner-ts--info-session session leaner-ts--info-pending nil
          leaner-ts--info-position position)
    (if (equal (buffer-substring-no-properties (point-min) (point-max))
               (substring-no-properties text))
        (with-silent-modifications
          (remove-list-of-text-properties
           (point-min) (point-max)
           '(button category action follow-link help-echo mouse-face face
                    leaner-ts-info leaner-ts-lazy leaner-ts-edit leaner-ts-source))
          (let ((pos 0))
            (while (< pos (length text))
              (let ((next (next-property-change pos text (length text))))
                (add-text-properties (1+ pos) (1+ next) (text-properties-at pos text))
                (setq pos next)))))
      (erase-buffer) (insert text))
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
new rendering has the same text as the last one."
  (let* ((serial (with-current-buffer buffer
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
                              (with-current-buffer buffer
                                (setq header-line-format
                                      (format "%s:%d" (buffer-name source) (1+ line)))
                                (let ((text (leaner-ts--info-render goals term diagnostics line)))
                                  (if (and keep leaner-ts--info-session
                                           (equal (substring-no-properties text) leaner-ts--info-rendered))
                                      (progn (leaner-ts--rpc-close session)
                                             (setq leaner-ts--info-pending nil))
                                    (setq leaner-ts--info-rendered (substring-no-properties text))
                                    (leaner-ts--info-install text session position))))
                              (leaner-ts--info-fetch-finished buffer serial)))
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
        (set-marker leaner-ts--info-source (window-point (selected-window)) selected)))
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
                (goto-char source-point)
                (let* ((connection (leaner-ts-lsp-current))
                       (key (list source (buffer-chars-modified-tick) (point) connection)))
                  (unless (and (not force)
                               (with-current-buffer buffer (equal key leaner-ts--info-last-key)))
                    (leaner-ts--info-fetch buffer source (leaner-ts-lsp-position) key keep)))))
          (user-error (setq header-line-format (error-message-string error))))))))

(defun leaner-ts--info-idle (buffer)
  "Refresh BUFFER from its idle timer."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (if (and leaner-ts--info-source (marker-buffer leaner-ts--info-source))
          (leaner-ts--info-refresh)
        (setq header-line-format "Lean source buffer closed")
        (leaner-ts--info-cleanup)))))

(defun leaner-ts--info-revert (&rest _)
  "Refresh the current infoview explicitly."
  (leaner-ts--info-refresh t))

(defun leaner-ts--info-cleanup ()
  "Stop timers and release RPC data owned by the current infoview."
  (cl-incf leaner-ts--info-serial)
  (when (timerp leaner-ts--info-timer) (cancel-timer leaner-ts--info-timer))
  (when (timerp leaner-ts--info-update-timer) (cancel-timer leaner-ts--info-update-timer))
  (leaner-ts--rpc-close leaner-ts--info-pending)
  (leaner-ts--rpc-close leaner-ts--info-session)
  (setq leaner-ts--info-timer nil leaner-ts--info-pending nil leaner-ts--info-session nil)
  (when leaner-ts--info-source (set-marker leaner-ts--info-source nil)))

(defun leaner-ts--info-index ()
  "Return an Imenu index of goals, hypotheses and messages."
  (save-excursion
    (goto-char (point-min))
    (let (entries)
      (while (re-search-forward "^\\*+ \\(.*\\)$" nil t)
        (push (cons (match-string-no-properties 1) (line-beginning-position)) entries))
      (nreverse entries))))

(defvar-keymap leaner-ts-infoview-mode-map
  :doc "Keymap for the Lean infoview."
  :parent special-mode-map
  "g" #'revert-buffer
  "f" #'leaner-ts-infoview-freeze-mode
  "t" #'leaner-ts-infoview-toggle-option
  "p" #'leaner-ts-infoview-pin
  "M-." #'leaner-ts--info-definition)

(define-derived-mode leaner-ts-infoview-mode special-mode "Lean Info"
  "Display Lean goals, terms and diagnostics with interactive subexpressions."
  (setq-local outline-regexp "\\*+ "
              imenu-create-index-function #'leaner-ts--info-index
              revert-buffer-function #'leaner-ts--info-revert)
  (outline-minor-mode 1)
  (visual-line-mode 1)
  (add-hook 'eldoc-documentation-functions #'leaner-ts--info-eldoc nil t)
  (eldoc-mode 1)
  (add-hook 'kill-buffer-hook #'leaner-ts--info-cleanup nil t))

;;;###autoload
(define-minor-mode leaner-ts-infoview-freeze-mode
  "Freeze automatic updates of this Lean infoview."
  :lighter " Frozen"
  (unless (derived-mode-p 'leaner-ts-infoview-mode)
    (setq leaner-ts-infoview-freeze-mode nil)
    (user-error "Freeze is available in a Lean infoview buffer"))
  (cl-incf leaner-ts--info-serial)
  (unless leaner-ts-infoview-freeze-mode (leaner-ts--info-refresh t)))

(defun leaner-ts--info-create (source pinned name)
  "Create an infoview for SOURCE with PINNED state and buffer NAME."
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'leaner-ts-infoview-mode) (leaner-ts-infoview-mode))
      (when leaner-ts--info-source (set-marker leaner-ts--info-source nil))
      (setq leaner-ts--info-source (copy-marker source)
            leaner-ts--info-pinned pinned)
      (unless (timerp leaner-ts--info-timer)
        (setq leaner-ts--info-timer
              (run-with-idle-timer leaner-ts-infoview-delay t #'leaner-ts--info-idle buffer)))
      (leaner-ts--info-refresh t))
    (display-buffer buffer)
    buffer))

;;;###autoload
(defun leaner-ts-infoview ()
  "Display automatically updated Lean goals for the current source buffer.
When the buffer has no Lean server, call `leaner-ts-infoview-start-function'."
  (interactive)
  (unless (derived-mode-p 'leaner-ts-mode)
    (user-error "This command requires a Lean source buffer"))
  (unless (run-hook-with-args-until-success 'leaner-ts-lsp-connection-functions)
    (funcall leaner-ts-infoview-start-function))
  (leaner-ts-lsp-current)
  (leaner-ts--info-create (point-marker) nil "*leaner-ts-info*"))

;;;###autoload
(defun leaner-ts-infoview-pin ()
  "Open an infoview pinned to the current Lean source location."
  (interactive)
  (unless (or (derived-mode-p 'leaner-ts-mode) (derived-mode-p 'leaner-ts-infoview-mode))
    (user-error "Pin a location from a Lean source or infoview buffer"))
  (let* ((source (if (derived-mode-p 'leaner-ts-infoview-mode)
                     leaner-ts--info-source (point-marker)))
         (buffer (marker-buffer source)))
    (unless buffer (user-error "The Lean source buffer has been closed"))
    (leaner-ts--info-create
     source t (generate-new-buffer-name
               (format "*leaner-ts-info: %s:%d*" (buffer-name buffer)
                       (with-current-buffer buffer (line-number-at-pos source)))))))

(defun leaner-ts--info-eldoc (callback &rest _)
  "Pass the hovered partial term's type and documentation to CALLBACK."
  (when-let* ((ref (get-text-property (point) 'leaner-ts-info))
              (session leaner-ts--info-session))
    (let ((buffer (current-buffer)))
      (leaner-ts--rpc-call
       session leaner-ts--info-position "Lean.Widget.InteractiveDiagnostics.infoToInteractive" ref
       (lambda (popup)
         (unwind-protect
             (when (and (buffer-live-p buffer)
                        (with-current-buffer buffer (eq session leaner-ts--info-session)))
               (funcall callback
                        (string-join
                         (delq nil (list (when (plist-get popup :type)
                                           (leaner-ts--tagged-text (plist-get popup :type)))
                                         (plist-get popup :doc))) "\n\n")))
           (leaner-ts--rpc-release-value session popup)))
       (lambda (error)
         (leaner-ts--info-rpc-error buffer error)
         (funcall callback nil)))
      t)))

(defun leaner-ts--info-rpc-error (buffer error)
  "Schedule a refresh of BUFFER when ERROR reports an expired RPC session."
  (when (and (buffer-live-p buffer) (leaner-ts-lsp-reconnect-error-p error))
    (with-current-buffer buffer (setq leaner-ts--info-last-key nil))))

(defun leaner-ts--info-definition (&optional button)
  "Visit the definition referenced by BUTTON or the term at point."
  (interactive)
  (let ((ref (if button (button-get button 'leaner-ts-info)
               (get-text-property (point) 'leaner-ts-info)))
        (session leaner-ts--info-session)
        (buffer (current-buffer)))
    (unless (and ref session) (user-error "There is no Lean term at point"))
    (leaner-ts--rpc-call
     session leaner-ts--info-position "Lean.Widget.getGoToLocation"
     (list :kind "definition" :info ref)
     (lambda (locations)
       (if (length> locations 0)
           (leaner-ts-lsp-visit-location (leaner-ts--session-connection session) (aref locations 0))
         (message "No definition location for this term")))
     (lambda (error)
       (leaner-ts--info-rpc-error buffer error)
       (message "Lean definition: %s" (plist-get error :message))))))

(defun leaner-ts--info-expand-trace (button)
  "Expand the lazy trace represented by BUTTON."
  (let ((buffer (current-buffer))
        (start (copy-marker (button-start button)))
        (end (copy-marker (button-end button) t))
        (session leaner-ts--info-session))
    (leaner-ts--rpc-call
     session leaner-ts--info-position "Lean.Widget.lazyTraceChildrenToInteractive"
     (button-get button 'leaner-ts-lazy)
     (lambda (children)
       (unwind-protect
           (when (and (buffer-live-p buffer)
                      (with-current-buffer buffer (eq session leaner-ts--info-session)))
             (with-current-buffer buffer
               (let ((inhibit-read-only t))
                 (save-excursion
                   (delete-region start end) (goto-char start)
                   (mapc #'leaner-ts--insert-tagged children)))))
         (set-marker start nil) (set-marker end nil)))
     (lambda (error)
       (leaner-ts--info-rpc-error buffer error)
       (set-marker start nil) (set-marker end nil)
       (message "Lean trace: %s" (plist-get error :message))))))

(defun leaner-ts--info-apply-edit (button)
  "Apply the source edit carried by BUTTON."
  (let* ((edit (button-get button 'leaner-ts-edit))
         (source (and leaner-ts--info-source (marker-buffer leaner-ts--info-source)))
         (range (plist-get edit :range)))
    (unless source (user-error "The Lean source buffer has been closed"))
    (with-current-buffer source
      (let ((start (leaner-ts-lsp-position-to-point (plist-get range :start)))
            (end (leaner-ts-lsp-position-to-point (plist-get range :end))))
        (save-excursion
          (goto-char start)
          (delete-region start end)
          (insert (plist-get edit :text)))))
    (when-let* ((window (get-buffer-window source)))
      (select-window window))))

(defun leaner-ts--info-visit-source (button)
  "Move to the source position of the message carried by BUTTON."
  (let ((source (and leaner-ts--info-source (marker-buffer leaner-ts--info-source)))
        (start (button-get button 'leaner-ts-source)))
    (unless source (user-error "The Lean source buffer has been closed"))
    (pop-to-buffer source)
    (goto-char (leaner-ts-lsp-position-to-point start))))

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
      (if (and leaner-ts--info-fetch-start (< (- (float-time) leaner-ts--info-fetch-start) 10))
          (setq leaner-ts--info-update-timer
                (run-with-timer leaner-ts-infoview-delay nil #'leaner-ts--info-update buffer))
        (setq leaner-ts--info-last-key nil)
        (if (and leaner-ts--info-source (marker-buffer leaner-ts--info-source))
            (leaner-ts--info-refresh nil t)
          (leaner-ts--info-idle buffer))))))

(defun leaner-ts--info-source-updated (source)
  "Refresh the infoviews of SOURCE after the server reported new results."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'leaner-ts-infoview-mode)
                 leaner-ts--info-source (eq (marker-buffer leaner-ts--info-source) source)
                 (not leaner-ts-infoview-freeze-mode))
        (when (timerp leaner-ts--info-update-timer) (cancel-timer leaner-ts--info-update-timer))
        (setq leaner-ts--info-update-timer
              (run-with-timer leaner-ts-infoview-delay nil #'leaner-ts--info-update buffer))))))

(add-hook 'leaner-ts-lsp-update-functions #'leaner-ts--info-source-updated)

(defun leaner-ts-eldoc-goal (callback &rest _)
  "Pass a one-line goal at the source position to CALLBACK."
  (let ((connection (leaner-ts-lsp-current))
        (position (leaner-ts-lsp-position)))
    (leaner-ts-lsp-request-async
     connection :$/lean/plainGoal position
     (lambda (goal)
       (funcall callback (car (split-string (or (plist-get goal :rendered) "") "\n" t))))
     (lambda (_error) (funcall callback nil)))
    t))

(provide 'leaner-ts-infoview)

;;; leaner-ts-infoview.el ends here
