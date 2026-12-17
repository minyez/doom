;;; markdown-math-labels.el --- Complete and visit Markdown equations -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: text, convenience

;;; Commentary:

;; Put this file on load-path and add the following to your init file:
;;   (autoload 'markdown-math-labels-mode "markdown-math-labels" nil t)
;; Run M-x markdown-math-labels-mode in a markdown-mode, gfm-mode or
;; markdown-ts-mode buffer.  No preview engine or completion UI is required.
;;
;;   MyST     $$ ... $$ (energy)        {eq}`energy`
;;            {math} directive with :label: energy
;;   Quarto   $$ ... $$ {#eq-energy}    @eq-energy
;;   LaTeX    $$ ... \label{eq:E} $$    \eqref{eq:E} or \ref{eq:E}
;;
;; Use completion-at-point within a reference and xref-find-references
;; to find a label's uses.  RET (in normal state with Evil) jumps to
;; the start of the label's line by default.  Set
;; markdown-math-labels-jump-to-label-column to t to land on the label.
;; Each syntax has its own labels in the current buffer.  Write displays
;; at the top level.  TeX labels also work inside \[...\] and common
;; equation environments such as equation, align and gather.

;;; Code:

(require 'cl-lib)
(require 'xref)

(declare-function evil-set-command-property "ext:evil-common")
(declare-function markdown-code-block-at-point-p "ext:markdown-mode" (&optional pos))
(declare-function markdown-inline-code-at-point-p "ext:markdown-mode" (&optional pos))
(declare-function markdown-in-comment-p "ext:markdown-mode" (&optional pos))
(declare-function treesit-update-ranges "treesit")
(declare-function treesit-node-on "treesit")
(declare-function treesit-parent-until "treesit")

(defgroup markdown-math-labels nil
  "Completion and navigation for Markdown equation labels."
  :group 'text
  :prefix "markdown-math-labels-")

(defcustom markdown-math-labels-jump-to-label-column nil
  "If non-nil, RET jumps to the first character of the label name.
If nil, RET jumps to the beginning of the line, before any indentation.
This option affects only `markdown-math-labels-follow-reference'."
  :type 'boolean
  :group 'markdown-math-labels)

(cl-defstruct (markdown-math-labels--entry
               (:constructor markdown-math-labels--entry
                             (kind role name beg end start stop)))
  ;; BEG..END spans the label.  START..STOP includes its markup.
  kind role name beg end start stop)

(defvar-local markdown-math-labels--cache nil
  "Pair of buffer modification tick and equation entries in source order.")

(defun markdown-math-labels--literal-p (pos)
  "Return non-nil if POS is in code, metadata or an HTML comment.
For MyST roles, check the opening brace, not the quoted label."
  (save-match-data
    (if (derived-mode-p 'markdown-ts-mode)
        (or (treesit-parent-until
             (treesit-node-on pos (1+ pos) 'markdown)
             (rx bos (or "fenced_code_block" "indented_code_block" "html_block"
                         "minus_metadata" "plus_metadata") eos) t)
            (treesit-parent-until
             (treesit-node-on pos (1+ pos))
             (rx bos (or "code_span" "html_tag" "html_comment") eos) t))
      (or (markdown-code-block-at-point-p pos)
          (markdown-in-comment-p pos)
          (markdown-inline-code-at-point-p pos)))))

(defconst markdown-math-labels--tex-ref
  (rx "\\" (? "eq") "ref" (* blank) "{"))

(defconst markdown-math-labels--reference
  (rx (or "{eq}`" (seq "@" (any "eE") "q-")
          (regexp markdown-math-labels--tex-ref))))

(defconst markdown-math-labels--token
  (rx (or (seq bol (repeat 0 3 " ")
               (group (or (>= 3 "`") (>= 3 "~") (>= 3 ":")
                          "<!--" "$$" "\\["
                          (seq "\\begin{"
                               (group (or "equation" "align" "alignat" "flalign"
                                          "gather" "multline" "eqnarray" "displaymath")
                                      (? "*"))
                               "}"))))
          (regexp markdown-math-labels--reference))))

(defconst markdown-math-labels--tex-token
  (rx (or "\\\\" "\\%" (seq "%" (* nonl))
          (group (seq "\\label" (* space) "{"))
          (group (regexp markdown-math-labels--tex-ref)))))

(defun markdown-math-labels--read-ref (start limit)
  "Read a reference after its opener at START, up to LIMIT.
Keep unfinished references for completion, but not for Xref."
  (let* ((prefix (char-after start))
         (kind (pcase prefix (?{ 'myst) (?@ 'quarto) (_ 'tex)))
         (beg (if (eq kind 'quarto) (1+ start) (point)))
         (close (pcase kind ('myst ?`) ('tex ?})))
         (end (if close
                  (progn (skip-chars-forward "^ \t\r\n{}`" limit) (point))
                ;; A sentence-ending period or colon is not part of the ID.
                (when (looking-at (rx (* (or alnum "_" "-"))
                                      (* (seq (any ".:") (+ (or alnum "_" "-"))))))
                  (goto-char (min limit (match-end 0))))
                (point)))
         (complete (if close (eq close (char-after)) (> end (+ beg 3)))))
    (when (and close complete) (forward-char))
    (markdown-math-labels--entry
     kind (if complete 'reference 'partial)
     (if (eq kind 'quarto)
         (concat "eq-" (buffer-substring-no-properties (+ beg 3) end))
       (buffer-substring-no-properties beg end))
     beg end start (point))))

(defun markdown-math-labels--definition (kind start)
  "Build a definition for KIND at START from the first match group."
  (let ((name (match-string-no-properties 1)))
    (markdown-math-labels--entry
     kind 'definition
     (if (eq kind 'myst) (replace-regexp-in-string "[ \t]+" "-" name) name)
     (match-beginning 1) (match-end 1) start (match-end 0))))

(defun markdown-math-labels--tex (beg end)
  "Collect TeX labels and references between BEG and END, in reverse order."
  (save-excursion
    (goto-char beg)
    (let (entries)
      (while (re-search-forward markdown-math-labels--tex-token end t)
        (let ((start (match-beginning 0)))
          (cond
           ((match-beginning 1)
            (when (and (looking-at (rx (group (+ (not (any "{} \t\r\n")))) "}"))
                       (<= (match-end 0) end))
              (push (markdown-math-labels--definition 'tex start) entries)
              (goto-char (match-end 0))))
           ((match-beginning 2)
            (push (markdown-math-labels--read-ref start end) entries)))))
      entries)))

(defun markdown-math-labels--suffix ()
  "Read a MyST or Quarto label immediately after closing dollars."
  (skip-chars-forward " \t")
  (cond
   ((looking-at (rx "(" (group (+ (not (any "()$\n")))) ")"
                    (zero-or-more blank) eol))
    (markdown-math-labels--definition 'myst (point)))
   ((looking-at (rx "{#" (group "eq-" (+ (or alnum (any "_.:-")))) "}"))
    (markdown-math-labels--definition 'quarto (point)))))

(defun markdown-math-labels--closing (close)
  "Find an unescaped CLOSE before the next code fence."
  (save-excursion
    (catch 'end
      (while (re-search-forward
              (rx (or "\\\\" "\\%" "\\$" (seq "%" (* nonl))
                      (group (seq bol (repeat 0 3 " ") (or "```" "~~~")))
                      (group (literal close)))) nil t)
        (cond
         ((match-beginning 1) (throw 'end nil))
         ((match-beginning 2)
          (let ((pos (match-beginning 2)))
            ;; Don't consume a new display if the previous one is unfinished.
            (if (and (equal close "$$")
                     (not (looking-at-p (rx (* blank) (or "(" "{#eq-"))))
                     (looking-back (rx bol (* blank) "\n" (* blank) "$$")
                                   (line-beginning-position 0)))
                (throw 'end nil)
              (throw 'end pos)))))))))

(defun markdown-math-labels--display (opener env)
  "Read a display after OPENER, with optional LaTeX environment ENV.
Return its entries in reverse source order."
  (let* ((beg (point))
         (close (cond (env (concat "\\end{" env "}"))
                      ((equal opener "\\[") "\\]")
                      (t "$$")))
         (end (markdown-math-labels--closing close)))
    (when end
      (goto-char (+ end (length close)))
      (let ((entries (markdown-math-labels--tex beg end))
            (suffix (and (equal close "$$") (markdown-math-labels--suffix))))
        (if suffix (cons suffix entries) entries)))))

(defun markdown-math-labels--fence (fence)
  "Skip a fenced example or read a MyST math directive after FENCE."
  (let* ((math (looking-at-p (rx (* blank) "{math}" (* blank) eol)))
         (beg (line-beginning-position 2))
         (closing (concat "^ \\{0,3\\}" (regexp-quote fence)
                          (substring fence 0 1) "*[ \t]*$")))
    (goto-char beg)
    (when (and (re-search-forward closing nil 'move) math)
      (let ((end (match-beginning 0)) label)
        (save-excursion
          (goto-char beg)
          (when (re-search-forward
                 (rx bol (* blank) ":label:" (+ blank) (group (+ (not space))))
                 end t)
            (setq label (markdown-math-labels--definition 'myst (match-beginning 0)))))
        (nconc (markdown-math-labels--tex beg end) (and label (list label)))))))

(defun markdown-math-labels--escaped-p (start)
  "Check for escaped markup or an email address at START."
  (save-excursion
    (goto-char start)
    (or (and (eq (char-after) ?@)
             (looking-back "[A-Za-z0-9_@]" (max (point-min) (1- start))))
        (cl-oddp (skip-chars-backward "\\\\")))))

(defun markdown-math-labels--scan ()
  "Parse top-level displays and references in the current Markdown buffer."
  (save-match-data
    (save-excursion
      (save-restriction
        (widen)
        (if (derived-mode-p 'markdown-ts-mode)
            (treesit-update-ranges)
          (syntax-propertize (point-max)))
        (goto-char (point-min))
        (let ((case-fold-search nil) entries)
          (when (looking-at (rx (group (or "---" "+++")) (* blank) eol))
            (let ((fence (match-string-no-properties 1)))
              (forward-line)
              (re-search-forward (rx bol (literal fence) (* blank) eol) nil t)))
          (while (re-search-forward markdown-math-labels--token nil t)
            (let ((start (or (match-beginning 1) (match-beginning 0)))
                  (opener (match-string-no-properties 1))
                  (env (match-string-no-properties 2)))
              (cond
               ((equal opener "<!--")
                (search-forward "-->" nil 'move))
               ((and opener (eq (char-after start) ?:)
                     (not (looking-at-p (rx (* blank) "{math}" (* blank) eol))))
                ;; Other colon directives can contain equations.
                nil)
               ((and opener (memq (char-after start) '(?` ?~ ?:)))
                (setq entries (nconc (markdown-math-labels--fence opener) entries)))
               ((or (markdown-math-labels--escaped-p start)
                    (markdown-math-labels--literal-p start)))
               (opener
                (setq entries (nconc (markdown-math-labels--display opener env)
                                     entries)))
               (t (push (markdown-math-labels--read-ref start (line-end-position))
                        entries)))))
          (nreverse entries))))))

(defun markdown-math-labels--entries ()
  "Return the current buffer's equation index, rebuilding it on demand."
  (unless (eq (car markdown-math-labels--cache) (buffer-chars-modified-tick))
    (setq markdown-math-labels--cache
          (cons (buffer-chars-modified-tick) (markdown-math-labels--scan))))
  (cdr markdown-math-labels--cache))

(defun markdown-math-labels--definitions (kind &optional capitalize)
  "Get distinct labels and positions for KIND, in source order.
CAPITALIZE preserves the initial uppercase E in Quarto references."
  (let ((seen (make-hash-table :test #'equal)) labels)
    (dolist (entry (markdown-math-labels--entries))
      (when (and (eq (markdown-math-labels--entry-kind entry) kind)
                 (eq (markdown-math-labels--entry-role entry) 'definition))
        (let ((name (markdown-math-labels--entry-name entry)))
          (unless (gethash name seen)
            (puthash name t seen)
            (push (cons (if capitalize (concat "E" (substring name 1)) name)
                        (markdown-math-labels--entry-beg entry))
                  labels)))))
    (nreverse labels)))

(defun markdown-math-labels-capf ()
  "Complete a Markdown equation reference at point."
  (save-match-data
    (save-excursion
      (let ((case-fold-search nil) (pos (point)))
        ;; Ordinary typing should not trigger a buffer scan.
        (when (re-search-backward
               (rx (regexp markdown-math-labels--reference)
                   (* (not (any " \t\n{}`"))) point)
               (line-beginning-position) t)
          (let* ((entry (cl-find (point) (markdown-math-labels--entries)
                                 :key #'markdown-math-labels--entry-start))
                 (labels (and entry
                              (not (eq (markdown-math-labels--entry-role entry) 'definition))
                              (<= pos (markdown-math-labels--entry-end entry))
                              (markdown-math-labels--definitions
                               (markdown-math-labels--entry-kind entry)
                               (looking-at-p "@Eq-"))))
                 (buffer (current-buffer)))
            (when labels
              (list (markdown-math-labels--entry-beg entry)
                    (markdown-math-labels--entry-end entry) labels
                    :exclusive 'no :company-prefix-length t
                    :annotation-function
                    (lambda (name)
                      (when-let* ((p (cdr (assoc name labels)))
                                  ((buffer-live-p buffer)))
                        (with-current-buffer buffer
                          (format "  L%d" (line-number-at-pos p t)))))))))))))

(defun markdown-math-labels--matches (kind role id)
  "Return all occurrences of ID with KIND and ROLE in source order."
  (cl-loop for entry in (markdown-math-labels--entries)
           when (and (eq kind (markdown-math-labels--entry-kind entry))
                     (eq role (markdown-math-labels--entry-role entry))
                     (equal id (markdown-math-labels--entry-name entry)))
           collect entry))

(defun markdown-math-labels-xref-backend ()
  "Return the equation at point as the Xref backend, or nil elsewhere."
  ;; Only claim local equations.  In particular, a TeX \\ref may point
  ;; to a section or figure handled by another backend.
  (cl-loop for entry in (markdown-math-labels--entries)
           for role = (markdown-math-labels--entry-role entry)
           when (and (<= (markdown-math-labels--entry-start entry) (point)
                         (markdown-math-labels--entry-stop entry))
                     (or (eq role 'definition)
                         (and (eq role 'reference)
                              (markdown-math-labels--matches
                               (markdown-math-labels--entry-kind entry)
                               'definition (markdown-math-labels--entry-name entry)))))
           return entry))

(cl-defmethod xref-backend-identifier-at-point ((entry markdown-math-labels--entry))
  (markdown-math-labels--entry-name entry))

(cl-defmethod xref-backend-identifier-completion-table ((entry markdown-math-labels--entry))
  (markdown-math-labels--definitions (markdown-math-labels--entry-kind entry)))

(cl-defmethod xref-backend-identifier-completion-ignore-case
  ((_entry markdown-math-labels--entry))
  nil)

(defun markdown-math-labels--xrefs (kind role id)
  "Return Xref results for ID of KIND and ROLE, including duplicates."
  (save-excursion
    (save-restriction
      (widen)
      (cl-loop with previous-end = nil
               for (entry next) on (markdown-math-labels--matches kind role id)
               for beg = (markdown-math-labels--entry-beg entry)
               for end = (markdown-math-labels--entry-end entry)
               for loc = (xref-make-buffer-location (current-buffer) beg)
               do (goto-char beg)
               ;; Xref joins summaries on the same line when locations
               ;; supply line numbers.  Older versions use one row per hit.
               collect
               (let* ((line (xref-location-line loc))
                      (from (max (or previous-end 0) (line-beginning-position)))
                      (to (if (and line next
                                   (<= (markdown-math-labels--entry-beg next)
                                       (line-end-position)))
                              end (line-end-position)))
                      (summary (buffer-substring-no-properties from to)))
                 (add-face-text-property (- beg from) (- end from) 'xref-match t summary)
                 (setq previous-end (and line end))
                 (xref-make-match summary loc (- end beg)))))))

(cl-defmethod xref-backend-definitions ((entry markdown-math-labels--entry) id)
  (markdown-math-labels--xrefs (markdown-math-labels--entry-kind entry) 'definition id))

(cl-defmethod xref-backend-references ((entry markdown-math-labels--entry) id)
  (markdown-math-labels--xrefs (markdown-math-labels--entry-kind entry) 'reference id))

(defun markdown-math-labels--reference-at-point ()
  "Return the name of the local equation referenced at point."
  (when-let* ((entry (markdown-math-labels-xref-backend)))
    (and (eq (markdown-math-labels--entry-role entry) 'reference)
         ;; Xref also accepts point just after the reference.
         (< (point) (markdown-math-labels--entry-stop entry))
         (markdown-math-labels--entry-name entry))))

(defun markdown-math-labels-follow-reference ()
  "Jump to the definition of the equation referenced at point.
See `markdown-math-labels-jump-to-label-column' for the target column."
  (interactive)
  ;; Let Xref highlight the label before moving point to the line start.
  (let ((xref-after-jump-hook
         (if markdown-math-labels-jump-to-label-column
             xref-after-jump-hook
           (append xref-after-jump-hook '(beginning-of-line)))))
    (xref-find-definitions
     (or (markdown-math-labels--reference-at-point)
         (user-error "No local equation reference at point")))))

(with-eval-after-load 'evil
  (evil-set-command-property 'markdown-math-labels-follow-reference :jump t))

(defun markdown-math-labels--return-binding (command)
  "Use COMMAND on a local equation reference and leave RET alone elsewhere."
  (and (or (not (bound-and-true-p evil-local-mode))
           (eq (bound-and-true-p evil-state) 'normal))
       ;; Avoid rebuilding the index on ordinary newlines.
       (string-match-p markdown-math-labels--reference
                       (buffer-substring-no-properties
                        (line-beginning-position) (line-end-position)))
       (markdown-math-labels--reference-at-point)
       command))

;;;###autoload
(define-minor-mode markdown-math-labels-mode
  "Complete and navigate equation labels in the current Markdown buffer.
Press RET on a reference to visit its definition.
With Evil, this binding applies only in normal state.
See `markdown-math-labels-jump-to-label-column' for the target column.
Use `completion-at-point', `xref-find-definitions' and `xref-find-references'."
  :lighter " EqRef"
  :keymap (let ((follow '(menu-item "Follow equation reference"
                          markdown-math-labels-follow-reference
                          :filter markdown-math-labels--return-binding)))
            ;; Evil's motion map takes precedence over minor mode bindings.
            (define-keymap "RET" follow "<remap> <evil-ret>" follow))
  (cond
   ((not markdown-math-labels-mode)
    (remove-hook 'completion-at-point-functions #'markdown-math-labels-capf t)
    (remove-hook 'xref-backend-functions #'markdown-math-labels-xref-backend t)
    (setq markdown-math-labels--cache nil))
   ((derived-mode-p 'markdown-ts-mode 'markdown-mode)
    (add-hook 'completion-at-point-functions #'markdown-math-labels-capf -50 t)
    (add-hook 'xref-backend-functions #'markdown-math-labels-xref-backend -50 t))
   (t (setq markdown-math-labels-mode nil)
      (user-error "Use this mode in a Markdown buffer"))))

(provide 'markdown-math-labels)
;;; markdown-math-labels.el ends here
