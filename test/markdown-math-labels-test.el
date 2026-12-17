;;; markdown-math-labels-test.el --- Equation completion and navigation tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'markdown-math-labels)

(declare-function treesit-ready-p "treesit")
(declare-function evil-local-mode "ext:evil-core")
(declare-function evil-normal-state "ext:evil-states")
(declare-function evil-insert-state "ext:evil-states")

(defconst markdown-math-labels-test--modes
  (append (when (require 'markdown-mode nil t) '(markdown-mode gfm-mode))
          (when (and (require 'markdown-ts-mode nil t)
                     (treesit-ready-p 'markdown t)
                     (treesit-ready-p 'markdown-inline t))
            '(markdown-ts-mode))))

(defmacro markdown-math-labels-test--with (text &rest body)
  "Run BODY for each installed Markdown mode on TEXT."
  (declare (indent 1))
  `(progn
     (should markdown-math-labels-test--modes)
     (dolist (mode markdown-math-labels-test--modes)
       (ert-info ((symbol-name mode))
         (with-temp-buffer
           (insert ,text)
           (funcall mode)
           (markdown-math-labels-mode 1)
           (goto-char (point-min))
           ,@body)))))

(defconst markdown-math-labels-test--sample
  "$$
a=b
$$ (four-center-eri)

```{math}
:label: pair-density
x=y
```

$$ a=b $$ {#eq-four-center}

\\begin{align}
a &= b \\label{eq:one} \\\\
b &= c \\label{eq:two}
\\end{align}

$$x\\label{eq:three}$$

\\[ y \\label{eq:four} \\]

")

(defun markdown-math-labels-test--at (text)
  "Append TEXT, leaving point at its | placeholder."
  (goto-char (point-max))
  (insert text)
  (search-backward "|")
  (delete-char 1))

(defun markdown-math-labels-test--candidates (text)
  "Get the completion table at | in TEXT without changing the fixture."
  (let ((end (point-max)))
    (unwind-protect
        (progn
          (markdown-math-labels-test--at text)
          (when-let* ((capf (markdown-math-labels-capf)))
            (all-completions "" (nth 2 capf))))
      (delete-region end (point-max)))))

(ert-deftest markdown-math-labels-completion-contexts ()
  (markdown-math-labels-test--with markdown-math-labels-test--sample
    (dolist (text '("See {eq}`|`." "See {eq}`fo|" "{eq}`pa|ir-density`"))
      (should (equal (markdown-math-labels-test--candidates text)
                     '("four-center-eri" "pair-density"))))
    (dolist (text '("@eq-|" "See [@eq-four|]."))
      (should (equal (markdown-math-labels-test--candidates text)
                     '("eq-four-center"))))
    (dolist (text '("\\eqref{|}" "\\eqref{eq:|" "\\ref{eq:|}"))
      (should (equal (markdown-math-labels-test--candidates text)
                     '("eq:one" "eq:two" "eq:three" "eq:four"))))
    (markdown-math-labels-test--at "See {eq}`four|`")
    (let ((ann (plist-get (nthcdr 3 (markdown-math-labels-capf)) :annotation-function)))
      (should (equal (funcall ann "four-center-eri") "  L3")))))

(ert-deftest markdown-math-labels-emacs-completion-at-point ()
  (markdown-math-labels-test--with markdown-math-labels-test--sample
    (dolist (pair '(("See {eq}`four-|`." . "See {eq}`four-center-eri`.")
                    ("(@eq-fou|)." . "(@eq-four-center).")
                    ("@Eq-fou|." . "@Eq-four-center.")
                    ("\\eqref{eq:on|}." . "\\eqref{eq:one}.")
                    ("\\ref{eq:thr|}" . "\\ref{eq:three}")))
      (markdown-math-labels-test--at (car pair))
      (completion-at-point)
      (should (string-suffix-p (cdr pair) (buffer-string)))
      (goto-char (point-max))
      (insert "\n\n"))))

(ert-deftest markdown-math-labels-no-completion-in-literals ()
  (markdown-math-labels-test--with markdown-math-labels-test--sample
    (dolist (text '("ordinary |" "\\label{eq:|}" "See {cite}`fo|`" "see @fig-|"
                    "author@eq-|" "\\@eq-|" "\\{eq}`fo|`" "\\\\eqref{eq:|}"
                    "`` {eq}`fo|` ``" "`\\ref{eq:|}`" "`@eq-f|`"
                    "<!-- {eq}`fo|` -->" "text <!-- @eq-f| --> text"
                    "    \\ref{eq:|}" "```md\n{eq}`fo|`\n```"
                    "~~~\n@eq-f|\n~~~" "$$ a=b % \\ref{eq:|}\n$$"))
      (ert-info (text) (should-not (markdown-math-labels-test--candidates text))))))

(ert-deftest markdown-math-labels-literal-and-escaped-definitions ()
  (markdown-math-labels-test--with
      "---
title: @eq-ignore
---

<!--
$$ x $$ (comment)
```{math}
:label: commented-directive
```
-->

````markdown
```{math}
:label: example
x
```
$$x\\label{bad}$$ {#eq-bad}
\\ref{bad}
````

    $$ x $$ (indented)

\\label{outside}
$$
x % \\label{comment} $$
\\\\label{escaped}
\\% \\label{kept}
$$ (real)

:::{math}
:label: colon
x \\label{also-kept}
:::

$$ y $$ {#fig-not-an-equation}
"
    (should (equal (mapcar #'markdown-math-labels--entry-name
                           (markdown-math-labels--entries))
                   '("kept" "real" "colon" "also-kept")))))

(defun markdown-math-labels-test--positions (xrefs)
  (mapcar (lambda (item)
            (let ((marker (xref-location-marker (xref-item-location item))))
              (should (eq (marker-buffer marker) (current-buffer)))
              (marker-position marker)))
          xrefs))

(ert-deftest markdown-math-labels-xref-both-directions ()
  (markdown-math-labels-test--with
      (concat markdown-math-labels-test--sample
              "See {eq}`four-center-eri`, @eq-four-center. \\eqref{eq:two}.\n"
              "See {eq}`pair-density` and \\ref{eq:one}.\n")
    (dolist (name '("four-center-eri" "pair-density" "eq-four-center" "eq:two" "eq:one"))
      (goto-char (point-min))
      (let* ((def (- (search-forward name) (length name)))
             (ref (- (search-forward name) (length name)))
             (backend (xref-find-backend)))
        (should (equal name (xref-backend-identifier-at-point backend)))
        (should (equal (markdown-math-labels-test--positions
                        (xref-backend-definitions backend name))
                       (list def)))
        (goto-char def)
        (setq backend (xref-find-backend))
        (should (equal name (xref-backend-identifier-at-point backend)))
        (should (test-completion name (xref-backend-identifier-completion-table backend)))
        (should (equal (markdown-math-labels-test--positions
                        (xref-backend-references backend name))
                       (list ref)))))))

(ert-deftest markdown-math-labels-return-follows-reference ()
  (markdown-math-labels-test--with
      "$$\na=b\n  $$ (eri-ri-general)\n\nSee {eq}`eri-ri-general`."
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (let* ((history (cons nil nil))
             (xref-history-storage (lambda () history))
             (line-start (search-forward "a=b\n"))
             (label-start (search-forward "("))
             (origin (search-forward "{eq}`eri-ri")))
        (should-not (local-variable-p 'markdown-math-labels-jump-to-label-column))
        (dolist (exact '(nil t))
          (let ((markdown-math-labels-jump-to-label-column exact))
            (execute-kbd-macro (kbd "RET"))
            (should (= (point) (if exact label-start line-start)))
            (xref-go-back)
            (should (= (point) origin))))
        (xref-find-definitions "eri-ri-general")
        (should (= (point) label-start))))))

(ert-deftest markdown-math-labels-return-contexts ()
  (markdown-math-labels-test--with markdown-math-labels-test--sample
    (markdown-math-labels-mode -1)
    (let ((default (key-binding (kbd "RET"))))
      (markdown-math-labels-mode 1)
      (dolist (text '("ord|inary" "{eq}`pair-density`|." "{eq}`mis|sing`"
                      "`@eq-fo|ur-center`" "$$ x $$ (la|bel)" "{eq}`four|"))
        (let ((end (point-max)))
          (markdown-math-labels-test--at text)
          (ert-info (text) (should (eq (key-binding (kbd "RET")) default)))
          (delete-region end (point-max))))
      (dolist (text '("|{eq}`pair-density`" "{eq}`four-center-eri|`"
                      "@eq-fo|ur-center" "\\ref{eq:|one}" "\\eqref{eq:|two}"))
        (markdown-math-labels-test--at (concat "\n" text))
        (ert-info (text)
          (should (eq (key-binding (kbd "RET")) 'markdown-math-labels-follow-reference))))
      (markdown-math-labels-mode -1)
      (should (eq (key-binding (kbd "RET")) default)))))

(ert-deftest markdown-math-labels-return-in-evil ()
  (skip-unless (require 'evil nil t))
  (markdown-math-labels-test--with markdown-math-labels-test--sample
    (evil-local-mode 1)
    (evil-normal-state)
    (should (eq (key-binding (kbd "RET")) 'evil-ret))
    (markdown-math-labels-test--at "{eq}`pair-|density`")
    (should (eq (key-binding (kbd "RET")) 'markdown-math-labels-follow-reference))
    (evil-insert-state)
    (let ((binding (key-binding (kbd "RET"))))
      (markdown-math-labels-mode -1)
      (should (eq (key-binding (kbd "RET")) binding)))))

(ert-deftest markdown-math-labels-namespaces-and-duplicates ()
  (markdown-math-labels-test--with
      "$$ a \\label{eq-same} $$ (eq-same)
$$ b $$ {#eq-same}
$$ c $$ (eq-same)

{eq}`eq-same`, {eq}`eq-same`. @eq-same, \\ref{eq-same}.
`@eq-same`, `\\ref{eq-same}`.

"
    (should (equal (markdown-math-labels-test--candidates "{eq}`|`") '("eq-same")))
    (dolist (item '(("{eq}`" 2 2) ("@eq-" 1 1) ("\\ref{" 1 1)))
      (goto-char (point-min))
      (search-forward (car item))
      (let ((backend (xref-find-backend)))
        (should (equal "eq-same" (xref-backend-identifier-at-point backend)))
        (should (= (nth 1 item) (length (xref-backend-definitions backend "eq-same"))))
        (should (= (nth 2 item) (length (xref-backend-references backend "eq-same"))))))))

(ert-deftest markdown-math-labels-interrupted-display ()
  (markdown-math-labels-test--with
      "$$\nunclosed \\label{unfinished}\n\n$$\nx=y\n$$ (good)\n\n$$ x $$ {#eq-ok}\n"
    (should (equal (mapcar #'markdown-math-labels--entry-name
                           (markdown-math-labels--entries))
                   '("good" "eq-ok")))))

(ert-deftest markdown-math-labels-quarto-and-xref-summaries ()
  (markdown-math-labels-test--with
      "@Eq-pair and [@eq-pair].\n\n$$x=y$$ {#eq-pair}"
    (let* ((backend (xref-find-backend))
           (id (xref-backend-identifier-at-point backend))
           (refs (xref-backend-references backend id)))
      (should (equal id "eq-pair"))
      (should (equal (markdown-math-labels-test--positions refs) '(2 16)))
      (let ((summaries (mapcar #'xref-item-summary refs)))
        (if (xref-location-line (xref-item-location (car refs)))
            (should (equal (apply #'concat summaries) "@Eq-pair and [@eq-pair]."))
          (should (equal summaries '("@Eq-pair and [@eq-pair]."
                                     "@Eq-pair and [@eq-pair]."))))))))

(ert-deftest markdown-math-labels-other-xref-backends ()
  (markdown-math-labels-test--with
      "$$x\\label{eq:x}$$\n\n\\ref{fig:foo} and \\ref{eq:x}"
    (add-hook 'xref-backend-functions (lambda () 'other) nil t)
    (search-forward "fig:foo")
    (should (eq (xref-find-backend) 'other))
    (search-forward "eq:x")
    (should (equal (xref-backend-identifier-at-point (xref-find-backend)) "eq:x"))
    (markdown-math-labels-mode -1)
    (should (eq (xref-find-backend) 'other))))

(ert-deftest markdown-math-labels-edits-and-narrowing ()
  (markdown-math-labels-test--with "$$ a $$ (old)\n\nSee {eq}`old`."
    (let ((old (markdown-math-labels--entries)))
      (should (eq old (markdown-math-labels--entries)))
      (search-forward "old")
      (replace-match "new-name")
      (should-not (eq old (markdown-math-labels--entries))))
    (forward-line 2)
    (narrow-to-region (point) (point-max))
    (let ((beg (point-min)))
      (should (equal (markdown-math-labels-test--candidates "\n{eq}`new|`") '("new-name")))
      (should (= beg (point-min))))))

(ert-deftest markdown-math-labels-mode-local-and-reversible ()
  (markdown-math-labels-test--with "ordinary text\n"
    (markdown-math-labels-mode 1)
    (should-not (markdown-math-labels-capf))
    (should-not markdown-math-labels--cache)
    (should-not (markdown-math-labels-xref-backend))
    (should (memq #'markdown-math-labels-capf completion-at-point-functions))
    (should (memq #'markdown-math-labels-xref-backend xref-backend-functions))
    (markdown-math-labels-mode -1)
    (should-not (memq #'markdown-math-labels-capf completion-at-point-functions))
    (should-not (memq #'markdown-math-labels-xref-backend xref-backend-functions))
    (should-not markdown-math-labels--cache))
  (with-temp-buffer
    (should-error (markdown-math-labels-mode 1) :type 'user-error)
    (should-not markdown-math-labels-mode)))

;;; markdown-math-labels-test.el ends here
