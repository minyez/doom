;;; config.el -*- lexical-binding: t; -*-

(setq user-full-name "Min-Ye Zhang"
      user-mail-address "minyez.physchem@gmail.com")

;; File-local variables are checked before ox-latex may be loaded.
(put 'org-latex-hyperref-template 'safe-local-variable #'string-or-null-p)

; (add-to-list 'load-path (concat doom-user-dir "lisp"))

; debug and profiling with environment variable EMACS_PROF non-nil
(if (getenv "EMACS_PROF")
    (setq use-package-verbose t
          use-package-expand-minimally nil
          use-package-compute-statistics t)
  (setq use-package-verbose nil
        use-package-expand-minimally t))

(setq confirm-kill-emacs nil)     ; do not ask if I would like to go

;; ================================================
;; Personal variables
;; ================================================
(defvar my/org-dir
  (expand-file-name "org-roam/" "~/Library/CloudStorage/Dropbox")
  "org directory")

(defvar my/org-roam-inbox
  (expand-file-name my/org-dir)
  "Location where usual org-roam-capture goes")

(defvar my/read-note-dir
  (expand-file-name "Review/" (concat my/org-dir))
  "Directory for reading notes")

(defvar my/bibtex-file
  (expand-file-name "etc/bibliography.bib" my/org-dir)
  "All-in-one bibtex file for references")

(defvar my/literature-note-dir
  (expand-file-name "Paper/" my/org-dir)
  "Directory to store the notes of literature for my research")

(defvar my/talk-note-dir
  (expand-file-name "Talk/" my/org-dir)
  "Directory to store the notes of talks, conferences")

(defvar my/jekyll-root-directory "~/blogs/minyez.github.io_chirpy/"
  "Jekyll root directory")

(require 's) ;; for joining strings

(defvar my/org-latex-classes-common-header-passoptions
  (s-join "\n"
    '("\\PassOptionsToPackage{dvipsnames,x11names,table}{xcolor}"
      "\\PassOptionsToPackage{colorlinks=true,linkcolor=,filecolor=Red,citecolor=Green,urlcolor=Gray,pdfborder={0 0 0},breaklinks=true,linktoc=all}{hyperref}"))
  "PassOptions setting before document class, included in org-latex-classes for exporting org to latex")
; urlcolor=Rhodamine too bright
; urlcolor=Gray

(defvar my/org-latex-classes-common-header-after-default-pkgs
  (s-join "\n"
    '("% redefine quote environment - blockquote from eisvogel"
      "\\definecolor{bg}{rgb}{0.95,0.95,0.95}"
      "\\definecolor{bq-border}{RGB}{0, 63, 126}"
      "\\newmdenv[rightline=false,bottomline=false,topline=false,linewidth=3pt,backgroundcolor=bg,%"
      "           linecolor=bq-border,skipabove=\\parskip]{customblockquote}"
      "\\renewenvironment{quote}{\\begin{customblockquote}\\itshape\\list{}{\\rightmargin=6pt\\leftmargin=6pt}%"
      "\\item\\relax\\ignorespaces}{\\unskip\\unskip\\endlist\\end{customblockquote}}"
      "\\let\\Oldtextbullet\\textbullet"
      "\\renewcommand{\\textbullet}{\\textcolor{bq-border}{\\Oldtextbullet}}"
      "% compact itemize by paralist packages"
      "\\usepackage{paralist}"
      "\\let\\itemize\\compactitem"
      "\\let\\description\\compactdesc"
      "\\let\\enumerate\\compactenum"
      ))
  "Headers after default packages setting, included in org-latex-classes for exporting org to latex")
;; ================================================
;; Key bindings
;;
;; - Extra binding map
;; - key-chord
;; ================================================
(map! :leader
      (:prefix-map ("e" . "extra-my")
        (:prefix-map ("D" . "drill")
          :desc "org-drill"          "d"   #'org-drill
          :desc "org-drill-resume"   "r"   #'org-drill-resume)
        (:prefix-map ("d" . "download")
          :desc "Rename"                    "r"   #'org-download-rename-at-point
          :desc "Image from clipboard"      "p"   #'org-download-clipboard
          :desc "Download from kill URL"    "d"   #'org-download-yank)
        (:prefix-map ("i" . "input")
          :desc "Chinese (Pyim)"            "c"  '(lambda () (interactive) (set-input-method "pyim"))
          :desc "Japanese"                  "j"  '(lambda () (interactive) (set-input-method "japanese"))
          :desc "Tex"                       "t"  '(lambda () (interactive) (set-input-method "TeX")))
        (:prefix-map ("f" . "file")
          :desc "Find file other window"          "o"   #'find-file-other-window
          :desc "Find project file other window"  "f"   #'projectile-find-file-other-window)
        (:prefix-map ("o" . "open")
          :desc "Open link directory"   "o"   #'my/org-open-link-directory)
        :desc "org-roam-node-find"      "."   #'org-roam-node-find
        :desc "org-agenda-list"         "a"   #'org-agenda-list
        :desc "Sort sibling tasks"      "S"   #'my/org-sort-entries-todo-deadline-level
        :desc "org-schedule"            "s"   #'org-schedule)

      ;; supplement existing map
      (:prefix-map ("t" . "toggle")
        ;; :desc "truncate-lines"       "L"   #'toggle-truncate-lines
        :desc "treemacs"             "t"   #'+treemacs/toggle
        :desc "Org relative dates"   "T"   #'global-org-relative-date-mode
      )

      ;; supplement existing map
      (:prefix-map ("r" . "reference")
        :desc "citar-copy-reference"   "r"   #'citar-copy-reference
        :desc "citar-open"             "o"   #'citar-open
        :desc "citar-insert-citation"  "i"   #'citar-insert-citation
        :desc "citar-insert-keys"      "k"   #'citar-insert-keys)

      (:prefix-map ("g" . "git")
       (:when (modulep! :tools magit)
        ; "SPC g a" for stage file, just as "git add"
        :desc "stage current buffer file"    "a"    #'magit-stage-buffer-file))
)

(map!
  :nv "SPC m u" #'outline-up-heading)

;; treat _ as part of a word
(add-hook 'prog-mode-hook (lambda () (modify-syntax-entry ?_ "w")))
(add-hook 'org-mode-hook (lambda () (modify-syntax-entry ?_ "w")))

(use-package! key-chord
  :config
  (key-chord-mode 1)
  ;; https://discourse.doomemacs.org/t/typing-jk-deletes-j-and-returns-to-normal-mode/59
  ;; commented out for double pinyin
  ;(with-eval-after-load 'evil-escape
  ;  (key-chord-define-global "jk" 'evil-escape))
)

;; ================================================
;; UI setup
;;
;; - font
;; - theme
;; - dashboard
;; - nerd-icons
;; - treemacs
;; - winum
;; - modeline
;; - svg-tag-mode
;; - hl-todo
;; - eldoc-box
;; - cm-mode
;; - mini-echo
;;
;; ================================================
(display-time-mode 1) ;; always show time
;; relative visual line, usually better than 'relative with folded blocks
(setq display-line-numbers-type 'visual
      display-line-numbers-current-absolute nil)
;; calculate necessary width to correctly show all line numbers, since 28.1
(setq display-line-numbers-width-start nil)
;; Disable prettify-symbols-mode, which makes hard to recognize keywords in code
;; Somehow not work, maybe it is hooked somewhere, not found in the Doom repo by grep.
;; Switching off the ligature module helps.
;; (prettify-symbols-mode -1)

(let ((font "Sarasa Fixed Slab SC Nerd Font")
      (size 20))
  (setq doom-font (font-spec :family font :size size)
        doom-variable-pitch-font (font-spec :family font :size size)
        ;; disable unicode font size set to resolve too large icon in dashboard/treemacs
        ;;doom-unicode-font (font-spec :family font :size size)
        doom-big-font (font-spec :family font :size (+ size 4))))

;; Faces with whitespace-mode can have impact for large files
;; See https://list.orgmode.org/orgmode/Zqjm0hyy5DjFNrgm@swain.home.arpa/
;;     https://www.reddit.com/r/orgmode/comments/1eovrxa/russell_adams_mlorg_mode_2024_speedup_on_large
(setq whitespace-style '(space-mark tab-mark))

;; function to compute time difference ""
(defun my/time-string->seconds (s)
  "Convert S to total seconds.
Accepts \"HH:MM:SS\", \"MM:SS\", or \"SS\" (seconds may be float).
Allows hours > 24, and minute/second overflow (they’re just summed).
Leading + or - and surrounding whitespace are allowed."
  (unless (and s (stringp s))
    (user-error "Expected a time string, got: %S" s))
  (let* ((str (string-trim s))
         (sign (if (and (> (length str) 0)
                        (member (aref str 0) '(?- ?+)))
                   (prog1 (if (eq (aref str 0) ?-) -1 1)
                     (setq str (substring str 1)))
                 1))
         (parts (split-string str ":" t "[ \t]+"))
         (nums  (mapcar #'string-to-number parts))
         (h 0) (m 0) (sec 0.0))
    (pcase (length nums)
      (3 (setq h (nth 0 nums) m (nth 1 nums) sec (nth 2 nums)))
      (2 (setq m (nth 0 nums) sec (nth 1 nums)))
      (1 (setq sec (nth 0 nums)))
      (_ (user-error "Bad time format: %S" s)))
    (* sign (+ (* h 3600) (* m 60) sec))))

(defun my/time-diff-hours (time1 time2 &optional absolute unit)
  "Return (TIME1 - TIME2) in hours as a float.
TIME1 and TIME2 can be \"HH:MM:SS\", \"MM:SS\", or \"SS\" (seconds may be float).
If ABSOLUTE is non-nil, return |TIME1 - TIME2|."
  (let* ((s1 (my/time-string->seconds time1))
         (s2 (my/time-string->seconds time2))
         (diff (- s1 s2)))
    (when absolute (setq diff (abs diff)))
    (pcase (or unit 'hour)
      ('day    (/ diff 86400.0))
      ('hour   (/ diff 3600.0))
      ('minute (/ diff 60.0))
      ('second (float diff))
      (_ (user-error "Unknown unit: %S" unit)))))

(defvar my/toggle-wrap-move-to-end t
  "If non-nil, `my/toggle-wrap-at-point-or-region' moves point to end after toggling.")

(defun my/toggle-wrap-at-point-or-region (pre post &optional thing move-to-end)
  "Toggle wrapping region or THING at point with PRE and POST.

- If region is active: operate on the region.
- Otherwise: operate on bounds of THING at point (default: 'symbol).

Toggles both cases:
1) PRE/POST are just outside the target
2) target itself already begins with PRE and ends with POST

If MOVE-TO-END is non-nil (or `my/toggle-wrap-move-to-end' is non-nil),
move point to the end of the (un)wrapped text."
  (interactive
   (let ((pre  (read-string "pre: "))
         (post (read-string "post: ")))
     (list pre post)))
  (let* ((thing (or thing 'symbol))
         (move-to-end (if (null move-to-end) my/toggle-wrap-move-to-end move-to-end))
         (bds (if (use-region-p)
                  (cons (region-beginning) (region-end))
                (or (bounds-of-thing-at-point thing)
                    (user-error "No %S at point" thing))))
         (beg (car bds))
         (end (cdr bds))
         (pre-len (length pre))
         (post-len (length post)))
    (cl-labels
        ((inside-wrapped-p ()
           (and (>= (- end beg) (+ pre-len post-len))
                (string= (buffer-substring-no-properties beg (+ beg pre-len)) pre)
                (string= (buffer-substring-no-properties (- end post-len) end) post)))
         (outside-wrapped-p ()
           (let ((pre-beg (- beg pre-len))
                 (post-end (+ end post-len)))
             (and (<= (point-min) pre-beg)
                  (<= post-end (point-max))
                  (string= (buffer-substring-no-properties pre-beg beg) pre)
                  (string= (buffer-substring-no-properties end post-end) post)))))
      (let ((end-mkr nil))
        (unwind-protect
            (progn
              (cond
               ;; Case A: target itself is PRE...POST -> unwrap inside
               ((inside-wrapped-p)
                (when move-to-end
                  (setq end-mkr (copy-marker (- end post-len) t)))
                (save-excursion
                  (delete-region (- end post-len) end)
                  (delete-region beg (+ beg pre-len))))

               ;; Case B: PRE/POST outside the target -> unwrap outside
               ((outside-wrapped-p)
                (when move-to-end
                  (setq end-mkr (copy-marker end t)))
                (save-excursion
                  (delete-region end (+ end post-len))
                  (delete-region (- beg pre-len) beg)))

               ;; Otherwise wrap
               (t
                (when move-to-end
                  (setq end-mkr (copy-marker end t)))
                (save-excursion
                  (goto-char end) (insert post)
                  (goto-char beg) (insert pre)))))

          (when (and move-to-end (markerp end-mkr))
            (goto-char end-mkr)
            (set-marker end-mkr nil)))))))


;; Theme setup
(use-package! emacs
  :init
  ;; Add all your customizations prior to loading the themes
  (setq modus-themes-italic-constructs t
        modus-themes-bold-constructs nil
        modus-themes-org-blocks 'gray-background
	;; 'gray-background is not very clear with modus-vivendi
	;; or 'tinted-background
        modus-themes-region '(bg-only no-extend)
        modus-themes-paren-match '(bold intense)
        modus-themes-links '(neutral-underline background)
        modus-themes-deuteranopia t
        modus-themes-mode-line '(accented borderless (padding . 4) (height . 0.9)))
  :bind ("<f5>" . modus-themes-toggle)
)
(setq doom-theme 'modus-operandi)

;; Blend both fringes into the text background while retaining their indicators.
(custom-set-faces!
  '(fringe :inherit default :background unspecified))

;; dashboard configuration
(defun my/dashboard-org-roam-node-find ()
  "Find an Org-roam node from the dashboard."
  (interactive)
  (org-roam-node-find))

(defvar my/dashboard-image-height 256
  "Display height of the dashboard image in pixels.")

(defun my/dashboard-center-image (win)
  "Center the image at point and the menu together in WIN."
  ;; Doom counts the ASCII banner's lines even when the image hides them.
  (let* ((height (cdr (window-text-pixel-size win (point) t)))
         (padding (/ (- (window-body-height win t) height) 2)))
    (with-silent-modifications
      (delete-region (point-min) (point))
      (when (> padding 0)
        ;; Allow padding shorter than one line of text.
        (insert (propertize "\n" 'display `(space :height (,padding)))
                (propertize "\n" 'line-height t))))))

(defun my/dashboard-resize (&rest _)
  "Keep the splash image at a fixed height and center the dashboard when it fits."
  (when-let* ((win (get-buffer-window +dashboard-name))
              ((display-graphic-p (window-frame win))))
    (with-current-buffer (window-buffer win)
      (save-excursion
        (goto-char (point-min))
        (skip-chars-forward "\n")
        (when-let* ((image (get-text-property (point) 'display))
                    ((eq (car-safe image) 'image)))
          (setf (image-property image :scale) 1.0
                (image-property image :height) my/dashboard-image-height)
          (when (eq (car-safe +dashboard-anchor) 'center)
            (my/dashboard-center-image win)))))))

(when (modulep! :ui dashboard)
  (let ((img (expand-file-name "misc/splash-images/favicon.svg" doom-user-dir)))
    (when (file-readable-p img)
      (setq fancy-splash-image img)))
  (advice-add #'+dashboard-resize-h :after #'my/dashboard-resize)

  ;; remove the footer, i.e. the GitHub icon
  (remove-hook '+dashboard-functions #'+dashboard-widget-footer)
  ;; remove short menu
  ;; add a new button
  (add-to-list '+dashboard-menu-sections
               '("Browse roam nodes"
                 :icon (nerd-icons-sucicon "nf-custom-orgmode" :face '+dashboard-menu-title)
                 :when (modulep! :lang org +roam)
                 :action my/dashboard-org-roam-node-find))
  ;; remove some of the buttons
  (dolist (btname '("Open project" "Open org-agenda"))
    (assoc-delete-all btname +dashboard-menu-sections))
)

(use-package! nerd-icons
  :config
  (setq nerd-icons-scale-factor 1.0)
)

;; Bypass localhost port from proxy
(after! url-vars
  (setf (alist-get "no_proxy" url-proxy-services nil nil #'equal)
        (rx string-start (or "localhost" "127.0.0.1") string-end)))

; ;; Suppress closing confirmation for WebKit buffers.
; ;; To only close the window and keep the buffer, use +workspace/close-window-or-workspace (SPC w c)
; (add-hook 'xwidget-webkit-mode-hook
;           (lambda ()
;             (dolist (widget (get-buffer-xwidgets (current-buffer)))
;               (set-xwidget-query-on-exit-flag widget nil))))

(use-package! treemacs
  :init
  (with-eval-after-load 'winum
    (define-key winum-keymap (kbd "s-0") #'treemacs-select-window))
  :bind
  (:map global-map
        ("s-0"       . treemacs-select-window)
        ("C-x t 1"   . treemacs-delete-other-windows)
        ("C-x t t"   . treemacs)
        ("C-x t d"   . treemacs-select-directory)
        ("C-x t B"   . treemacs-bookmark)
        ("C-x t C-t" . treemacs-find-file)
        ("C-x t M-t" . treemacs-find-tag))
  :config
  (setq treemacs-collapse-dirs                   (if treemacs-python-executable 3 0)
        treemacs-deferred-git-apply-delay        0.5
        treemacs-directory-name-transformer      #'identity
        treemacs-display-in-side-window          t
        treemacs-eldoc-display                   'simple
        treemacs-file-event-delay                2000
        treemacs-file-extension-regex            treemacs-last-period-regex-value
        treemacs-file-follow-delay               0.2
        treemacs-file-name-transformer           #'identity
        treemacs-follow-after-init               t
        treemacs-expand-after-init               t
        treemacs-find-workspace-method           'find-for-file-or-pick-first
        treemacs-git-command-pipe                ""
        treemacs-goto-tag-strategy               'refetch-index
        treemacs-header-scroll-indicators        '(nil . "^^^^^^")
        treemacs-hide-dot-git-directory          t
        treemacs-indentation                     2
        treemacs-indentation-string              " "
        treemacs-is-never-other-window           nil
        treemacs-max-git-entries                 5000
        treemacs-missing-project-action          'ask
        treemacs-move-forward-on-expand          nil
        treemacs-no-png-images                   nil
        treemacs-no-delete-other-windows         t
        treemacs-project-follow-cleanup          nil
        treemacs-persist-file                    (expand-file-name ".cache/treemacs-persist" user-emacs-directory)
        treemacs-position                        'left
        treemacs-read-string-input               'from-child-frame
        treemacs-recenter-distance               0.1
        treemacs-recenter-after-file-follow      nil
        treemacs-recenter-after-tag-follow       nil
        treemacs-recenter-after-project-jump     'always
        treemacs-recenter-after-project-expand   'on-distance
        treemacs-litter-directories              '("/node_modules" "/.venv" "/.cask")
        treemacs-project-follow-into-home        nil
        treemacs-show-cursor                     nil
        treemacs-show-hidden-files               t
        treemacs-silent-filewatch                nil
        treemacs-silent-refresh                  nil
        treemacs-sorting                         'alphabetic-asc
        treemacs-select-when-already-in-treemacs 'move-back
        treemacs-space-between-root-nodes        t
        treemacs-tag-follow-cleanup              t
        treemacs-tag-follow-delay                1.5
        treemacs-text-scale                      nil
        treemacs-user-mode-line-format           nil
        treemacs-user-header-line-format         nil
        treemacs-wide-toggle-width               70
        treemacs-width                           25
        treemacs-width-increment                 1
        treemacs-width-is-initially-locked       t
        treemacs-workspace-switch-cleanup        nil)

  ;; The default width and height of the icons is 22 pixels. If you are
  ;; using a Hi-DPI display, uncomment this to double the icon size.
  ;;(treemacs-resize-icons 44)

  ;;(treemacs-follow-mode t)
  (treemacs-filewatch-mode t)
  (treemacs-fringe-indicator-mode 'always)
  (when treemacs-python-executable
    (treemacs-git-commit-diff-mode t))

  (pcase (cons (not (null (executable-find "git")))
               (not (null treemacs-python-executable)))
    (`(t . t)
     (treemacs-git-mode 'deferred))
    (`(t . _)
     (treemacs-git-mode 'simple)))

  (treemacs-hide-gitignored-files-mode nil)
)

(map! :leader
      (:prefix-map ("t" . "toggle")
       (:when (modulep! :ui treemacs)
        :desc "treemacs" "t" #'treemacs)))

(when (modulep! :ui window-select +numbers)
 (use-package! winum

  :bind
  (:map global-map
        ("s-0" . treemacs-select-window)
        ("s-1" . winum-select-window-1)
        ("s-2" . winum-select-window-2)
        ("s-3" . winum-select-window-3)
        ("s-4" . winum-select-window-4)
        ("s-5" . winum-select-window-5)
        ("s-6" . winum-select-window-6)
        ("s-7" . winum-select-window-7)
        ("s-8" . winum-select-window-8)
        ("s-9" . winum-select-window-9))
  (:map evil-normal-state-map
        ("s-0" . treemacs-select-window)
        ("s-1" . winum-select-window-1)
        ("s-2" . winum-select-window-2)
        ("s-3" . winum-select-window-3)
        ("s-4" . winum-select-window-4)
        ("s-5" . winum-select-window-5)
        ("s-6" . winum-select-window-6)
        ("s-7" . winum-select-window-7)
        ("s-8" . winum-select-window-8)
        ("s-9" . winum-select-window-9))))

(when (modulep! :ui modeline)
  (use-package! doom-modeline
    :config
    (setq doom-modeline-time t
          doom-modeline-enable-word-count t
          doom-modeline-continuous-word-count-modes '(markdown-mode gfm-mode org-mode))))

(use-package! hl-todo
  :hook
  ((org-mode . hl-todo-mode)
   (markdown-mode . hl-todo-mode)
   (markdown-ts-mode . hl-todo-mode)
   (prog-mode . hl-todo-mode)))

(use-package! svg-tag-mode
  :init
  ;; from https://github.com/rougier/svg-tag-mode/blob/main/examples/example-2.el
  (defconst date-re "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}")
  (defconst time-re "[0-9]\\{2\\}:[0-9]\\{2\\}")
  (defconst day-re "[A-Za-z]\\{3\\}")
  (defconst day-time-re (format "\\(%s\\)? ?\\(%s\\)?" day-re time-re))

  (defun svg-progress-percent (value)
    (svg-image (svg-lib-concat
                (svg-lib-progress-bar (/ (string-to-number value) 100.0)
                                  nil :margin 0 :stroke 2 :radius 3 :padding 2 :width 11)
                (svg-lib-tag (concat value "%")
                             nil :stroke 0 :margin 0)) :ascent 'center))

  (defun svg-progress-count (value)
    (let* ((seq (mapcar #'string-to-number (split-string value "/")))
           (count (float (car seq)))
           (total (float (cadr seq))))
    (svg-image (svg-lib-concat
                (svg-lib-progress-bar (/ count total) nil
                                      :margin 0 :stroke 2 :radius 3 :padding 2 :width 11)
                (svg-lib-tag value nil
                             :stroke 0 :margin 0)) :ascent 'center)))

  (setq svg-tag-tags
    `(
      ;; Org tags
;      (":\\([A-Za-z0-9]+\\)" . ((lambda (tag) (svg-tag-make tag))))
;      (":\\([A-Za-z0-9]+[ \-]\\)" . ((lambda (tag) tag)))

      ;; Task priority
;      ("\\[#[A-Z]\\]" . ( (lambda (tag)
;                            (svg-tag-make tag :face 'org-priority
;                                          :beg 2 :end -1 :margin 0))))

      ;; Progress
;      ("\\(\\[[0-9]\\{1,3\\}%\\]\\)" . ((lambda (tag)
;                                          (svg-progress-percent (substring tag 1 -2)))))
;      ("\\(\\[[0-9]+/[0-9]+\\]\\)" . ((lambda (tag)
;                                        (svg-progress-count (substring tag 1 -1)))))

      ;; TODO / DONE
      ("[ :]\\(TODO\\)[ :]" . ((lambda (tag) (svg-tag-make "TODO" :padding 0 :face 'org-todo :inverse t :margin 0))))
      ("[ :]\\(WINP\\)[ :]" . ((lambda (tag) (svg-tag-make "WINP" :padding 0 :face '+org-todo-active :inverse t :margin 0))))
      ("[ :]\\(WIP\\)[ :]" . ((lambda (tag) (svg-tag-make  "WIP" :padding 0 :face '+org-todo-active :inverse t :margin 0))))
      ("[ :]\\(WAIT\\)[ :]" . ((lambda (tag) (svg-tag-make "WAIT" :padding 0 :face '+org-todo-onhold :inverse t :margin 0))))
      ("[ :]\\(HOLD\\)[ :]" . ((lambda (tag) (svg-tag-make "HOLD" :padding 0 :face '+org-todo-onhold :inverse t :margin 0))))
      ("[ :]\\(CANCELLED\\)[ :]" . ((lambda (tag) (svg-tag-make "CANCELLED" :padding 0 :face '+org-todo-cancel :margin 0))))
      ("[ :]\\(DONE\\)[ :]" . ((lambda (tag) (svg-tag-make "DONE" :padding 0 :face 'org-done :margin 0))))


      ;; Citation of the form [cite:@Knuth:1984]
      ("\\(\\[cite:@[A-Za-z]+:\\)" . ((lambda (tag)
                                        (svg-tag-make tag
                                                      :inverse t
                                                      :beg 7 :end -1
                                                      :crop-right t))))
      ("\\[cite:@[A-Za-z]+:\\([0-9]+\\]\\)" . ((lambda (tag)
                                              (svg-tag-make tag
                                                            :end -1
                                                            :crop-left t))))

      ;; ;; Active date (with or without day name, with or without time)
      ;; (,(format "[\t\n ]\\(<%s>\\)\\([\t\n ]\\|$\\)" date-re) .
      ;;  ((lambda (tag)
      ;;     (svg-tag-make tag :beg 1 :end -1 :margin 0 :padding 2))))
      ;; (,(format "[\t\n ]\\(<%s \\)%s>\\([\t\n ]\\|$\\)" date-re day-time-re) .
      ;;  ((lambda (tag)
      ;;     (svg-tag-make tag :beg 1 :inverse nil :crop-right t :margin 0 :padding 2))))
      ;; (,(format "[\t\n ]<%s \\(%s>\\)\\([\t\n ]\\|$\\)" date-re day-time-re) .
      ;;  ((lambda (tag)
      ;;     (svg-tag-make tag :end -1 :inverse t :crop-left t :margin 0))))

      ;; ;; Inactive date (with or without day name, with or without time) require surrounding spaces or at end of line
      ;; (,(format "[\t\n ]\\(\\[%s\\]\\)\\([\t\n ]\\|$\\)" date-re) .
      ;;  ((lambda (tag)
      ;;     (svg-tag-make tag :beg 1 :end -1 :margin 0 :padding 2 :face 'org-date))))
      ;; (,(format "[\t\n ]\\(\\[%s \\)%s\\]\\([\t\n ]\\|$\\)" date-re day-time-re) .
      ;;  ((lambda (tag)
      ;;     (svg-tag-make tag :beg 1 :inverse nil :crop-right t :margin 0 :padding 2 :face 'org-date))))
      ;; (,(format "[\t\n ]\\[%s \\(%s\\]\\)\\([\t\n ]\\|$\\)" date-re day-time-re) .
      ;;  ((lambda (tag)
      ;;     (svg-tag-make tag :end -1 :inverse t :crop-left t :margin 0 :face 'org-date))))

      ;; ;; Date without parentheses or brackets, but need surrounding spaces or at end of line
      ;; (,(format "[\t\n ]\\(%s\\)\\([\t\n ]\\|$\\)" date-re) .
      ;;  ((lambda (tag) (svg-tag-make tag :margin 0 :padding 0 :face 'org-date))))
      ;; (,(format "[\t\n ]\\(%s \\)%s\\([\t\n ]\\|$\\)" date-re day-time-re) .
      ;;  ((lambda (tag)
      ;;     (svg-tag-make tag :inverse nil :crop-right t :margin 0 :padding 0 :face 'org-date))))
      ;; (,(format "[\t\n ]%s \\(%s\\)\\([\t\n ]\\|$\\)" date-re day-time-re) .
      ;;  ((lambda (tag)
      ;;     (svg-tag-make tag :inverse t :crop-left t :margin 0 :face 'org-date))))
  ))
  :hook
  (org-mode . svg-tag-mode)
  :config
  ;; Fix of font issue, https://github.com/rougier/svg-tag-mode/issues/38
  ;; for font-get, https://emacs.stackexchange.com/questions/62046/how-to-get-size-from-font-spec
  (plist-put svg-lib-style-default :font-family (font-get doom-font :family))
  (plist-put svg-lib-style-default :font-size (font-get doom-font :size))
)

(use-package! dired-open
  :after dired
  :init
  (if (featurep :system 'macos)
    (setq-default dired-open-default-open-program "open"))
  (if (featurep :system 'linux)
    (setq-default dired-open-default-open-program "xdg-open"))
)

(defun my/org-open-link-directory ()
  "Open the directory containing the Org file link at point."
  (interactive)
  (let* ((link (org-element-context))
         (path (and (eq (org-element-type link) 'link)
                    (equal (org-element-property :type link) "file")
                    (org-element-property :path link)))
         (target (and path
                      (not (string-empty-p path))
                      (expand-file-name (org-link-unescape path))))
         (dir (cond ((null target) nil)
                    ((file-directory-p target) target)
                    (t (file-name-directory target)))))
    (unless dir
      (user-error "Point is not on a file link"))
    (when (file-remote-p dir)
      (user-error "Cannot open a remote directory in the system file manager"))
    (unless (file-directory-p dir)
      (user-error "Directory does not exist: %s" dir))

    (pcase system-type
      ('darwin
       (call-process "open" nil 0 nil dir))
      ('windows-nt
       (call-process "explorer.exe" nil 0 nil dir))
      ('gnu/linux
       (call-process "xdg-open" nil 0 nil dir))
      (_
       (user-error "Unsupported system type: %s" system-type)))))

;; minor mode that provides support for CriticMarkup in Emacs
;; https://github.com/joostkremers/criticmarkup-emacs/
;;
;;  Addition {++ ++}
;;  Deletion {-- --}
;;  Substitution {~~ ~> ~~}
;;  Comment {>> <<}
;;  Highlight {== ==}{>> <<}
(use-package! cm-mode
  :hook
  (org-mode . cm-mode))

(use-package! mini-echo
  :commands mini-echo-mode
  :hook (doom-after-init . mini-echo-mode)
  :config
  (defun my/mini-echo-persistent-segments ()
    "Add prose word counts to mini-echo's existing layouts."
    (let* ((rule (mini-echo-normalize-rule
                  (or (mini-echo-persistent-detect) mini-echo-persistent-rule)))
           (extra (when (memq major-mode '(markdown-mode markdown-ts-mode gfm-mode org-mode))
                    '("word-count"))))
      (list :long (append extra (plist-get rule :long))
            :short (append extra (plist-get rule :short)))))

  (setq mini-echo-persistent-function #'my/mini-echo-persistent-segments)

  ;; Follow the active theme instead of mini-echo's literal color names.
  (custom-set-faces!
    '(mini-echo-green :foreground unspecified :inherit success)
    '(mini-echo-yellow :foreground unspecified :inherit warning)
    '(mini-echo-blue :foreground unspecified :inherit font-lock-function-name-face)
    '(mini-echo-red :foreground unspecified :inherit error)
    '(mini-echo-magenta :foreground unspecified :inherit font-lock-constant-face)
    '(mini-echo-cyan :foreground unspecified :inherit font-lock-type-face)
    '(mini-echo-gray :foreground unspecified :inherit shadow)
    '((mini-echo-buffer-position mini-echo-buffer-size mini-echo-word-count)
      :inherit shadow)))

;; ================================================
;; Evil related
;; ================================================
(use-package! evil
  :config
  (evil-select-search-module 'evil-search-module 'evil-search)
  (evil-set-initial-state 'dired-mode 'normal)
  (evil-set-initial-state 'elpaca-ui-mode 'motion)
  (dolist (mode '(delve-mode
                  elfeed-search-mode
                  easy-hugo-mode
                  eshell-mode
                  git-rebase-mode
                  pyim-dict-manager-mode
                  vterm-mode
                  term-mode
                  calc-mode))
    (evil-set-initial-state mode 'emacs)))

;; ================================================
;; CJK input related
;;
;; - pyim
;; ================================================
(require 'kinsoku) ; Built-in: international/kinsoku.el under Emacs's lisp/ directory.
(defun my/fill-chinese-nobreak-p ()
  "Keep Han words intact and respect punctuation at line boundaries."
  (and (not (bobp))
       (save-excursion
         (backward-char)
         (looking-at "\\(?:\\cC\\sw\\|\\sw\\cC\\|\\c<.\\|.\\c>\\)"))))

(add-hook 'fill-nobreak-predicate #'my/fill-chinese-nobreak-p)

(setq liberime-current-schema "double_pinyin_flypy"
      liberime-module-file
      (expand-file-name
       (concat "straight/repos/liberime/src/liberime-core" module-file-suffix)
       doom-local-dir))

;; pyim 5.3.6 expects `liberime-search' to keep its composition.  Liberime
;; 0.0.11 searches in a disposable session unless one is supplied explicitly.
(defun my/pyim-liberime-get-code-with-session (orig-fn word input &optional limit)
  "Run ORIG-FN in a reusable liberime search session."
  (if (not (fboundp 'liberime-session-create))
      (funcall orig-fn word input limit)
    (let* ((schema-id (alist-get 'schema_id (liberime-get-status)))
           (session (liberime-session-create schema-id))
           (search-fn (symbol-function 'liberime-search)))
      (unwind-protect
          (progn
            (funcall search-fn input 1 nil nil nil session)
            (cl-letf (((symbol-function 'liberime-search)
                       (lambda (string &optional max-count index schema full-context _session)
                         (funcall search-fn string max-count index schema
                                  full-context session)))
                      ((symbol-function 'liberime-get-preedit)
                       (lambda ()
                         (alist-get
                          'preedit
                          (alist-get 'composition
                                     (liberime-get-context session))))))
              (funcall orig-fn word input limit)))
        (liberime-session-destroy session)))))

(use-package! pyim
  :custom
  ;; Disable word search in current buffer.
  (pyim-candidates-search-buffer-p nil)
  :config
  (global-set-key (kbd "M-\\") 'pyim-convert-string-at-point)
  (setq pyim-page-tooltip '(posframe popup))
  (setq pyim-dcache-auto-update t)
  ;; pyim-shuangping is derived from xiaohe-shuangpin
  ;;(pyim-default-scheme 'pyim-shuangpin)
  ;; disable pyim-outcome-trigger for pyim-shuangpin otherwise cannot type o for 欧
  ;;(setq pyim-outcome-trigger nil)
  (pyim-default-scheme 'rime)
  (defun my/pyim-commit-xiaohe-as-quanpin ()
    "Commit the current Xiaohe double-pinyin input as full pinyin."
    (interactive)
    (let* ((entered (pyim-process-get-entered 'point-before))
           (scheme (pyim-scheme-get 'pyim-shuangpin))
           (imobj (car (pyim-imobjs-create entered scheme))))
      (if imobj
          (progn
            (pyim-outcome-add
             (string-join (pyim-codes-create imobj scheme) " "))
            (pyim-process-terminate))
        (user-error "Cannot parse %s as Xiaohe double pinyin" entered))))
  (define-key pyim-mode-map (kbd "RET") #'pyim-quit-no-clear)
  (define-key pyim-mode-map (kbd "<return>") #'pyim-quit-no-clear)
  (define-key pyim-mode-map (kbd "C-<return>")
              #'my/pyim-commit-xiaohe-as-quanpin)
  (define-key pyim-mode-map (kbd "C-RET")
              #'my/pyim-commit-xiaohe-as-quanpin)
  (setq pyim-page-length 9)
  ;; 中文使用全角标点，英文使用半角标点。
  (setq pyim-punctuation-translate-p '(auto yes no))
  ;; 加入个人词库，包括发音和词频。
  (setq my/personal-dicts
        '(("手动记录" . "manual_personal.pyim")
          ("搜狗导出 (2022-02-19)" . "sougou_out_2022_02_19.pyim")))
  (dolist (elem my/personal-dicts)
    (add-to-list 'pyim-dicts
        `(:name ,(car elem)
          :file ,(concat doom-user-dir "dict/" (cdr elem)))))
  ;; painless CN/EN switch by probe
  (defun my/pyim-probe-org-src-block ()
    "自定义探针, 进入 org-mode source block 之后自动切换到英文输入"
    (when (eq major-mode 'org-mode)
      (not (eq (org-in-src-block-p) nil)))
    )
  (defun my/pyim-probe-org-latex ()
    "自定义探针, 在 org 的 LaTeX 公式或宏内切换到英文输入.
与 `pyim-probe-org-latex-mode' 不同, 光标在闭合 `$' 之后时不算在公式内.
Org 把闭合 `$' 及其后的空格算作 fragment 的一部分, 原探针因此会保持英文."
    (and (derived-mode-p 'org-mode)
         (or (let ((ctx (org-element-context)))
               (and (org-element-type-p ctx '(latex-fragment latex-environment))
                    (< (point)
                       (save-excursion
                         (goto-char (org-element-end ctx))
                         (skip-chars-backward " \t\n")
                         (point)))))
             (org-inside-latex-macro-p))))
  ;; auto-english 会根据之前的字符来判断是否切换到英文输入, 输入空格时自动切换到英文
  ;; 具体可用 describe-function 查看 docstring 来了解
  ;; 在 latex 块和源码块中全部为英文输入
  (setq-default pyim-english-input-switch-functions
                '(pyim-probe-auto-english
                  my/pyim-probe-org-latex
                  my/pyim-probe-org-src-block
                  ; pyim-probe-org-structure-template
                  pyim-probe-program-mode))
  ;; 半角标点。主要情形是在行首使用 yasnippet 时有用
  (setq-default pyim-punctuation-half-width-functions
              '(pyim-probe-punctuation-line-beginning pyim-probe-punctuation-after-punctuation))
  ;; Enable key-cord when pyim input is switched on,
  ;; This is very useful in evil-insert-mode, if
  ;; from https://emacs-china.org/t/pyim-key-chord-pyim/20633/12
  ;; 这比之前用的 pyim-self-insert-command 延迟更长一点，但泛用性更高
  (defun pyim--enable-key-chord-fun (orig key)
    (if (key-chord-lookup-key (vector 'key-chord key))
        (let ((result (key-chord-input-method key)))
          (if (eq (car result) 'key-chord)
              result
            (funcall orig key)))
      (funcall orig key)))
  (advice-add 'pyim-input-method :around #'pyim--enable-key-chord-fun)

  ;; orderless 支持拼音搜索候选项功能
  (defun my-orderless-regexp (orig-func component)
    (let ((result (funcall orig-func component)))
      (pyim-cregexp-build result)))
  (advice-add 'orderless-regexp :around #'my-orderless-regexp)
)

(after! pyim-liberime
  (advice-add 'pyim-liberime--get-code :around
              #'my/pyim-liberime-get-code-with-session))


;; ================================================
;; Searching and completion
;;
;; - corfu
;; - consult-omni
;; - rg
;; - corg
;; ================================================
(use-package! corfu
  :config
  ; disable tab
  ; https://new.reddit.com/r/emacs/comments/xqk1xj/disable_tab_completion_in_corfu/
  (setq tab-always-indent t)
  (define-key corfu-map [tab] nil)
  (define-key corfu-map "\t" nil)
)

;; corg for source block completion
;; https://github.com/isamert/corg.el
(use-package! corg
  :hook
  ((org-mode . corg-setup)))

(use-package! consult-omni
  :after consult
  :config
  (require 'consult-omni-sources)
  (setq consult-omni-sources-modules-to-load
        '(consult-omni-google consult-omni-wikipedia))
  (consult-omni-sources-load-modules)
)

(use-package! rg
  :config
  (setq rg-keymap-prefix "\C-cg")
  (setq rg-ignore-case 'smart)
  (rg-enable-default-bindings)
  (map! :leader
        (:prefix-map "s"
          (:prefix-map ("g" . "ripgrep")
           :desc "rg"                  "g"  #'rg
           :desc "rg-menu"             "m"  #'rg-menu
           :desc "Cursor word"         "w"  #'rg-dwim
           :desc "Cursor Word (file)"  "f"  #'rg-dwim-current-file)))
)


;; ================================================
;; Editing and logging
;;
;; - undo-tree
;; - mindstream : write scratch text
;; - command-log-mode : command history
;; ================================================
(after! undo-tree
  (defun radian--undo-tree-suppress-undo-history-saved-message
        (undo-tree-save-history &rest args)
      (let ((inhibit-message t))
        (apply undo-tree-save-history args)))

  (defun radian--undo-tree-suppress-buffer-modified-message
      (undo-tree-load-history &rest args)
    (let ((inhibit-message t))
      (apply undo-tree-load-history args)))

  (advice-add #'undo-tree-load-history :around
              #'radian--undo-tree-suppress-buffer-modified-message))

(use-package! mindstream
  :custom
  ;; only archive when instructed
  (mindstream-persist t)
  ;; allow multiple active sessions at a time for a certain template
  (mindstream-unique nil)
  ;; path to find templates
  (mindstream-template-path (concat doom-user-dir "templates/mindstream"))
  ;; path to save the thought for further editing
  (setq mindstream-save-session-path my/org-dir)
  :config
  ;; active and archive thoughts under cloud
  (let ((root (concat (file-name-as-directory (getenv "HOME")) "Library/CloudStorage/Dropbox/mindstream")))
    (setq mindstream-path (expand-file-name "anon/" root)
          mindstream-archive-path (expand-file-name "archive/" root)))
  (mindstream-mode)
)

(use-package! command-log-mode)


;; ================================================
;; AI and agent
;; 
;; - gptel
;; ================================================
(after! gptel
  ;; Keep the proxy's CONNECT status out of gptel's HTTP response parser.
  (let ((backend (gptel-make-openai-oauth "ChatGPT-sub"
                   :curl-args '("--suppress-connect-headers")
                   :models '(gpt-6.2-sol gpt-6.3-astra gpt-6.1-terra gpt-6-luna
                             gpt-6.2-astra gpt-6.1-sol gpt-6-astra gpt-6-sol
                             gpt-5.6-luna))))
    (setq-default gptel-backend backend
                  gptel-model (car (gptel-backend-models backend)))))

(defun my/gptel--read-chat ()
  "Choose an open gptel chat, defaulting to the most recent one."
  (let ((chats (cl-loop for buf in (buffer-list)
                        when (with-current-buffer buf
                               (and (bound-and-true-p gptel-mode)
                                    (not (string-prefix-p " " (buffer-name)))))
                        collect (buffer-name buf))))
    (unless chats
      (user-error "No open gptel chat. Start one with SPC o l q"))
    (or (get-buffer (completing-read "Append to chat: " chats nil t nil nil (car chats)))
        (user-error "The selected chat has been closed"))))

(defun my/gptel-ask-selection (&optional append-to-chat)
  "Prepare the selected text for a question without sending it.
Start a fresh chat unless APPEND-TO-CHAT is non-nil."
  (interactive)
  (unless (use-region-p)
    (user-error "Select some text first"))
  (let ((text (buffer-substring-no-properties (region-beginning) (region-end))))
    (pop-to-buffer (if append-to-chat
                       (my/gptel--read-chat)
                     (gptel (generate-new-buffer-name "*Ask*") nil "")))
    (goto-char (point-max))
    (unless (bolp) (insert "\n"))
    (insert text "\n\n")
    (evil-insert-state)))

(defun my/gptel-append-selection ()
  "Append the selected text to an existing gptel chat without sending it."
  (interactive)
  (my/gptel-ask-selection t))

(map! :leader
      :desc "Ask about selection"    "o l q" #'my/gptel-ask-selection
      :desc "Append to gptel chat"   "o l Q" #'my/gptel-append-selection)


;; ================================================
;; spelling checker and dictionary
;;
;; - ispell
;; - flyspell
;; - osx-dictionary
;; ================================================
(when (modulep! :checkers spell)
  (after! ispell
    (setq ispell-personal-dictionary (concat doom-user-dir "words")))

  ;; Preserve Org's exclusions while skipping words containing Chinese characters.
  (after! org
    (defun my/org-flyspell-skip-chinese-p ()
      "Skip words containing Chinese characters."
      (let ((word (car (save-excursion (flyspell-get-word)))))
        (not (and word (string-match-p "\\cc" word)))))

    (advice-add 'org-mode-flyspell-verify :before-while
                #'my/org-flyspell-skip-chinese-p)))

(if (featurep :system 'macos)
  (progn
    (use-package! osx-dictionary
      :bind
      (:map global-map
            ("C-c d" . osx-dictionary-search-word-at-point))
      :config
    )
  )
)


;; ================================================
;; Org-mode and related
;;
;; - org
;; - org-relative-date-mode
;; - org-cliplink
;; - org-download
;; - org-appear
;; - org-inline-pdf
;; - org-archive
;; - org-recur
;; - org-ref
;; - org-bars
;; - org-drill
;; - org-anki
;; - org-draw
;; - org-present
;; - org-roam
;; - citar-org-roam
;; - org-noter
;; ================================================

;; adapted from https://emacs-china.org/t/topic/6601/4
(defun my/org-insert-image-clipboard ()
  "Insert PNG image from the clipboard to the buffer by using =pngpaste= (macos) or =xclip= (linux)

The image will be created under 'images' directory in =org-directory=
with the name from user input. If image with the same name exists, the paste
will be stopped, but the link will still be created.
Note that =pngpaste=/=xclip= should be installed outside Emacs"
  (interactive)
  (let*
    (
     (cpcmd (pcase system-type
        ('darwin "pngpaste %s")
        ('gnu/linux "xclip -selection clipboard -t image/png -o > %s")
        ))
     (path (concat my/org-dir "/images/"))
     (fn (format "%s" (read-string "Enter image name (w/o png):")))
  	   (image-file (concat path fn ".png"))
    )
      (if (not (file-exists-p path)) (mkdir path))
      (if (file-exists-p image-file)
  	(message (format "Warning: found image %s.png in %s" fn path))
              (if cpcmd (shell-command (format cpcmd image-file))
  	              (message "Warning: clipboard -> file not suppored on this OS")
                ))
       (insert (format "#+name: fig:%s\n" fn))
       (insert "#+caption:\n")
       (insert ":IMAGE:\n")
       (insert "#+attr_org: :width 300\n")
       (insert "#+attr_latex: :width 0.6\\linewidth\n")
   (org-insert-link nil (concat "file:./images/" fn ".png") "")
       ;(insert "\n:PROPERTIES:\n:CREATED: " (format-time-string "[%Y-%m-%d %a %H:%M]") "\n:END:\n")
       (insert "\n:END:")
       ;; may add further elisp expression to suppress interaction for description
  ) ;; (org-display-inline-images) ;; inline显示图片
)

;; Insert local file image. Generated by ChatGPT
(defun my/org-insert-image-file (arg)
 "Insert an Org image block with headers.

Without prefix ARG: prompt for an image file.
With C-u (ARG): try clipboard/kill-ring path first, fallback to prompt.

Inserts:

#+name: fig:N
#+attr_org: :width 500
#+attr_latex: :width 0.7\\linewidth :options clip,trim={0 0 0 0}
[[file:path][alt]]
"
 (interactive "P")
 (unless (derived-mode-p 'org-mode)
   (user-error "Not in org-mode"))
 (let* ((exts '("png" "jpg" "jpeg" "gif" "svg" "pdf" "webp" "tif" "tiff"))
        (image-file-p
         (lambda (p)
           (let ((e (downcase (or (file-name-extension p) ""))))
             (member e exts))))
        (sanitize
         (lambda (s)
           (when s
             (let ((x (string-trim s)))
               (setq x (string-remove-prefix "file://" x))
               ;; strip surrounding quotes
               (when (and (>= (length x) 2)
                          (or (and (eq (aref x 0) ?\")
                                   (eq (aref x (1- (length x))) ?\")) ;; " to fix nvim rendering comment
                              (and (eq (aref x 0) ?\')
                                   (eq (aref x (1- (length x))) ?\'))))
                 (setq x (substring x 1 (1- (length x)))))
               x))))
        (clipboard-path
         (lambda ()
           (let* ((k (funcall sanitize (ignore-errors (current-kill 0 t))))
                  (c (funcall sanitize
                             (when (fboundp 'gui-get-selection)
                               (ignore-errors (gui-get-selection 'CLIPBOARD 'STRING))))))
             (cond
              ((and c (file-exists-p (expand-file-name c))) c)
              ((and k (file-exists-p (expand-file-name k))) k)
              (t nil)))))
        (next-fig
         (lambda ()
           (save-excursion
             (goto-char (point-min))
             (let ((maxn 0)
                   (re "^#\\+name:[ \t]*fig:\\([0-9]+\\)[ \t]*$"))
               (while (re-search-forward re nil t)
                 (setq maxn (max maxn (string-to-number (match-string 1)))))
               (1+ maxn)))))
        (read-image
         (lambda ()
           (let ((p (and arg (funcall clipboard-path))))
             (if (and p (funcall image-file-p p))
                 (expand-file-name p)
               (let ((f (read-file-name "Select image file: " default-directory nil t nil
                                        (lambda (x)
                                          (or (file-directory-p x)
                                              (funcall image-file-p x))))))
                 (unless (funcall image-file-p f)
                   (user-error "Not a supported image type: %s" f))
                 (expand-file-name f))))))
        (make-relative
         (lambda (path)
           (let* ((bufdir (or (and (buffer-file-name)
                                   (file-name-directory (buffer-file-name)))
                              default-directory))
                  (rel (file-relative-name path bufdir)))
             ;; keep relative if it doesn't look too awkward
             (if (string-prefix-p ".." rel) path rel))))
        (path (funcall make-relative (funcall read-image)))
        (default-n (funcall next-fig))
        (n (read-number (format "Figure number (fig:%d): " default-n) default-n))
        (orgw (read-number "attr_org width (500): " 500))
        (latexw (read-string "attr_latex width (0.7\\linewidth): " "0.7\\linewidth"))
        (latexopt (read-string "attr_latex options (clip,trim={0 0 0 0}): "
                               "clip,trim={0 0 0 0}"))
        (alt (read-string "Alt/desc (alt): " "alt")))
   (insert (format "#+name: fig:%d\n" n))
   (insert (format "#+attr_org: :width %d\n" orgw))
   (insert (format "#+attr_latex: :width %s :options %s\n" latexw latexopt))
   (insert (format "[[file:%s][%s]]\n" path alt))))

;; Replace label for org-mode and latex. Generated by ChatGPT
;; removed

(defun my/org-sort-entries-todo-deadline-level (&optional combine-undone)
  "Sort the current heading and its siblings as complete subtrees.
WINP precedes TODO; each sorts by earliest DEADLINE, then highest
priority.  Other unfinished entries follow, then DONE,
CANCELLED, and other done states.  Completed entries sort by newest
CLOSED within each state.  Missing dates sort last in their group;
missing priorities use `org-priority-default'.  Equal keys retain
their original order.  Only accessible siblings are sorted, preserving
their folding state and point within the original entry.
With COMBINE-UNDONE non-nil (interactively, a prefix argument), sort
all unfinished TODO states together by deadline and priority."
  (interactive "P")
  (unless (derived-mode-p 'org-mode)
    (user-error "This command requires Org mode"))
  (let* ((origin (point))
         (heading (save-excursion (org-back-to-heading t) (point)))
         destination)
    (save-mark-and-excursion
      (save-restriction
        (org-back-to-heading t)
        (while (org-goto-sibling t))
        (let ((beg (point)))
          (while (org-goto-sibling))
          (org-end-of-subtree t t)
          (narrow-to-region beg (point)))
        (let ((fold-property (make-symbol "org-sort-folds")))
          ;; Text properties travel with sorted subtrees; position markers do not.
          (with-silent-modifications
            (goto-char (point-min))
            (while (< (point) (point-max))
              (let* ((beg (point))
                     (end (save-excursion (org-end-of-subtree t t)))
                     (folds (org-fold-get-regions :from beg :to end)))
                (put-text-property
                 beg (1+ beg) fold-property
                 (cons (and (= beg heading) (- origin beg))
                       (mapcar (lambda (fold)
                                 (list (- (max beg (nth 0 fold)) beg)
                                       (- (min end (nth 1 fold)) beg)
                                       (nth 2 fold)))
                               folds)))
                (goto-char end))))
          (unwind-protect
              (progn
                (org-fold-show-all '(headings))
                (goto-char (point-min))
                (set-mark (point-max))
                (let ((transient-mark-mode t)
                      (mark-active t)
                      (org-ignore-region nil))
                  (atomic-change-group
                    (org-sort-entries
                     nil ?f
                     (lambda ()
                       (let* ((state (org-get-todo-state))
                              (done (member state org-done-keywords))
                              (group (cond ((and combine-undone state (not done)) 0)
                                           ((equal state "WINP") 0)
                                           ((equal state "TODO") 1)
                                           ((equal state "DONE") 3)
                                           ((equal state "CANCELLED") 4)
                                           (done (+ 5 (cl-position state org-done-keywords)))
                                           (t 2)))
                              (date (org-entry-get nil (if done "CLOSED" "DEADLINE"))))
                         (list group
                               (if date
                                   (* (if done -1 1) (org-time-string-to-seconds date))
                                 most-positive-fixnum)
                               (if done 0 (- (org-get-priority (org-get-heading)))))))
                     (lambda (a b)
                       (while (and a (= (car a) (car b)))
                         (setq a (cdr a) b (cdr b)))
                       (and a (< (car a) (car b))))))))
            (org-fold-region (point-min) (point-max) nil)
            (goto-char (point-min))
            (while (< (point) (point-max))
              (let ((saved (get-text-property (point) fold-property)))
                (when (car saved)
                  (setq destination
                        (min (+ (point) (car saved))
                             ;; EOF may become the next sibling's heading.
                             (1- (save-excursion (org-end-of-subtree t t))))))
                (org-fold-regions (cdr saved) :relative (point)))
              (goto-char (next-single-property-change
                          (point) fold-property nil (point-max))))
            (with-silent-modifications
              (remove-text-properties (point-min) (point-max)
                                      (list fold-property nil)))))))
    (when destination (goto-char destination))))

(defun my/convert-tabs-to-spaces-in-region (start end)
  "Convert all tabs to a specified number of spaces in the current region.
If called with a prefix argument, use that number of spaces for each tab."
  (interactive "r")
  (let ((spaces (if current-prefix-arg
                    (prefix-numeric-value current-prefix-arg)
                  4)))  ;; Default to 4 spaces if no prefix is provided
    (save-excursion
      (goto-char start)
      (while (re-search-forward "\t" end t)
        (replace-match (make-string spaces ?\s))))))  ;; Replace tab with specified number of spaces

(defun my/org-goto-today-node (&optional PREPEND DTFORMAT)
  "go to the node with the time string of today in DTFORMAT as heading"
  (let* ((prepend  PREPEND)
         (dtformat (if DTFORMAT DTFORMAT "%Y-%m-%d %a"))
         (headline (format-time-string dtformat (current-time))))
    ;; following code copied from org-capture.el L983
    (widen)
    (goto-char (point-min)) ;;; get to the very beginning in the file
    (if (re-search-forward (format org-complex-heading-regexp-format
                                   (regexp-quote headline))
                           nil t)
        (progn
          (unless prepend (org-end-of-subtree) (insert "\n"))
          (insert "\n"))
      ;; head not found, create a new headline after the buffer if it is not empty
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert "* " headline "\n"))))

(use-package! org-habit-ng
  :after org
  :init
  (add-to-list 'org-modules 'org-habit)
  :config
  (org-habit-ng-mode 1))

(use-package! org
  :init
  (setq org-directory my/org-dir)
  (setq org-fold-core-style 'overlays
        org-fold-catch-invisible-edits 'show
        org-cycle-include-plain-lists 'integrate)
  :hook
  ((org-mode . org-indent-mode)
   (org-mode . visual-line-mode)
   (before-save . org-update-all-dblocks))
  :custom
  (org-link-descriptive nil)    ;; show the full link
  (org-export-use-babel nil)    ;; never (re)evaluate code blocks during export
  (org-preview-latex-default-process 'dvisvgm)
  (org-priority-lowest 68)      ;; priority up to D
  :bind
  (:map org-mode-map
        ("C-c l" . org-insert-link)
        ("C-c m l l" . org-insert-link) ; similar to org-clip
        ("C-c m i" . org-toggle-item)
        ("C-c m h" . org-toggle-heading)
        ("C-c m o" . org-set-property)
        ("C-c m y" . my/org-yank-zotero-annotation)
        ("C-c i c" . my/org-insert-image-clipboard)
        ("C-c i f" . my/org-insert-image-file)
        ("C-c C-i" . org-time-stamp-inactive)
        ("C-c e v" . (lambda () "make verbatim"       (interactive) (org-emphasize 61)))  ; =
        ("C-c e s" . (lambda () "make strike-through" (interactive) (org-emphasize 43)))  ; +
        ("s-b" . (lambda () "toggle current word/region bold" (interactive) (my/toggle-wrap-at-point-or-region "*" "*")))
        ("s-i" . (lambda () "toggle current word/region italic" (interactive) (my/toggle-wrap-at-point-or-region "/" "/")))
        ;; will overwrite evil-yank
        ("s-c" . (lambda () "toggle current word/region code" (interactive) (my/toggle-wrap-at-point-or-region "~" "~")))
        ;; ("s-v" . (lambda () "toggle current word/region verbatim" (interactive) (my/toggle-wrap-at-point-or-region "=" "=")))
        ("s-u" . (lambda () "toggle current word/region underline" (interactive) (my/toggle-wrap-at-point-or-region "_" "_")))
      )
  :config
  ;; Loading TRAMP on the first remote file link can overwrite the match
  ;; that Font Lock still needs after `org-activate-links' returns.
  (defun my/org-file-link-face (face-fn path)
    (save-match-data (funcall face-fn path)))
  (let ((face-fn (org-link-get-parameter "file" :face)))
    (when (functionp face-fn)
      (add-function :around (var face-fn) #'my/org-file-link-face)
      (org-link-set-parameters "file" :face face-fn)))

  (org-link-set-parameters
   "zotero" :follow
   (lambda (path arg) (browse-url (concat "zotero:" path) arg)))
  (map! :map org-mode-map
        :nv "SPC d"     #'+org/remove-link
        :nv "SPC f A"   #'org-save-all-org-buffers
        :nv "SPC a t"   #'org-agenda-todo
        :nv "DEL"       #'org-mark-ring-goto
        :nv "M-j"       #'org-metadown
        :nv "M-k"       #'org-metaup
        :nv "M-n"       #'org-next-link
        :nv "M-p"       #'org-previous-link
        :nv "SPC v n"   #'org-narrow-to-subtree
        :nv "SPC v w"   #'widen
        )
  (setq org-src-tab-acts-natively nil)
  ;; hide emphasis markers, display when move to the line (enabled by org-appear)
  (setq org-hide-emphasis-markers nil)
  (setq org-archive-location (concat org-directory "/archive.org::* From %s"))
  ;; make org-archive-location a safe local variable whenever it is a string
  (put 'org-archive-location 'safe-local-variable #'stringp)
  (setq org-default-notes-file "inbox.org")
  (setq org-footnote-auto-adjust t)
  (setq org-tags-column -80)
  (setq org-extend-today-until 4)    ;; end of each day
  (setq org-pretty-entities t
        org-pretty-entities-include-sub-superscripts nil)
  (setq org-clock-persist 'history
        org-clock-idle-time 10
        org-clock-mode-line-total 'current  ; show current clocking time in mode-line
                                            ; 'auto for total; 'today
  )
  (setq org-enforce-todo-checkbox-dependencies t)
  ;; highlight latex environment
  ; (setq org-highlight-latex-and-related '(native script entities))
  ; (setq org-highlight-latex-and-related '(native script))

  ;; agenda
  (setq org-agenda-files (concat org-directory "/org-agenda.org")
        org-agenda-span 14
        org-agenda-skip-scheduled-if-done 't
        org-agenda-dim-blocked-tasks nil
        org-agenda-inhibit-startup 't
        org-log-into-drawer t
        org-log-done 'time
        org-log-redeadline 'note  ; clear up why DDL is changed
        org-agenda-use-tag-inheritance '(search timeline agenda)
        org-agenda-window-setup 'reorganize-frame
  )

  ;;; capture templates
  (setq org-capture-templates
        `(
          ("n" "Quick inbox note" plain
                (file+headline "inbox.org" "Inbox")
                "** TODO %u %?" :prepent t) ; Inbox as heading 1
          ("L"   "Language")
          ("Le"  "English")
          ("Lev" "English vocaburary" entry
               (file "english_vocabulary.org")
               "* %? :drill:\n** Examples :ignore:\n** Origin :ignore:")
          ("Lg"  "German" entry)
          ("Lgv" "German vocaburary" entry
               (file "german_vocabulary.org")
               "* %? :drill:\n:PROPERTIES:\n:DRILL_CARD_TYPE: hide1_firstmore\n:END:[||GE]: [||EN,CN]")
          ("l"  "Log")
          ("lj" "Journal" plain
                (file+function "Log/journal.org" my/org-goto-today-node)
                "%<%H:%M> %?")
;          ("lw" "Work" plain
;                (file+function "Log/work.org" my/org-goto-today-node)
;                "%<%H:%M> %?")
         ))
  ;; update TODO/checkbox count before finalizing the capture process
  ;; after-finalize-hook won't work, because the update should be done within the captured buffer
  (add-hook 'org-capture-before-finalize-hook '(lambda () (org-update-statistics-cookies t)))
  ;; org-table related.
  (defun my/org-table-copy-region-as-tsv (beg end)
    "Copy the selected table cells as tab-separated text.
BEG and END select opposite corners of a rectangle of complete cells.
Whole-line selections copy all columns.  Horizontal rules and cell padding
are omitted; signs and punctuation inside cells are preserved.
Put the result in the kill ring and system clipboard without editing the table."
    (interactive
     (if (use-region-p)
         (list (region-beginning) (region-end))
       (user-error "Select a table region first")))
    (require 'org-table)
    (save-excursion
      (let ((start (min beg end))
            (finish (max beg end)))
        (goto-char start)
        (unless (and (< start finish) (org-at-table-p)
                     (<= finish (org-table-end)))
          (user-error "Select cells within one Org table"))
        ;; Move whole-line boundaries into the first and last data cells.
        (while (and (< (point) finish) (org-at-table-hline-p))
          (forward-line 1))
        (when (looking-back "^[ \t]*" (line-beginning-position))
          (search-forward "|" (line-end-position) t))
        (setq start (point))
        (goto-char finish)
        (when (bolp) (backward-char 1))
        (while (and (> (point) start) (org-at-table-hline-p))
          (forward-line -1)
          (end-of-line))
        (when (looking-at-p "[ \t]*$")
          (search-backward "|" (line-beginning-position) t))
        (setq finish (point))
        (when (> start finish)
          (user-error "The selection contains no table cells"))
        (let* ((rows (org-table-copy-region start finish))
               (text (mapconcat
                      (lambda (row)
                        (mapconcat #'string-trim row "\t"))
                      rows "\n"))
               (select-enable-clipboard t))
          (kill-new text)
          (message "Copied %d rows as tab-separated text" (length rows))))))

  ;; commonly used constants for formulas
  (setq org-table-formula-constants
        '(("pi" . "3.14159265358")
          ("RY" . "13.60569301") ; Rydberg
          ("HBAR" . "1.0545718e-34") ; h / 2pi
          ("EPS0" . "8.8541878128e−12")
          ("FSCA" . "0.0072973525664") ; 1 / fine structure constatnt
          ("KB" . "1.38064852e-23") ; Boltzman constant
          ("CLIGHT" . "2.99792458e8") ; light speed
          ("CE" . "1.6021766208e-19") ; electron charge
          ("BOHR2ANG" . "0.5291772") ; bohr radius * 1e10
          ("ANG2M" . "1e-10")
          ("EV2J" . "1.6021766208e-19") ; elemental charge
          ("HA2EV" . "27.21138602") ; Hartree
          ("THZ2HA" . "1.519829846e-4") ; 10^12 h in Ha unit
          ))
  ;; default precision of formula results
  (plist-put org-calc-default-modes 'calc-internal-prec 20)
  (plist-put org-calc-default-modes 'calc-float-format '(float 12))

  ;; TODO keywords
  ; each state with ! is recorded as state change, @ require note
  (setq org-todo-keywords '((sequence "TODO(t)" "WINP(i)" "HOLD(h@)" "WAIT(w!)" "REVW(r!)" "|" "DONE(d)" "CANCELLED(c!)"))
        org-todo-keyword-faces
          '(("REVW" :foreground "#ff9933" :weight bold)
            ("WAIT" :foreground "#9f7efe" :underline t)
            ("HOLD" :foreground "black" :box t)
            ("WINP" :foreground "#4a71b4" :weight bold)
            ("TODO" :foreground "#8c1400" :weight bold)
            ("DONE" :foreground "#50a14f")
            ("CANCELLED" :foreground "#ff6480")
             )
  )
  ;; faces for org priority, from https://emacs.stackexchange.com/a/17405
  (setq org-priority-faces '((?A . (:foreground "red" :weight bold))
                             (?B . (:foreground "#C88523"))
                             (?C . (:foreground "blue"))
                             (?D . (:foreground "#4B7A47"))))

  ;; more link abbreviaiton
  (let ((link-abbrev-l `(("ytb" . "https://www.youtube.com/watch?v=%s")
                         ("bili" . "https://https://www.bilibili.com/video/%s")
                         ("vasp" . "https://vasp.at/forum/viewtopic.php?t=%s")
                         ("mp" . "https://next-gen.materialsproject.org/materials/mp-%s")
                         ("gist" . "https://gist.github.com/%s")
                         ("isbn" . "http://books.google.com/books?vid=ISBN%s")
                         ("issn" . "http://books.google.com/books?vid=ISSN%s")
                         ("doi" . "https://dx.doi.org/%s")
                         ("cnwiki" . "https://zh.wikipedia.org/zh-cn/%s")
                         ("zhihu" . "https://zhuanlan.zhihu.com/p/%s")
                         ("rnote" . ,(concat my/read-note-dir "/%s.org"))
                         ("douban" . "https://www.douban.com/subject/%s")
                         ("SO" . "https://stackoverflow.com/questions/%s")
                         ("reddit" . "https://www.reddit.com/r/%s")
                         ("arxiv" . "https://arxiv.org/abs/%s"))))
    (dolist (elem link-abbrev-l) (add-to-list 'org-link-abbrev-alist elem)))

  ;; org-babel related
  (setq org-babel-results-keyword "results")
  (setq org-confirm-babel-evaluate nil)  ;; do not need to confirm when evaluate
  ;; set compiler
  ;; (if (featurep :system 'macos) ;; use homebrew GNU C and C++ compilers on macOS
  ;;   (progn
  ;;     (setq-default org-babel-C-compiler "gcc-14")
  ;;     (setq-default org-babel-C++-compiler "g++-14")
  ;;   ))
  ;; Force C++11 standard to avoid missing headers using compiler with old default (e.g. macOS clang)
  (setopt org-babel-C++-compiler "g++ -std=c++11")

  ;; disable some tags from inheriting to descendants
  (dolist (elem '("noter" "Reference" "Book" "bookrev" "drill"))
    (add-to-list 'org-tags-exclude-from-inheritance elem))

  ;; safe compilation commands used by Org file-local variables
  (dolist (value
           '((format "latexmk -bibtex -pdf -pvc -latexoption='-interaction=nonstopmode -shell-escape' -pdflatex='%s' -f %s"
                     org-latex-compiler (org-export-output-file-name ".tex"))
             (format "latexmk -bibtex -pdf -pvc -latexoption='-interaction=nonstopmode -shell-escape' -r '../../etc/latexmkrc' -pdflatex='%s' -f %s"
                     org-latex-compiler (org-export-output-file-name ".tex"))))
    (add-to-list 'safe-local-variable-values (cons 'compile-command value)))

  ;; some safe eval forms for personal use
  ;; sns plot update
  (add-to-list 'safe-local-eval-forms
               '(add-hook 'before-save-hook
                          (lambda ()
                            (my/org-babel-execute-by-name "run-plot-sns")) nil t))
  ;; running plot update
  (add-to-list 'safe-local-eval-forms
               '(add-hook 'before-save-hook
                          (lambda ()
                            (my/org-babel-execute-by-name "run-plot-running")) nil t))
  ;; todo-items sorting
  (add-to-list 'safe-local-eval-forms
               '(add-hook 'before-save-hook 'my/org-sort-entries-todo-deadline-level nil t))
  ;; automatic latex export
  (add-to-list 'safe-local-eval-forms
               '(add-hook 'after-save-hook 'org-latex-export-to-latex nil t))
  ;; automatic beamer export
  (add-to-list 'safe-local-eval-forms
               '(add-hook 'after-save-hook 'org-beamer-export-to-latex nil t))
)

(after! ob-plantuml
  (setq org-plantuml-jar-path
        "/opt/homebrew/opt/plantuml/libexec/plantuml.jar"))

(cl-defun my/org-babel-execute-by-name (block-name &key (silent t) (no-confirm t))
  "Execute a named src block BLOCK-NAME in the current Org buffer.

:silent      non-nil (default t), suppress minibuffer messages.
:no-confirm  non-nil (default t), disable confirmation prompts."
  ;; The following code to check available code block names by interactive
  ;; is copied from org-babel-goto-named-src-block.
  ;; Maybe is there a way to reuse its interactive code?
  (interactive
    (let ((completion-ignore-case t)
          (case-fold-search t)
          (all-block-names (org-babel-src-block-names)))
      (list
        (completing-read "source-block name: " all-block-names nil t
          (let* ((context (org-element-context))
                 (type (org-element-type context))
                 (noweb-ref
                   (and (memq type '(inline-src-block src-block))
                     (org-in-regexp (org-babel-noweb-wrap)))))
            (cond
              (noweb-ref
                (buffer-substring (+ (car noweb-ref) (length org-babel-noweb-wrap-start))
                (- (cdr noweb-ref) (length org-babel-noweb-wrap-end))))
              ((memq type '(babel-call inline-babel-call)) ;#+CALL:
               (org-element-property :call context))
              ((car (org-element-property :results context))) ;#+RESULTS:
              ((let ((symbol (thing-at-point 'symbol))) ;Symbol.
                 (and symbol (member-ignore-case symbol all-block-names) symbol)))
              (t "")))))))
  (org-with-wide-buffer
    (save-excursion
      (org-babel-goto-named-src-block block-name)
      (let* ((el (org-element-at-point))
             (etype (org-element-type el))
             (ename (org-element-property :name el)))
        (unless (and (eq etype 'src-block)
                     (string= (or ename "") block-name))
          (user-error "No src block named %s" block-name))
        (let* ((inhibit-message silent)
               (org-confirm-babel-evaluate (if no-confirm nil org-confirm-babel-evaluate)))
          (org-babel-execute-src-block))))))


(after! org
  ;; create ID if there is no CUSTOM_ID
  (setq org-id-link-to-org-use-id 'create-if-interactive-and-no-custom-id)

  ;; add a CUSTOM_ID according to the name of heading
  ;; adapted from https://writequit.org/articles/emacs-org-mode-generate-ids.html
  ;; the original one use id from org-id-new, which creates a non-human-readable id
  (defun my/org-custom-id-get (&optional pom create)
    "Get the CUSTOM_ID property of the entry at point-or-marker POM.
     If POM is nil, refer to the entry at point. If the entry does
     not have an CUSTOM_ID, the function returns nil. However, when
     CREATE is non nil, create a CUSTOM_ID if none is present.
     In any case, the CUSTOM_ID of the entry is returned."
    (interactive)
    (org-with-point-at pom
      (let ((id (org-entry-get nil "CUSTOM_ID")))
        (cond
         ((and id (stringp id) (string-match "\\S-" id))
          id)
         (create
          ;; naively remove emphasis
          (setq id (replace-regexp-in-string "[~*+]" "" (org-entry-get nil "ITEM")))
          (org-entry-put pom "CUSTOM_ID" id)
          (org-id-add-location id (buffer-file-name (buffer-base-buffer)))
          id)))))
  (map! :leader
        (:prefix-map ("e" . "extra-my")
          (:prefix-map ("p" . "property")
           :desc "Custom ID"  "i"  '(lambda () (interactive) (my/org-custom-id-get nil 'create)))))
  ;; scale up preview image a bit
  (setq org-format-latex-options
        (plist-put org-format-latex-options :scale 1.8))
)

(use-package! org-relative-date)

(use-package! org-cliplink
  :after org
  :bind
  (:map org-mode-map
        ("C-c m l c" . org-cliplink)))

(use-package! org-appear
  :hook
  (org-mode . org-appear-mode)
  :config
  (setq org-appear-autolinks t      ;; not working right now in Doom, which is a bit annoying
        org-appear-autoentities t
        org-appear-inside-latex t)  ;; show original/unprettified symbols in latex envrionment
)

(use-package! org-typora-math
  :commands
  (org-typora-math-mode
   org-typora-math-md-mode
   org-typora-math-refresh
   org-typora-math-show-log)
  :hook
  (org-mode . org-typora-math-mode)
  :config
  (custom-set-faces '(org-typora-math-source ((t (:inherit org-block)))))
  )

(use-package! org-table-highlight
  :hook
  (org-mode . org-table-highlight-mode)
  :config
  ;; Restore named tables even when affiliated keywords follow #+name.
  (defun my/org-table-highlight-table-position (position)
    (when position
      (save-excursion
        (goto-char position)
        (if-let ((table (org-element-lineage (org-element-context) 'table t)))
            (org-element-property :post-affiliated table)
          position))))
  (advice-add 'org-table-highlight--table-position
              :filter-return #'my/org-table-highlight-table-position))

(use-package! org-inline-pdf
  :after org
  :hook
  (org-mode . org-inline-pdf-mode)
  )

;; 2024-09-02: org-download is making editing slightly large org-mode file slower, comment out for better performance
;; 2024-09-09: uncomment, as the culprit is packages under +pretty of Doom org module
(use-package! org-download
  :init
  (put 'org-download-image-dir 'safe-local-variable #'stringp)
  :custom
  ; do not use subdirectory of heading
  (org-download-heading-lvl nil)
  (org-download-disable-id-create t)
  :config
  ;; org-download-timestamp is changed in modules/lang/org/contrib/dragndrop.el, so :custom didn't work
  (setq org-download-timestamp "%Y%m%d-%H%M%S_")
  (setq org-download-method 'directory)
  ; from https://emacs.stackexchange.com/questions/75983/how-to-format-org-downloads-image-saving-directorys
  (defun my-org-download-set-dir ()
    "Set `org-download-image-dir` to the directory of the current buffer's file."
    (if buffer-file-name
      (setq-local org-download-image-dir (concat "./assets/" (file-name-base buffer-file-name)))))
  (add-hook 'org-mode-hook 'my-org-download-set-dir)
  (add-hook 'dired-mode-hook 'org-download-enable)

  ;; https://www.reddit.com/r/emacs/comments/145a3wk/orgdownload_doesnt_add_file_url_to_image_links
  (setq org-download-link-format "[[file:%s]]\n" org-download-abbreviate-filename-function #'file-relative-name)
  (setq org-download-link-format-function #'org-download-link-format-function-default)

  ;; TODO convert download link to file link
  ;; see https://vxlabs.com/2020/07/25/emacs-lisp-function-convert-attachment-to-file/
)

(after! org-archive
  (setq org-archive-mark-done t) ; change subtree state to DONE when archived
)

(use-package! org-recur
  :hook ((org-mode . org-recur-mode)
         (org-agenda-mode . org-recur-agenda-mode))
  :config
  (define-key org-recur-mode-map (kbd "C-c d") 'org-recur-finish)

  ;; Rebind the 'd' key in org-agenda (default: `org-agenda-day-view').
  (define-key org-recur-agenda-mode-map (kbd "d") 'org-recur-finish)
  (define-key org-recur-agenda-mode-map (kbd "C-c d") 'org-recur-finish)

  (setq org-recur-finish-done t
        org-recur-finish-archive t))


(use-package! org-bars
  :after org
  :commands org-bars-mode
  ;; disabled due to blinking when using magit
  ; :hook
  ; (org-mode . org-bars-mode)
)

(use-package! org-drill
  :after org
  :commands org-drill org-drill-resume
  :init
  (put 'org-drill-hide-item-headings-p 'safe-local-variable #'booleanp)
  :config
  (setq org-drill-scope 'directory)
  (setq org-drill-spaced-repetition-algorithm 'sm2)
  (setq org-drill-adjust-intervals-for-early-and-late-repetitions-p t)
  (setq org-drill-add-random-noise-to-intervals-p t)
  ;; reduce space, repeat more
  (setq org-drill-learn-fraction 0.30)
)

(use-package! org-anki
  :after org)

(use-package! org-draw
  :commands (org-draw org-draw-edit org-draw-setup))

(use-package! org-tree-slide
  :after org
  :bind
  (:map org-tree-slide-mode-map
        ("<f9>" . 'org-tree-slide-move-previous-tree)
        ("<f10>" . 'org-tree-slide-move-next-tree)
        ("<f11>" . 'org-tree-slide-content))
  (:map org-mode-map
        ("<f8>" . 'org-tree-slide-mode)
        ("S-<f8>" . 'org-tree-slide-skip-done-toggle))
  :config
  (setq org-tree-slide-skip-outline-level 4)
  (org-tree-slide-narrowing-control-profile)
  (setq org-tree-slide-skip-done nil)
)

(defun my/org-roam-find-directory ()
  (interactive)
  (dired org-roam-directory))

(defun my/org-roam-jump-to-index ()
  (interactive)
  (find-file (expand-file-name "index.org" org-roam-directory)))

(use-package! org-roam
  :after org-roam
  :init
  (setq org-roam-directory org-directory
        ;; org-roam-db-location (expand-file-name "org-roam.db" org-directory)
        org-roam-graph-extra-config '(("overlap" . "false")) ; man dot for attributes setup
        )
  :bind
  (:map org-mode-map
        (("C-c r R" . org-roam-buffer-toggle)
         ("C-c r ." . org-roam-node-find)
         ("C-c r L" . org-store-link)
         ("C-c r a" . org-roam-alias-add)
         ("C-c r r" . org-roam-ref-find)
         ("C-c r d" . my/org-roam-find-directory)
         ("C-c r j" . my/org-roam-jump-to-index)
         ("C-c r b" . org-roam-node-find)
         ("C-c r i" . org-roam-node-insert)
         )
  )
  :config
  (add-to-list 'org-roam-mode-sections
               #'org-roam-unlinked-references-section t)
  (add-to-list 'display-buffer-alist
                '("\\*org-roam\\*"
                  (display-buffer-in-direction)
                  (direction . right)
                  (window-width . 0.33)
                  (window-height . fit-window-to-buffer)))
  (setq org-roam-extract-new-file-path "${slug}.org")
  (org-roam-db-autosync-mode)
  (setq org-roam-node-display-template
        ; (format "${doom-hierarchy:*} %s %s"
        ;         (propertize "${doom-type:12}" 'face 'font-lock-keyword-face)
        ;         (propertize "${doom-tags:32}" 'face 'org-tag)))
        (format "${doom-hierarchy:*} %s"
                (propertize "${doom-tags:50}" 'face 'org-tag)))
  (setq org-roam-capture-templates
        `(
          ("d" "default quick note" plain "%?"
           :if-new (file+head ,(expand-file-name "${slug}.org" my/org-roam-inbox)
                              "# -*- truncate-lines: t -*-\n#+title: ${title}\n#+startup: content\n#+created: %U\n")
           :unnarrowed t)
          ("b" "non-STEM book note" plain "%?"
           :if-new (file+head ,(expand-file-name "${slug}.org" my/read-note-dir)
           "# -*- truncate-lines: t -*-\n#+title: ${title}\n#+startup: overview\n#+created: %U\n#+options: toc:nil email:t f:t email:t author:t date:t ^:{} broken-links:t prop:t\n")
           :unnarrowed t)
          ("t" "talk note" plain "%?"
           :if-new (file+head ,(expand-file-name "%<%Y%m%d>-${slug}.org" my/talk-note-dir)
           "# -*- truncate-lines: t -*-\n#+title: ${title}\n#+startup: overview\n#+created: %U\n#+options: toc:nil email:t f:t email:t author:t date:t ^:{} broken-links:t prop:t\n")
           :unnarrowed t)
         ))
)

(use-package! org-noter
  :after (:any org pdf-view)
  :bind
  ("C-c n N" . org-noter)
  ("C-c n s" . my-org-noter-extract-annotation-pdf)
  :config
  (setq
   ;; The WM can handle splits
   ;; org-noter-notes-window-location 'other-frame
   ;; Please stop opening frames
   org-noter-always-create-frame nil
   ;; I want to see the whole file
   org-noter-hide-other nil
   ;; Everything is relative to the main notes file
   org-noter-notes-search-path (list org-directory)
   ;org-noter-set-notes-window-behavior 'scroll
   ;; split fraction. default (0.5 . 0.5). slightly larger on vertical
   ;; TODO: may adapt according to the size of display
   org-noter-doc-split-fraction '(0.58 . 0.5)
  )
  (defun my-org-noter-extract-annotation-pdf ()
    "Create notes skeleton with the PDF annotations.
  Only available with PDF Tools."
    (interactive)
    (org-noter--with-valid-session
     (cond
     ( (eq (org-noter--session-doc-mode session) 'pdf-view-mode)
       (let* ((ast (org-noter--parse-root))
              (top-level (org-element-property :level ast))
              output-data)
         (with-current-buffer (org-noter--session-doc-buffer session)
             (let ((chosen-annots (list 'highlight
                                        'underline
                                        'squiggly
                                        'text
                                        'strike-out
                                       ))
                   insert-contents pages-with-links)

               (setq insert-contents t)

               (dolist (item (pdf-info-getannots))
                 (let* ((type  (alist-get 'type item))
                        (page  (alist-get 'page item))
                        (edges (or (org-noter--pdf-tools-edges-to-region (alist-get 'markup-edges item))
                                   (alist-get 'edges item)))
                        (top (nth 1 edges))
                        (item-subject (alist-get 'subject item))
                        (item-contents (alist-get 'contents item))
                        name contents)
                   (when (and (memq type chosen-annots) (> page 0))
                     (if (eq type 'link)
                         (cl-pushnew page pages-with-links)
                       (setq name (cond ((eq type 'highlight)  "Highlight")
                                        ((eq type 'underline)  "Underline")
                                        ((eq type 'squiggly)   "Squiggly")
                                        ((eq type 'text)       "Text note")
                                        ((eq type 'strike-out) "Strikeout")))
                       (when insert-contents
                         (setq contents (cons (pdf-info-gettext page edges)
                                              (and (or (and item-subject (> (length item-subject) 0))
                                                       (and item-contents (> (length item-contents) 0)))
                                                   (concat (or item-subject "")
                                                           (if (and item-subject item-contents) "\n" "")
                                                           (or item-contents ""))))))

                       (push (vector (format "%s on page %d" name page) (cons page top) 'inside contents)
                             output-data)
             )
             )))
         )

           (when output-data
             (setq output-data
                   (sort output-data
                         (lambda (e1 e2)
                           (or (not (aref e1 1))
                               (and (aref e2 1)
                                    (org-noter--compare-locations '< (aref e1 1) (aref e2 1)))))))
       )
       )
       ; print out
         (with-current-buffer (org-noter--session-notes-buffer session)
           ;; NOTE(nox): org-with-wide-buffer can't be used because we want to reset the
           ;; narrow region to include the new headings
           (widen)
           (save-excursion
             (goto-char (org-element-property :end ast))

             (let (last-absolute-level
                   title location relative-level contents
                   level)
               (dolist (data output-data)
                 (setq title          (aref data 0)
                       location       (aref data 1)
                       ;relative-level (aref data 2)
                       contents       (aref data 3))
                 ;(if (symbolp relative-level)
                 ;    (setq level (1+ last-absolute-level))
                 ;  (setq last-absolute-level (+ top-level relative-level)
                 ;        level last-absolute-level))
                 (setq level (1+ top-level))

                 ;;; add by minyez
                 ;(org-noter--insert-heading level title)
                 (when (car contents)
                   (org-noter--insert-heading level (car contents)))
                 ;; end add by minyez

                 (when location
                   (org-entry-put nil org-noter-property-note-location (org-noter--pretty-print-location location)))

                 (when org-noter-doc-property-in-notes
                   (org-entry-put nil org-noter-property-doc-file (org-noter--session-property-text session))
                   (org-entry-put nil org-noter--property-auto-save-last-location "nil"))

                 (when title
                   (org-noter--insert-heading (1+ level) title))
                 (when (cdr contents)
                   (org-noter--insert-heading (1+ level) "Comment")
                   (insert (cdr contents)))
          ))

             (setq ast (org-noter--parse-root))
             (org-noter--narrow-to-root ast)
             (goto-char (org-element-property :begin ast))
             (outline-hide-subtree)
             (org-show-children 1)
       )
       )
     )
     )
     (t (user-error "This command is only supported on PDF Tools.")))))
)

;;; org-roam-ui
;; (use-package! websocket
;;     :after org-roam)
;; (use-package! org-roam-ui
;;     :after org-roam ;; or :after org
;; ;;         normally we'd recommend hooking orui after org-roam, but since org-roam does not have
;; ;;         a hookable mode anymore, you're advised to pick something yourself
;; ;;         if you don't care about startup time, use
;; ;;  :hook (after-init . org-roam-ui-mode)
;;     :config
;;     (setq org-roam-ui-sync-theme t
;;           org-roam-ui-follow t
;;           org-roam-ui-update-on-save t
;;           org-roam-ui-open-on-start t)
;;     (setq org-roam-ui-ref-title-template "%^{citekey} %^{title}"))

;; ================================================
;; References and bibliography
;;
;; In my case there are used in combination with org and org-roam
;;
;; - bibtex-completion (optional org-ref backend)
;; - org-ref
;; - org-cite (oc)
;; - citar
;; - citar-org-roam
;; - citeproc
;; - zotxt-emacs
;; ================================================

;; Keep bibtex-completion configured for optional full org-ref use without
;; making it part of the normal Citar/Org-roam loading path.
(setq bibtex-completion-watch-bibliography nil
      bibtex-completion-bibliography my/bibtex-file
      bibtex-completion-notes-path my/literature-note-dir
      bibtex-completion-pdf-field "file"
      bibtex-completion-additional-search-fields '(keywords journaltitle))

(use-package! oc
  :after org
  :config
  ; check if the file exists
  (if (file-exists-p my/bibtex-file)
      (setq org-cite-global-bibliography (list my/bibtex-file))
    (message "Bibliography file does not exist: %s" my/bibtex-file))
  ;; set the path to global bibliography as safe local variable
  ;; (put 'org-cite-global-bibliography 'safe-local-variable #'stringp)
  ;; which processor to use when exporting
  (setq org-cite-export-processors '((beamer biblatex)
                                     (latex biblatex)
                                     (t csl)))
  ;; nil or string
  ;; (put 'org-cite-global-bibliography 'safe-local-variable '(lambda (x) (or (null x) (stringp x))))
  ;; nil
  (put 'org-cite-global-bibliography 'safe-local-variable '(lambda (x) (null x)))
  )

(after! org
  (require 'org-ref-ref-links)
  (require 'org-ref-label-link)
  (define-key org-mode-map (kbd "C-c ]") #'org-insert-link))

(defun my/citar-first-last-names (names)
  "Return a compact list of family names from NAMES."
  (cl-labels ((family-name
               (name)
               (string-remove-prefix "family="
                                     (citar--shorten-name name))))
    (let* ((names (split-string (or names "") " and " t))
           (first (car names))
           (last (car (last names))))
      (pcase (length names)
        (0 "")
        (1 (family-name first))
        (2 (format "%s, %s"
                   (family-name first)
                   (family-name last)))
        (_ (format "%s, ..., %s"
                   (family-name first)
                   (family-name last)))))))

(defun my/citar-open-files-at-point (&optional external)
  "Open citation files at point, or prompt when none are present.
When EXTERNAL is non-nil, use the system's default application."
  (interactive)
  (let ((keys (or (citar-key-at-point)
                  (citar-citation-at-point)
                  (citar-select-refs))))
    (let ((citar-file-open-functions
           (if external
               '((t . citar-file-open-external))
             citar-file-open-functions)))
      (citar-open-files keys))))

(defun my/citar-open-notes-at-point ()
  "Open citation notes at point, or prompt when none are present."
  (interactive)
  (citar-open-notes (or (citar-key-at-point)
                        (citar-citation-at-point)
                        (citar-select-refs))))

(defun my/citar-sort-by-year (candidates)
  "Sort Citar CANDIDATES by descending year, then ascending display text."
  (cl-labels
      ((visible
        (candidate)
        (substring-no-properties
         candidate
         (if (get-text-property 0 'invisible candidate)
             (or (next-single-property-change 0 'invisible candidate) 0)
           0))))
    (sort candidates
          (lambda (a b)
            (let* ((a (visible a))
                   (b (visible b))
                   (a-year (substring a 0 (min 4 (length a))))
                   (b-year (substring b 0 (min 4 (length b)))))
              (if (string= a-year b-year)
                  (string-lessp a b)
                (string> a-year b-year)))))))

(use-package! citar
  :custom
  (org-cite-insert-processor 'citar)
  (org-cite-follow-processor 'citar)
  (citar-bibliography (list my/bibtex-file))
  (citar-notes-paths (list my/literature-note-dir))
  (citar-default-action #'citar-open)
  (citar-additional-fields '("volume" "pages" "doi"))
  (citar-templates
   '((main . "${date year issued:4}  ${author editor:18%first-last}  ${title:*}  ${shortjournal journal-abbreviation container-title-short journaltitle journal container-title:22}  ${volume:6}")
     (suffix . "  ${=key= id:15}  ${tags keywords:28}")
     (preview . "${author editor:%etal} (${year issued date}) ${title}, ${shortjournal journal-abbreviation container-title-short journaltitle journal container-title}.\n")
     (note . "Notes on ${author editor:%etal}, ${title}")))
  :bind
  (:map org-mode-map
        (
         ("C-c r n" . my/citar-open-notes-at-point)
         ("C-c r p" . my/citar-open-files-at-point)
         ("C-c r P" . (lambda ()
                        (interactive)
                        (my/citar-open-files-at-point t)))
         )
  )
  :hook
  (LaTeX-mode . citar-capf-setup)
  (org-mode . citar-capf-setup)
  :config
  (add-to-list 'citar-display-transform-functions
               '(first-last . (my/citar-first-last-names)))
  (add-to-list 'citar-open-prompt #'+org/dwim-at-point)
  ;; use citeproc to generate in-text reference
  (setq citar-format-reference-function 'citar-citeproc-format-reference
        citar-citeproc-csl-styles-dir (expand-file-name "csl" doom-user-dir)
        citar-citeproc-csl-style "aps-modified.csl")
  ;; nil or string
  (put 'citar-bibliography 'safe-local-variable '(lambda (x) (or (null x) (stringp x))))
)

(use-package! citar-org-roam
  :after (citar org-roam)
  :custom
  (citar-org-roam-capture-template-key "r")
  (citar-org-roam-note-title-template "${title}")
  (citar-org-roam-template-fields
   '((:citar-title . ("title"))
     (:citar-author . ("author" "editor"))
     (:citar-journal . ("shortjournal" "journal-abbreviation"
                        "container-title-short" "journaltitle"
                        "journal" "container-title"))
     (:citar-date . ("date" "year" "issued"))
     (:citar-volume . ("volume"))
     (:citar-pages . ("pages"))
     (:citar-doi . ("doi"))
     (:citar-file . ("file"))))
  :config
  (add-to-list 'org-roam-capture-templates
          `("r" "reference" plain "%?"
           :target (file+head
           ,(expand-file-name "note-${citar-citekey}.org" my/literature-note-dir)
           "# -*- truncate-lines: t; org-download-image-dir: \"assets/${citar-citekey}/\" -*-\n:PROPERTIES:
:TITLE: ${citar-title}
:AUTHOR: ${citar-author}
:JOURNAL: ${citar-journal}
:DATE: ${citar-date}
:VOLUME: ${citar-volume}
:PAGES: ${citar-pages}
:DOI: [[doi:%(replace-regexp-in-string \" \" \"\" \"${citar-doi}\")]]
:END:
#+title: ${citar-citekey}: ${citar-title}
#+startup: content
#+created: %U

* Summary

* Notes :noter:
:PROPERTIES:
:NOTER_DOCUMENT: ${citar-file}
:END:
")
           :unnarrowed t))
  (citar-org-roam-mode 1))

(after! vertico-multiform
  (add-to-list 'vertico-multiform-categories
               '(citar-candidate
                 (vertico-sort-function . my/citar-sort-by-year))))

(use-package! citeproc)

(use-package! zotxt)

;; ================================================
;; org export setup
;; - ox
;; - ox-pandoc
;; - ox-extra
;; - ox-latex
;; - ox-beamer
;; - ox-gfm
;; - ox-hugo
;; - ox-icalendar
;; ================================================

(after! ox
  (setq org-export-with-broken-links t)  ; t/'mark/nil
  ; 'mark leads to a marker in exported content with broken links
  ; nil will abort export with broken links
  ; t will continue anyway


  (defun my/org-pandoc-convert-org-ref-link-to-org-cite (BACKEND &optional subtreep)
    "Hook function to convert org-ref cite link to org-cite cite link.

Currently it uses a naive implementation by `re-search-forward' for the conversion.
Caveats:
- only work with pandoc backend
- only handle cite and fullcite
- cannot handle notes"
    (if (not (equal BACKEND 'pandoc)) ()
      (goto-char (point-min))
      (while (re-search-forward
               "\\([=\~]\\)?\\[?\\[?\\(cite\\|fullcite\\):&?\\([^] @\t\r\n]+\\)\\]?\\]?\\([=\~]\\)?"
               nil t)
        ; do not convert those in a source code block or inline code
        (unless (or (org-in-src-block-p)
                    (string= (match-string 1) "=") (string= (match-string 1) "~")
                    (string= (match-string 4) "=") (string= (match-string 4) "~"))
          (let ((keys  ; handle multiple keys
                  (replace-regexp-in-string "[,;]&?" ";@" (match-string 3))))
            (cl-case (intern (match-string 2))
                     (fullcite
                       ; bare to remove the bracket
                       ; https://www.miskatonic.org/2024/01/08/org-citations-basic
                       (replace-match (format "[cite/bibentry/bare:@%s]" keys)))
                     (t
                       (replace-match (format "[\\2:@%s]" keys)))))))))

  (defun my/expand-org-id-link-to-relative-path (BACKEND &optional subtreep)
    "Expand all org-id links and replace with relative file path"
    (goto-char (point-min))
    (while (re-search-forward org-link-bracket-re nil t)
      (unless (org-in-src-block-p)
        (let* ((link (match-string-no-properties 1))
               (desc (match-string-no-properties 2))
               (prefix (downcase (substring link 0 3)))
               (id (substring link 3))
               )
          (when (and (equal prefix "id:"))
            (let* ((fn-loc
                     ; required to use save-match-data macro, since
                     ; org-id-find-id-in-file will use string-match;
                     ; also split-string.
                     (save-match-data
                       (org-id-find-id-in-file id (org-id-find-id-file id))))
                   (rela-fn (if fn-loc
                                (file-relative-name
                                  (car fn-loc)
                                  (file-name-directory (buffer-file-name)))
                              nil)))
              (if rela-fn
                  (replace-match (org-link-make-string (format "file:%s" rela-fn) desc))
                (warn "fail to find id %s" id)
                (if desc
                    (replace-match desc)
                  (replace-match (format "=broken-id:%s=" id))))))))))

  (defun my/replace-org-file-org-with-export-output (BACKEND &optional subtreep)
    "Replace org-mode link to org-mode file by export file name

  For exampel, [[file:filename.org][description]] becomes [[file:filename.EXPORT_BACKEND][description]]"
    (let ((output-ext
            (if (equal BACKEND 'pandoc)
                (symbol-name (or (assoc-default org-pandoc-format org-pandoc-extensions)
                                 org-pandoc-format))
              (symbol-name BACKEND))))
      (goto-char (point-min))
      (while (re-search-forward org-link-bracket-re nil t)
        (unless (org-in-src-block-p)
          (let* ((link (match-string-no-properties 1))
                 (desc (match-string-no-properties 2))
                 (prefix (downcase (substring link 0 5)))
                 (target (substring link 5))
                 (ext (file-name-extension target))
                 )
            (when (and (equal prefix "file:") (if ext (equal (downcase ext) "org")))
              (let ((output-path
                      (save-match-data
                        (if (find-file-noselect target)
                            (with-current-buffer (find-file-noselect target)
                              (org-export-output-file-name (format ".%s" output-ext) subtreep))
                            ))))
              ;; (message (match-string-no-properties 0))
                (if output-path
                  (replace-match (org-link-make-string (format "file:%s" output-path) desc))))))))))

  (defun my/trim-jekyll-root-in-file-link (BACKEND &optional subtreep)
    "trim Jekyll root directory in file link"
    (when (and (equal BACKEND 'pandoc) my/jekyll-root-directory)
      (let ((root (expand-file-name my/jekyll-root-directory)))
        (goto-char (point-min))
        (while (re-search-forward org-link-bracket-re nil t)
          (unless (org-in-src-block-p)
            (let* ((link (match-string-no-properties 1))
                   (prefix (downcase (substring link 0 5))))
              (when (equal prefix "file:")
                (let* ((target (substring link 5))
                       (desc (match-string-no-properties 2))
                       (full (expand-file-name target))
                       (trimed (save-match-data
                                 (if (string-match root full)
                                     (replace-match "" t t full)
                                   full))))
                  (replace-match (org-link-make-string (format "file:%s" trimed) desc))))))))))

  (add-to-list 'org-export-before-parsing-functions 'my/trim-jekyll-root-in-file-link)
  (add-to-list 'org-export-before-parsing-functions 'my/replace-org-file-org-with-export-output)
  (add-to-list 'org-export-before-parsing-functions 'my/expand-org-id-link-to-relative-path)
  (add-to-list 'org-export-before-parsing-functions 'my/org-pandoc-convert-org-ref-link-to-org-cite)
)

(use-package! ox-pandoc
  :init
  (setq org-pandoc-options-for-markdown '((standalone . t) (preserve-tabs . t)))
  (setq org-pandoc-format-extensions
        '(markdown-link_attributes-bracketed_spans-simple_tables-raw_tex-raw_attribute-smart)))
; -smart: to avoid escaping apostrophes (single quote)

(use-package! ox-extra
  :after ox
  :config
  (ox-extras-activate '(ignore-headlines)))

;; (use-package! ox-gfm
;;   :after ox)

;; (use-package! ox-hugo
;;   :after ox)

(use-package! ox-latex
  :init
  (put 'org-latex-compiler 'safe-local-variable #'stringp)
  :bind
  ("C-c x l" . org-latex-export-to-latex)
  ("C-c x o" . org-latex-export-to-pdf)
  :custom
  (org-latex-default-figure-position "H") ;; require float package, but I have
  :config

  ;; use latexmk to automate toolchain
  (setq org-latex-pdf-process '("latexmk -latexoption=\"-interaction=nonstopmode -shell-escape -file-line-error -synctex=1\" -pdf -pdflatex=%latex -bibtex -f %f"))

  ;; prefer custom label
  (setq org-latex-prefer-user-labels t)
  (setq org-latex-image-default-width ".6\\linewidth")
  (setq org-latex-tables-booktabs t)

  ;; remove default hyperset with author names included
  ;; for local variable setup, use for each file
  ;; # -*- org-latex-hyperref-template: nil; -*-

  ;; default packages to load right after documentclass at first
  (setq org-latex-default-packages-alist
    '(
      ;; (option, package, include-in-equation-preview? compilers)
      ("" "amsmath" t) ; to avoid iint and iiint error
      ("" "amssymb" t)
      ("" "wasysym" t) ; last to avoid iint and iint error
      ("AUTO" "inputenc"  t ("pdflatex"))
      ("T1"   "fontenc"   t ("pdflatex"))
      (""     "CJKutf8"   nil ("pdflatex"))
      (""     "ifxetex"   nil)
      (""     "xeCJK"     nil ("xelatex", "xetex"))
      (""     "fontspec"  nil ("xelatex", "xetex", "lualatex", "luatex"))
      (""     "microtype"  nil) ; for typographic refinements
      (""     "graphicx"  t)
      (""     "xcolor"  t)
      ; ("nottoc,numbib"     "tocbibind" nil)
      ; corresponding to "setq org-latex-listings t"
      ; (""           "listings"   nil)
      ; but minted is better to use
      ("newfloat,cache=true"   "minted"   nil)
      (""     "grffile"   t)
      ; (""     "longtable" nil)
      (""     "mdframed" nil)   ; for creating blockquote
      (""     "float" nil)
      (""     "wrapfig"   nil)
      (""     "subfig"    nil)
      (""     "rotating"  nil)
      ("normalem" "ulem"  t)    ; strikeout
      (""     "xeCJKfntef" nil ("xelatex", "xetex"))
      (""     "textcomp"  t)
      (""     "capt-of"   nil)
      ("font={small},skip=1pt"     "caption"   nil)
      (""     "parskip"   nil)  ; better paragraph spacing
      (""     "booktabs"   nil) ; better table
	 )
  )

  ; packages to load at last
  (setq org-latex-packages-alist
    '(
      ;; (option, package, include-in-equation-preview? compilers)
      ; hyperref and cleverf should be the last packages to load
      ("" "hyperref"  nil)
      ("" "cleveref"  nil)
     )
  )

  ;; use minted as the default code block renderer
  (setq org-latex-listings 'minted
        org-latex-minted-options '(
          ("bgcolor" "bg")
          ("breaklines" "true")
          ("autogobble" "true")
          ;; ("fontsize" "\\small") ;; adjust by header \setminted{fontsize=\small}
          )
  )

  ; customized classes for latex export
  (setq org-latex-classes
               `(
                ("article"
                  ,(s-join "\n"
                      `(
                         ,my/org-latex-classes-common-header-passoptions
                         "\\documentclass[11pt,a4paper]{article}"
                         "[DEFAULT-PACKAGES]"
                         ,my/org-latex-classes-common-header-after-default-pkgs
                         "[EXTRA]"
                         "[PACKAGES]"))
                  ("\\section{%s}" . "\\section*{%s}")
                  ("\\subsection{%s}" . "\\subsection*{%s}")
                  ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                  ("\\paragraph{%s}" . "\\paragraph*{%s}")
                  ("\\subparagraph{%s}" . "\\subparagraph*{%s}"))
                ("book"
                  ,(s-join "\n"
                      `(
                         ,my/org-latex-classes-common-header-passoptions
                         "\\documentclass[11pt,a4paper,titlepage]{book}\n"
                         "[DEFAULT-PACKAGES]"
                         ,my/org-latex-classes-common-header-after-default-pkgs
                         "[EXTRA]"
                         "[PACKAGES]"))
                  ("\\chapter{%s}" . "\\chaper*{%s}")
                  ("\\section{%s}" . "\\section*{%s}")
                  ("\\subsection{%s}" . "\\subsection*{%s}")
                  ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                  ("\\paragraph{%s}" . "\\paragraph*{%s}")
                  ("\\subparagraph{%s}" . "\\subparagraph*{%s}"))
                ("report"
                  ,(s-join "\n"
                      `(
                         ,my/org-latex-classes-common-header-passoptions
                         "\\documentclass[11pt]{report}\n"
                         "[DEFAULT-PACKAGES]"
                         ,my/org-latex-classes-common-header-after-default-pkgs
                         "[EXTRA]"
                         "[PACKAGES]"))
                  ("\\chapter{%s}" . "\\chaper*{%s}")
                  ("\\section{%s}" . "\\section*{%s}")
                  ("\\subsection{%s}" . "\\subsection*{%s}")
                  ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                  ("\\paragraph{%s}" . "\\paragraph*{%s}")
                  ("\\subparagraph{%s}" . "\\subparagraph*{%s}"))
                ("beamer"
                  ,(s-join "\n"
                      `(
                         ,my/org-latex-classes-common-header-passoptions
                         "\\documentclass[ignorenonframetext,presentation]{beamer}"
                         "\\usepackage{beamerseminar}"
                         "[DEFAULT-PACKAGES]"
                         "% space between caption and table"
                         "\\captionsetup[table]{belowskip=-6pt}"
                         ,my/org-latex-classes-common-header-after-default-pkgs
                         "[EXTRA]"
                         "[PACKAGES]"))
                  ("\\section{%s}" . "\\section*{%s}")
                  ("\\subsection{%s}" . "\\subsection*{%s}"))
                ("beamerarticle"
                  ,(s-join "\n"
                      `(
                         ,my/org-latex-classes-common-header-passoptions
                         "\\documentclass[11pt,a4paper]{article}"
                         "\\usepackage{beamerarticle}"
                         "\\usepackage{beamerseminar}"
                         "[DEFAULT-PACKAGES]"
                         "\\usepackage{physics}"
                         ,my/org-latex-classes-common-header-after-default-pkgs
                         "[EXTRA]"
                         "[PACKAGES]"))
                  ("\\section{%s}" . "\\section*{%s}")
                  ("\\subsection{%s}" . "\\subsection*{%s}")
                  ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                  ("\\paragraph{%s}" . "\\paragraph*{%s}")
                  ("\\subparagraph{%s}" . "\\subparagraph*{%s}"))
                )
  )
)

(use-package! ox-beamer
  :bind
  ("C-c x L" . org-beamer-export-to-latex)
  ("C-c x O" . org-beamer-export-to-pdf)
  :config
  ; default 3rd level heading as frame.
  ; 1st and 2nd are sec and subsec
  (setq org-beamer-frame-level 3)
)

(use-package! ox-icalendar
  :after ox
  :custom
  ; calendar name of org-agenda combined export
  (org-icalendar-combined-name        "MYZ org agenda")
  (org-icalendar-combined-agenda-file (expand-file-name "org.ics" org-directory))
  (org-icalendar-combined-description "Calendar entries from Emacs org-mode")
  (org-icalendar-use-scheduled '(event-if-todo-not-done todo-start))
  ; before finding the way to set alarm per entry, use a global alarm time
  (org-icalendar-alarm-time 5)
  ; honor noexport tag when exporting
  (org-icalendar-exclude-tags (list "noexport"))
  ; NOTE: Timestamp is also added to the summary, which is redundant in icalendar
  ;       A hook might be useful to remove before the export.
  )

;; ================================================
;; Markdown support
;;
;; - footnotes
;; - CDLaTeX math symbols
;; ================================================

(defun my/markdown-ts-footnote-definition-p (beg end)
  "Return non-nil if the label from BEG to END starts a footnote definition."
  (and (eq (char-after end) ?:)
       (save-excursion
         (goto-char beg)
         (looking-back "^ \\{0,3\\}" (line-beginning-position)))))

(defun my/markdown-ts-follow-footnote (button)
  "Jump between a footnote reference and its definition in this buffer."
  (let* ((label (button-label button))
         (from (button-start button))
         (back (my/markdown-ts-footnote-definition-p from (button-end button)))
         (case-fold-search nil)
         (targets
          (save-excursion
            (goto-char (point-min))
            (cl-loop while (search-forward label nil t)
                     for beg = (match-beginning 0)
                     for def = (my/markdown-ts-footnote-definition-p beg (point))
                     ;; Check for a real button even on lines not yet displayed.
                     do (font-lock-ensure (line-beginning-position) (line-end-position))
                     when (and (not (eq back def))
                               (eq (get-text-property beg 'action)
                                   #'my/markdown-ts-follow-footnote))
                     collect beg)))
         ;; Return to the original reference when several share the label.
         (target (if (memq (mark t) targets) (mark t) (car targets))))
    (unless target
      (user-error "No matching %s for %s" (if back "reference" "definition") label))
    (push-mark from t)
    (goto-char target)))

(defun my-markdown-ts-footnote-button (node _override start end &rest _)
  "Make each footnote label in NODE clickable."
  ;; Adjacent references like [^1][^2] form a single full_reference_link.
  (let ((beg (treesit-node-start node))
        (limit (treesit-node-end node)))
    (when (and (<= start beg) (<= limit end)
               (string-match-p (rx bos (+ "[^" (+ (not (any "[] \t\n"))) "]") eos)
                               (treesit-node-text node t)))
      (save-excursion
        (goto-char beg)
        (while (search-forward "]" limit t)
          (make-text-button beg (point)
                            'action #'my/markdown-ts-follow-footnote
                            'help-echo "Jump between footnote and reference")
          (setq beg (point)))))))

(defun my/markdown-ts-enable-footnotes ()
  "Replace the default file links on footnote labels with local jumps."
  (treesit-add-font-lock-rules
   (treesit-font-lock-rules
    :language 'markdown-inline :feature 'paragraph-inline
    '([(shortcut_link) (full_reference_link)] @my-markdown-ts-footnote-button)
    :language 'markdown :feature 'paragraph
    '((link_reference_definition (link_label) @my-markdown-ts-footnote-button)))))

(add-hook 'markdown-ts-mode-hook #'my/markdown-ts-enable-footnotes)

(defun my/markdown-dollar-math-p ()
  "Return non-nil between paired Markdown math delimiters, even in empty math."
  (save-excursion
    (save-match-data
      (let* ((pos (point))
             (boundary (rx "\n" (* blank) "\n"))
             (end (save-excursion (re-search-forward boundary nil 'move) (point)))
             open)
        (re-search-backward boundary nil 'move)
        (if (derived-mode-p 'markdown-ts-mode)
            (let ((treesit-auto-install-grammar nil))
              (treesit-update-ranges (point) end))
          (syntax-propertize end))
        ;; Stop at point so an empty $|$ is read as two separate delimiters.
        (while (re-search-forward (rx (or "\\\\" "\\$" (group (or "$$" "$")))) pos t)
          (when-let* ((delim (match-string-no-properties 1))
                      ((not (markdown-math-labels--literal-p (match-beginning 1)))))
            (cond ((equal delim "$$")
                   (setq open (unless (equal open "$$") delim)))
                  ((not (equal open "$$"))
                   ;; A space before $ can start a new formula after a price.
                   (setq open (and (not (looking-at-p (rx space)))
                                   (or (not open)
                                       (memq (char-before (match-beginning 1)) '(?\s ?\t ?\n)))
                                   "$"))))))
        (goto-char pos)
        (and open
             (re-search-forward (rx point (* (or (not (any "$\\`")) (seq "\\" nonl)))
                                    (group (or "$$" "$"))) end t)
             (equal open (match-string 1))
             (or (equal open "$$") (not (looking-at-p (rx digit))))
             (not (markdown-math-labels--literal-p pos))
             (not (markdown-math-labels--literal-p (match-beginning 1))))))))

(defun my/markdown-cdlatex-symbol ()
  "Read a CDLaTeX symbol without adding another pair of delimiters."
  (interactive)
  (require 'texmathp)
  (require 'cdlatex)
  ;; TeX's own math check also counts dollar signs in Markdown code.
  (cl-letf (((symbol-function 'cdlatex-ensure-math) #'ignore))
    (cdlatex-math-symbol)))

(map! :map (markdown-mode-map gfm-mode-map markdown-ts-mode-map)
      :i "`" (cmds! (my/markdown-dollar-math-p) #'my/markdown-cdlatex-symbol))

;; ================================================
;; PDF tools configuration
;;
;; - pdf-view
;; - pdf-tools
;; ================================================
(after! pdf-view
  (map! :map pdf-view-mode-map
        :nv "z g"        #'pdf-view-goto-page
        :nv "z r"        #'image-rotate       ;; rotate the page (defined in image.el)
        :nv "SPC a a l"  #'pdf-annot-list-annotations
        :nv "SPC a a h"  #'pdf-annot-add-highlight-markup-annotation
        :nv "SPC a a u"  #'pdf-annot-add-underline-markup-annotation
        )
)

(after! pdf-tools
  :config
  ;; activate when opening pdf, otherwise the evil keybindings will not work
  (pdf-loader-install)
)

;; ================================================
;; LaTeX (not limited to using it in org)
;;
;; - cdlatex
;; ================================================
(after! cdlatex
  (setf (alist-get ?+ cdlatex-math-symbol-alist)
        '("\\cup" "\\dagger"))
  (cdlatex-reset-mode))

;; ================================================
;; RSS
;;
;; - elfeed
;; - elfeed-org
;; ================================================
(after! elfeed
  ;; override default 2-week-ago filter by doom emacs
  (setq elfeed-search-filter "")
)

(use-package! elfeed-org
  :after org
  :preface
  (setq rmh-elfeed-org-files `(,(expand-file-name "etc/elfeed.org" org-directory)))
)


;; ================================================
;; Project management and version control
;;
;; - magit
;; - diff-hl
;; - projectile
;; ================================================
(use-package! magit
  :config
  ;; resolve "cannot switch buffers in a dedicated window" when opening the diff of a commit
  ;; while treemac is active, from https://github.com/magit/magit/issues/4034
  (defun my/magit-display-buffer (buffer)
    (if (and git-commit-mode
             (with-current-buffer buffer
               (derived-mode-p 'magit-diff-mode)))
        (display-buffer buffer '((display-buffer-pop-up-window
                                  display-buffer-use-some-window
                                  display-buffer-below-selected)
                                 (inhibit-same-window . t)))
      (magit-display-buffer-traditional buffer)))

  (setq magit-display-buffer-function #'my/magit-display-buffer)

  (magit-add-section-hook 'magit-status-sections-hook
                          #'magit-insert-worktrees
                          #'magit-insert-status-headers t)

  (defun my/magit-read-worktree-directory (prompt branch)
    "Default to .worktrees/BRANCH under the main worktree."
    (let ((main (caar (magit-list-worktrees))))
      (read-directory-name prompt (file-name-as-directory main) nil nil
                           (file-name-as-directory (concat ".worktrees/" branch)))))

  (setq magit-read-worktree-directory-function #'my/magit-read-worktree-directory)
)

;; do not ask confirm for stage/revert
(after! diff-hl
  (setq diff-hl-ask-before-revert-hunk nil))

(use-package! projectile
  :custom
  (projectile-project-search-path (list "~/projects"))
  ;; :config
  ;; (map! :leader
  ;;       (:prefix-map "p"
  ;;        :desc "Switch to project"  "p"  'projectile-switch-project))
)

;(with-eval-after-load 'doom-modeline
;  ;; Replace doom-modeline's 'media modeline with a simpler one
;  (doom-modeline-def-modeline 'media
;    '(bar window-number buffer-size buffer-info)   ;; left side (no media-info)
;    '(misc-info major-mode process vcs))           ;; right side
;  ;; Apply it to image-mode buffers
;  (add-hook 'image-mode-hook
;            (lambda () (doom-modeline-set-modeline 'media t))))

;; ================================================
;; Blogging
;;
;; - easy-hugo
;; ================================================
;; (use-package! easy-hugo
;;   :config
;;   (easy-hugo-enable-menu)
;; )

;; ================================================
;; Programming
;;
;; - devdocs : API documentation
;; ================================================
(use-package! devdocs)

;; ================================================
;; Local packages
;;
;; - qe-modes
;; - markdown-math-labels: math labels audit in markdown
;; ================================================
(use-package! qe-modes)

;; Minor mode to provide math labels for completion and reference framework in markdown
(use-package! markdown-math-labels
  ;; gfm-mode also runs markdown-mode-hook.
  :hook
  ((markdown-mode . markdown-math-labels-mode)
   (markdown-ts-mode . markdown-math-labels-mode))
  :config
  ;; Doom normally tries a dictionary first in text buffers.
  (when (modulep! :tools lookup)
    (defun my/markdown-math-definition (id)
      (when (markdown-math-labels-xref-backend)
        (+lookup-xref-definitions-backend-fn id)))

    (defun my/markdown-math-references (id)
      (when (markdown-math-labels-xref-backend)
        (or (+lookup-xref-references-backend-fn id)
            (progn
              (message "No equation references to %s in this buffer" id)
              'deferred))))

    (set-lookup-handlers! 'markdown-math-labels-mode
      :definition #'my/markdown-math-definition
      :references #'my/markdown-math-references)))
