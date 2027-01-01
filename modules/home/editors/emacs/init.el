;;; -*- lexical-binding: t -*-

(use-package use-package
  :if (daemonp)
  :custom (use-package-always-demand t))

(use-package doom-themes
  :custom
  (doom-themes-enable-bold t)
  (doom-themes-enable-italic t)
  :config
  (load-theme 'catppuccin t)
  ;; Corrects (and improves) org-mode's native fontification.
  (doom-themes-org-config))

(defun pope-set-background-alpha (val)
  (interactive "nAlpha: ")
  (set-frame-parameter nil 'alpha-background val)
  (add-to-list 'default-frame-alist `(alpha-background . ,val)))

(setq custom-file "~/.emacs.d/custom.el")
(load custom-file t)

(use-package emacs
  :custom
  ;; Editing
  (fill-column 78)
  (editorconfig-mode t)
  (global-auto-revert-non-file-buffers t)
  (global-auto-revert-mode t)
  ;; Save files
  (recentf-mode t)
  (save-place-mode t)
  ;; Performance
  (read-process-output-max (* 1024 1024))
  (global-so-long-mode t)
  (bidi-inhibit-bpa t)
  ;; Minibuffer
  (minibuffer-prompt-properties
   '(read-only t cursor-intangible t face minibuffer-prompt))
  ;; Tab complete
  (tab-always-indent 'complete)
  (text-mode-ispell-word-completion nil)
  ;; UI
  (display-line-numbers-grow-only t)
  (display-line-numbers-type 'relative)
  (display-line-numbers-width 3)
  (confirm-kill-emacs 'y-or-n-p) ; Less typing when quitting
  (column-number-mode t)
  (global-display-line-numbers-mode +1)
  (global-hl-line-mode t)
  (global-visual-line-mode t)
  (ring-bell-function 'ignore)
  (winner-mode t)
  ;; Scrolling
  (mouse-wheel-scroll-amount
   '(3
     ((shift) . hscroll)
     ((meta))
     ((control meta) . global-text-scale)
     ((control) . text-scale)))
  (fast-but-imprecise-scrolling t)
  (scroll-conservatively 101)
  ;; Programming
  (compilation-scroll-output 'first-error)
  (project-vc-extra-root-markers '("flake.nix"))
  :init
  ;; Save files
  (setq auto-save-file-name-transforms `((".*" "~/.emacs.d/auto-saves/" t))
        backup-directory-alist         `(("." . "~/.emacs.d/backups/"))
        lock-file-name-transforms      `((".*" "~/.emacs.d/lockfiles/" t)))
  ;; Performance
  (setq-default bidi-display-reordering 'left-to-right
                bidi-paragraph-direction 'left-to-right)
  :hook
  ;; Editing
  (after-init . which-key-mode)
  ;; Minibuffer
  (minibuffer-setup-hook . cursor-intangible-mode))

(use-package expand-region
  :bind ("M-SPC" . er/expand-region))

(use-package multiple-cursors
  :bind
  ("C-S-c C-S-c"  . mc/edit-lines)
  ("C->"          . mc/mark-next-like-this)
  ("C-<"          . mc/mark-previous-like-this)
  ("C-c C-<"      . mc/mark-all-like-this))

(use-package desktop
  :if (or (display-graphic-p) (daemonp))
  :init
  (desktop-save-mode 1)
  :custom
  (desktop-save t)
  (desktop-load-locked-desktop 'check-pid)
  (desktop-path (list user-emacs-directory))
  (desktop-base-file-name "emacs.desktop"))

(use-package xclip
  :if (and (or (not (display-graphic-p)) (daemonp))
           (or (executable-find "wl-copy")
               (executable-find "xclip")
               (executable-find "xsel")
               (executable-find "pbcopy")))
  :custom (xclip-mode t))

(use-package clipetty
  :if (or (not (display-graphic-p)) (daemonp))
  :custom (global-clipetty-mode t))

(use-package evil
  :commands (evil-mode))

(use-package minibuffer
  :custom
  (completion-auto-help 'visible)
  (completion-auto-select t) ;; Show completion on first call
  (completion-show-help nil) ;; Skip docs for M-<down>, M-<up>, M-<RET>
  (completion-show-inline-help t)
  (completions-detailed t)
  (completions-max-height 20)
  (completions-sort 'historical)
  ;; Yo dawg, I heard you like minibuffers.
  (enable-recursive-minibuffers t))

(use-package vertico
  :custom
  (vertico-cycle t)
  (vertico-resize nil)
  (vertico-mode t))

(use-package vertico-directory
  :after vertico
  :bind (:map vertico-map
              ("RET"   . vertico-directory-enter)
              ("DEL"   . vertico-directory-delete-char)
              ("M-DEL" . vertico-directory-delete-word))
  :hook
  (rfn-eshadow-update-overlay . vertico-directory-tidy))

;; Enable saving of minibuffer history
(use-package savehist
  :custom (history-delete-duplicates t)
  :hook (after-init . savehist-mode))

(use-package simple
  :custom
  ;; Hide commands in M-x that are incompatible for the current mode.
  (read-extended-command-predicate #'command-completion-default-include-p))

(use-package crm
  :if (< emacs-major-version 31)
  :init
  ;; Add prompt indicator to `completing-read-multiple'.
  ;; We display [CRM<separator>], e.g., [CRM,] if the separator is a comma.
  (advice-add #'completing-read-multiple :filter-args
              (lambda (args)
                (cons (format "[CRM%s] %s"
                              (string-replace "[ \t]*" "" crm-separator)
                              (car args))
                      (cdr args)))))

(use-package marginalia
  :demand t
  :bind (:map minibuffer-local-map
              ("M-A" . marginalia-cycle))
  :custom (marginalia-mode t))

(use-package orderless
  :custom
  ;; These are minibuffer custom variables, but tailored for orderless
  (completion-styles '(orderless basic))
  (completion-category-overrides
   '((file (styles basic partial-completion)))))

(use-package consult
  :bind (:map global-map
              ("M-s M-r" . consult-recent-file)
              ("M-s M-g" . consult-ripgrep)
              ("M-s M-f" . consult-fd)
              ("M-s M-o" . consult-outline)
              ("M-s M-i" . consult-imenu)
              ("M-s M-l" . consult-line)
              ("M-s M-b" . consult-buffer)))

(use-package embark
  :bind (("C-."    . embark-act)       ;; pick some comfortable binding
         ("C-;"    . embark-dwim)      ;; good alternative: M-.
         ("C-h B"  . embark-bindings)  ;; alternative for `describe-bindings'
         :map embark-identifier-map
         ("%" . query-replace))
  :init
  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)
  :config
  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none))))
  (with-eval-after-load 'eglot
    (defvar-keymap pope--embark-eglot-identifier-map
      :parent embark-identifier-map
      "R" #'eglot-rename
      "c" #'eglot-code-actions)
    (push #'embark--allow-edit
          (alist-get #'eglot-rename embark-target-injection-hooks))
    (push #'embark--ignore-target
          (alist-get #'eglot-code-actions embark-target-injection-hooks))
    (let ((setup (lambda ()
                   (if (eglot-managed-p)
                       (setq-local embark-keymap-alist
                                   (cons '(identifier . pope--embark-eglot-identifier-map)
                                         (default-value 'embark-keymap-alist)))
                     (kill-local-variable 'embark-keymap-alist)))))
      (add-hook 'eglot-managed-mode-hook setup)
      (dolist (buf (buffer-list))
        (with-current-buffer buf
          (when (eglot-managed-p)
            (funcall setup)))))))

(use-package embark-consult
  :after (embark consult))

(use-package corfu
  :custom
  (corfu-cycle t)
  ;; Fixes a bug for me where the first item is wonky
  (corfu-preselect 'prompt)
  :init
  (global-corfu-mode 1)
  :config
  (corfu-history-mode 1)
  (corfu-popupinfo-mode 1))

(use-package cape
  :bind ("C-c p" . cape-prefix-map)
  :init
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-elisp-block))

(use-package completion-preview
  :hook ((prog-mode . completion-preview-mode)
         (text-mode . completion-preview-mode))
  :custom
  (completion-preview-idle-delay 0.2)
  :bind (:map completion-preview-active-mode-map
              ("M-n" . completion-preview-next-candidate)
              ("M-p" . completion-preview-prev-candidate))
  :config
  ;; Org binds its own self-insert/delete commands instead of
  ;; `self-insert-command' / `delete-backward-char'.
  (dolist (cmd '(org-self-insert-command
                 org-delete-backward-char))
    (add-to-list 'completion-preview-commands cmd))
  ;; Avoid showing inline ghost text while Corfu's popup is already active.
  (add-hook 'completion-preview-inhibit-functions
            (lambda () (bound-and-true-p completion-in-region-mode))))

(use-package treesit
  :custom
  (treesit-enabled-modes t)
  (treesit-font-lock-level 4))

(defun pope--enable-diff-hl ()
  "Enable `global-diff-hl-mode' on the first visited file."
  (remove-hook 'find-file-hook #'pope--enable-diff-hl)
  (global-diff-hl-mode 1))

(use-package diff-hl
  :custom
  (diff-hl-update-async t)
  (diff-hl-global-modes '(not image-mode org-mode markdown-mode markdown-ts-mode))
  :hook
  ((find-file . pope--enable-diff-hl)
   (magit-post-refresh . diff-hl-magit-post-refresh))
  :config
  ;; Keep fringes for GUI frames (including `emacsclient -c' on a daemon);
  ;; only switch globally to margin mode in standalone terminal sessions.
  (unless (or (display-graphic-p) (daemonp))
    (diff-hl-margin-mode 1)))

(defun pope--nerd-icons-setup-frame ()
  "Configure Nerd Font charsets on graphical client frames."
  (when (display-graphic-p)
    (nerd-icons-set-font)))

(use-package nerd-icons
  :demand t
  :config
  (if (daemonp)
      (add-hook 'server-after-make-frame-hook #'pope--nerd-icons-setup-frame)
    (when (display-graphic-p)
      (nerd-icons-set-font))))

(use-package nerd-icons-dired
  :after (dired nerd-icons)
  :hook (dired-mode . nerd-icons-dired-mode))

(use-package nerd-icons-ibuffer
  :after (ibuffer nerd-icons)
  :hook (ibuffer-mode . nerd-icons-ibuffer-mode))

(use-package nerd-icons-corfu
  :after (corfu nerd-icons)
  :config (add-to-list 'corfu-margin-formatters
                       #'nerd-icons-corfu-formatter))

(use-package nerd-icons-completion
  :demand t  ;; nerd-icons-completion-mode needs to run before hooks
  :after (marginalia nerd-icons)
  :hook (marginalia-mode . nerd-icons-completion-marginalia-setup)
  :config (nerd-icons-completion-mode))

(use-package ligature
  :if (or (display-graphic-p) (daemonp))
  :hook (prog-mode . ligature-mode)
  :config
  ;; Enable all ligatures in programming modes
  (ligature-set-ligatures
   'prog-mode
   '("|||>" "<|||" "<==>" "<!--" "####" "~~>" "***" "||=" "||>"
     ":::" "::=" "=:=" "===" "==>" "=!=" "=>>" "=<<" "=/=" "!=="
     "!!." ">=>" ">>=" ">>>" ">>-" ">->" "->>" "-->" "---" "-<<"
     "<~~" "<~>" "<*>" "<||" "<|>" "<$>" "<==" "<=>" "<=<" "<->"
     "<--" "<-<" "<<=" "<<-" "<<<" "<+>" "</>" "###" "#_(" "..<"
     "..." "+++" "/==" "///" "_|_" "www" "&&" "^=" "~~" "~@" "~="
     "~>" "~-" "**" "*>" "*/" "||" "|}" "|]" "|=" "|>" "|-" "{|"
     "[|" "]#" "::" ":=" ":>" ":<" "$>" "==" "=>" "!=" "!!" ">:"
     ">=" ">>" ">-" "-~" "-|" "->" "--" "-<" "<~" "<*" "<|" "<:"
     "<$" "<=" "<>" "<-" "<<" "<+" "</" "#{" "#[" "#:" "#=" "#!"
     "##" "#(" "#?" "#_" "%%" ".=" ".-" ".." ".?" "+>" "++" "?:"
     "?=" "?." "??" ";;" "/*" "/=" "/>" "//" "__" "(*" "*)"
     "\\\\" "://")))

;; TODO(pope): Re-consider enabling `ultra-scroll' on Linux `emacs-pgtk'
;; (Wayland trackpads) instead of gating only to macOS.
(use-package ultra-scroll
  :if (eq system-type 'darwin)
  :custom
  (scroll-margin 0) ;; Required for smooth scrolling
  :config
  (ultra-scroll-mode 1))

(use-package xt-mouse
  :if (or (not (display-graphic-p)) (daemonp))
  :config
  (xterm-mouse-mode 1))

(use-package indent-bars
  :commands (indent-bars-mode)
  :custom
  (indent-bars-color '(highlight :face-bg t :blend 0.2))
  (indent-bars-highlight-current-depth '(:blend 0.5))
  (indent-bars-pad-frac 0.1)
  (indent-bars-pattern ".")
  (indent-bars-starting-column 0)
  (indent-bars-treesit-support t)
  (indent-bars-width-frac 0.1)
  (indent-bars-zigzag nil)
  :config (require 'indent-bars-ts))

(use-package doom-modeline
  :custom
  (doom-modeline-buffer-encoding 'nondefault)
  (doom-modeline-minor-modes t)
  :hook
  (after-init . doom-modeline-mode))

(use-package minions
  :hook
  (after-init . minions-mode))

(use-package dired
  :custom
  (dired-dwim-target t)
  :hook
  (dired-mode . dired-hide-details-mode))

(dolist (pair '((nix-mode      . nix-ts-mode)
                (protobuf-mode . protobuf-ts-mode)
                (zig-mode      . zig-ts-mode)))
  (add-to-list 'major-mode-remap-alist pair))
(add-to-list 'treesit-extra-load-path
             (expand-file-name "tree-sitter" user-emacs-directory))

(use-package odin-ts-mode
  :mode "\\.odin\\'")
(use-package soy-ts-mode
  :mode "\\.soy\\'")

(defun pope--c-ts-highlight-macro-body ()
  "Inject a local C parser into macro bodies (`preproc_arg`) and dim `\\`."
  (when (treesit-ready-p 'c t)
    (setq-local treesit-range-settings
                (append
                 treesit-range-settings
                 (treesit-range-rules
                  :embed 'c
                  :host 'c
                  :local t
                  '((preproc_arg) @capture))))
    (treesit-update-ranges)
    (font-lock-add-keywords nil '(("\\\\$" 0 'shadow keep)))))

(use-package c-ts-mode
  :hook (c-ts-mode . pope--c-ts-highlight-macro-body))

(defun pope--eglot-format-buffer-on-save ()
  "Format buffer before saving if supported by the language server."
  (when (and (bound-and-true-p eglot--managed-mode)
             (eglot-managed-p)
             (eglot-server-capable :documentFormattingProvider))
    (ignore-errors (eglot-format-buffer))))

(defun pope--eglot-ensure-formatting ()
  (if (eglot-managed-p)
      (add-hook 'before-save-hook #'pope--eglot-format-buffer-on-save nil t)
    (remove-hook 'before-save-hook #'pope--eglot-format-buffer-on-save t)))

(use-package eglot
  :custom
  (eglot-autoshutdown t)
  (eglot-sync-connect nil)
  (eglot-events-buffer-config '(:size 0 :format full))
  :hook ((c-ts-mode     . eglot-ensure)
         (c++-ts-mode   . eglot-ensure)
         (cmake-ts-mode . eglot-ensure)
         (dart-mode     . eglot-ensure)
         (go-ts-mode    . eglot-ensure)
         (nix-ts-mode   . eglot-ensure)
         (odin-ts-mode  . eglot-ensure)
         (rust-ts-mode  . eglot-ensure)
         (zig-ts-mode   . eglot-ensure))
  :config
  (add-to-list 'eglot-server-programs '(nix-ts-mode . ("nixd")))
  (add-hook 'eglot-managed-mode-hook #'pope--eglot-ensure-formatting))

(use-package direnv
  :custom (direnv-mode t))

(use-package ansi-color
  :hook (compilation-filter . ansi-color-compilation-filter))

(use-package vterm
  :commands (vterm)
  :hook
  (vterm-mode . (lambda ()
                  (display-line-numbers-mode -1)
                  (visual-line-mode -1)
                  (toggle-truncate-lines 1))))

(use-package emacs
  :custom-face
  (default ((t (:family "Monospace"))))
  (fixed-pitch ((t (:family "Monospace"))))
  (variable-pitch ((t (:family "Sans Serif" :height 1.2)))))

(use-package olivetti
  :commands (olivetti-mode)
  :custom
  (olivetti-body-width 100))

(defun pope-set-document-faces (&optional _theme)
  (interactive)
  ;; Ensure line numbers have fixed pitchs so that left alignment
  ;; isn't wonky
  (set-face-attribute 'line-number nil :inherit 'fixed-pitch :height 0.9)
  (set-face-attribute 'line-number-current-line nil
                      :inherit 'fixed-pitch :height 0.9)

  ;; org-mode faces. If one face exists, set them all
  (when (facep 'org-default)
    (dolist (face '((org-level-1 . 1.35)
                    (org-level-2 . 1.3)
                    (org-level-3 . 1.2)
                    (org-level-4 . 1.1)
                    (org-level-5 . 1.1)
                    (org-level-6 . 1.1)
                    (org-level-7 . 1.1)
                    (org-level-8 . 1.1)))
      (set-face-attribute (car face) nil :weight 'bold :height (cdr face)))
    (set-face-attribute 'org-document-title nil :weight 'bold :height 1.8)
    (set-face-attribute 'org-block nil :inherit 'fixed-pitch)
    (set-face-attribute 'org-code nil :inherit '(shadow fixed-pitch))
    (set-face-attribute 'org-verbatim nil :inherit '(shadow fixed-pitch))
    (set-face-attribute 'org-table nil :inherit 'fixed-pitch)
    (set-face-attribute 'org-special-keyword nil
                        :inherit '(font-lock-comment-face fixed-pitch))
    (set-face-attribute 'org-meta-line nil
                        :inherit '(font-lock-comment-face fixed-pitch))
    (set-face-attribute 'org-checkbox nil :inherit 'fixed-pitch))

  ;; markdown-ts-mode faces
  (when (facep 'markdown-ts-heading-1)
    (dolist (pair '((markdown-ts-heading-1 . org-level-1)
                    (markdown-ts-heading-2 . org-level-2)
                    (markdown-ts-heading-3 . org-level-3)
                    (markdown-ts-heading-4 . org-level-4)
                    (markdown-ts-heading-5 . org-level-5)
                    (markdown-ts-heading-6 . org-level-6)))
      (set-face-attribute (car pair) nil :inherit (cdr pair)))
    (set-face-attribute 'markdown-ts-code-block-markup-hidden nil
                        :inherit 'org-block :background 'unspecified)
    (set-face-attribute 'markdown-ts-table-header nil
                        :inherit 'markdown-ts-table :weight 'bold)
    (set-face-attribute 'markdown-ts-table-delimiter-cell nil
                        :inherit '(markdown-ts-table shadow))
    (when (facep 'markdown-ts-appear-table)
      (set-face-attribute 'markdown-ts-appear-table nil :inherit 'fixed-pitch))))

(add-hook 'enable-theme-functions #'pope-set-document-faces)
(pope-set-document-faces)

(use-package org
  :custom
  (org-hide-leading-stars t)
  (org-hide-emphasis-markers t)
  (org-pretty-entities t)
  :hook
  (org-mode . variable-pitch-mode)
  (org-mode . (lambda ()
                (olivetti-mode t)
                (org-modern-mode t)
                (display-line-numbers-mode -1)
                (when (bound-and-true-p indent-bars-mode)
                  (indent-bars-mode -1))))
  :config
  (pope-set-document-faces))

(use-package org-indent
  :after org
  :config
  (set-face-attribute 'org-indent nil :inherit '(org-hide fixed-pitch)))

(use-package markdown-ts-mode
  :mode ("\\.md\\'" "\\.markdown\\'")
  :custom
  (markdown-ts-fontify-code-blocks-natively t)
  (markdown-ts-hide-markup t)
  (markdown-ts-table-auto-align t)
  :hook
  (markdown-ts-mode . (lambda ()
                        (variable-pitch-mode t)
                        (olivetti-mode t)
                        (display-line-numbers-mode -1)
                        (when (bound-and-true-p indent-bars-mode)
                          (indent-bars-mode -1))))
  :config
  ;; Ensure `org-level-*' and `org-block' faces exist even if Org has not
  ;; loaded yet, so `markdown-ts-*' inherits theme colors and heading sizes.
  (require 'org-faces)
  (pope-set-document-faces))

(defun pope--markdown-merman-render (_language code theme callback)
  "Render Mermaid CODE with `merman-svg' using THEME, then invoke CALLBACK.
_LANGUAGE is supplied by `markdown-ts-appear-diagram-renderers'.
Return a zero-argument cancellation function."
  (let* ((directory (make-temp-file "markdown-ts-appear-merman-" t))
         (default-directory (file-name-as-directory directory))
         (input (expand-file-name "diagram.mmd" directory))
         (output (expand-file-name "diagram.svg" directory))
         (log (generate-new-buffer " *markdown-ts-appear-merman*"))
         (cleanup (lambda ()
                    (when (buffer-live-p log) (kill-buffer log))
                    (ignore-errors (delete-directory directory t)))))
    (condition-case err
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (with-temp-file input (insert code)))
          (let ((process
                 (make-process
                  :name "markdown-ts-appear-diagram-merman"
                  :buffer log
                  :noquery t
                  :connection-type 'pipe
                  :coding 'utf-8-unix
                  :command (list "merman-svg" input theme output)
                  :sentinel
                  (lambda (proc _event)
                    (when (memq (process-status proc) '(exit signal))
                      (set-process-sentinel proc #'ignore)
                      (unwind-protect
                          (let (svg error)
                            (condition-case err
                                (if (and (zerop (process-exit-status proc))
                                         (file-readable-p output))
                                    (with-temp-buffer
                                      (set-buffer-multibyte nil)
                                      (insert-file-contents-literally output)
                                      (setq svg (buffer-string)))
                                  (setq error
                                        (with-current-buffer log
                                          (string-trim (buffer-string)))))
                              (error (setq error (error-message-string err))))
                            (funcall callback svg error))
                        (funcall cleanup)))))))
            (lambda ()
              (when (process-live-p process)
                (signal-process process 'SIGTERM)))))
      (error
       (funcall cleanup)
       (funcall callback nil (error-message-string err))
       nil))))

(use-package markdown-ts-appear
  :commands (markdown-ts-appear-mode)
  :init
  (add-hook 'markdown-ts-mode-hook #'markdown-ts-appear-mode 10)
  :custom
  (markdown-ts-appear-diagram-renderers
   (when (and (image-type-available-p 'svg)
              (executable-find "merman-svg"))
     '(("mermaid" . pope--markdown-merman-render))))
  :config
  (pope-set-document-faces))

(defun pope--markdown-prefix-width (beg end)
  "Return displayed column width between BEG and END, respecting `display'."
  (let ((pos beg)
        (width 0))
    (while (< pos end)
      (let* ((disp (get-text-property pos 'display))
             (next (next-single-property-change pos 'display nil end)))
        (setq width (+ width
                       (if (stringp disp)
                           (string-width disp)
                         (string-width
                          (buffer-substring-no-properties pos next))))
              pos next)))
    width))

(defun pope--markdown-clear-list-wrap (beg end)
  "Clear list `wrap-prefix' properties set by `pope--markdown-fontify-list-wrap'."
  (with-silent-modifications
    (let ((pos beg))
      (while (< pos end)
        (let ((next (next-single-property-change
                     pos 'pope--markdown-list-wrap nil end)))
          (when (get-text-property pos 'pope--markdown-list-wrap)
            (remove-text-properties
             pos next '(wrap-prefix nil pope--markdown-list-wrap nil)))
          (setq pos next))))))

(defun pope--markdown-fontify-list-wrap (node _override start end &rest _)
  "Set fixed-pitch `wrap-prefix' on paragraph lines directly inside list NODE."
  (unless (treesit-parent-until node "\\`block_quote\\'" t)
    (save-excursion
      (let ((count (treesit-node-child-count node)))
        (dotimes (i count)
          (let ((child (treesit-node-child node i)))
            (when (equal (treesit-node-type child) "paragraph")
              (let ((pstart (treesit-node-start child))
                    (pend (treesit-node-end child)))
                (when (and (< pstart end) (> pend start))
                  (goto-char (max start pstart))
                  (forward-line 0)
                  (let ((limit (min end pend)))
                    (while (< (point) limit)
                      (let* ((bol (point))
                             (eol (pos-eol))
                             (text-beg
                              (if (and (<= bol pstart) (< pstart eol))
                                  pstart
                                (save-excursion
                                  (skip-chars-forward " \t" eol)
                                  (point)))))
                        (when (and (< text-beg eol) (> text-beg bol))
                          (add-face-text-property bol text-beg 'fixed-pitch t)
                          (let ((width (pope--markdown-prefix-width bol text-beg)))
                            (add-text-properties
                             bol eol
                             (list 'wrap-prefix
                                   (propertize (make-string width ?\s)
                                               'face 'fixed-pitch)
                                   'pope--markdown-list-wrap t)))))
                      (forward-line 1))))))))))))

(defun pope--markdown-enable-list-wrap ()
  "Enable hanging-indent `wrap-prefix' on list items in `markdown-ts-mode'."
  (when (treesit-parser-list nil 'markdown)
    (treesit-add-font-lock-rules
     (treesit-font-lock-rules
      :language 'markdown
      :feature 'pope-list-wrap
      :override t
      '((list_item) @pope--markdown-fontify-list-wrap)))
    (add-function :before (local 'font-lock-unfontify-region-function)
                  #'pope--markdown-clear-list-wrap)))

(add-hook 'markdown-ts-mode-hook #'pope--markdown-enable-list-wrap 5)
