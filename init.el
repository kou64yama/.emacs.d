;;; init.el --- Personal Emacs configuration -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Conventions for editing this file:
;; - Keep hand-written configuration in `init.el` organized by `;;;` sections;
;;   `custom.el` is managed by Emacs Customize.
;; - Group package settings in `use-package` declarations (with `:ensure nil`
;;   for built-in packages), keeping each package's options with its package.
;; - Use `:after` to order loading when appropriate; it does not load its
;;   dependencies, so arrange their loading separately when required.
;; - `use-package` declaration order: conditions and loading, :preface,
;;   :commands, :mode, :bind, :hook, :custom, :init, then :config.
;; - Prefer `:custom` for customizable variables; reserve `:init`/`:config`
;;   for imperative setup, hooks, and advice.
;; - Resolve paths under `user-emacs-directory` with `expand-file-name`.
;; - Defer loading where practical and avoid unnecessary eager `require` calls.

;;; Startup and package management

(when (< emacs-major-version 31)
  (error "This configuration requires Emacs 31 or later"))

(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(load custom-file :noerror)
(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))

;; Configure TLS before package initialization can download anything.
(require 'homebrew)
(when-let* ((prefix (homebrew-prefix))
            (certificate (expand-file-name "etc/ca-certificates/cert.pem" prefix))
            ((file-readable-p certificate)))
  (require 'gnutls)
  (add-to-list 'gnutls-trustfiles certificate))

(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(package-initialize)

(require 'use-package)
(setq use-package-always-ensure t)

;;; Encrypted authentication

(use-package age
  :demand t
  :custom
  (age-default-identity (expand-file-name "~/.config/age/identity.txt"))
  (age-default-recipient (expand-file-name "~/.config/age/recipients.txt"))
  :config
  (age-file-enable))

(use-package auth-source
  :ensure nil
  :after age
  :custom
  (auth-sources (list (expand-file-name "~/.authinfo.age"))))

;;; System and environment

(use-package alert
  :commands (alert)
  :custom
  (alert-default-style (cond
                        ((eq system-type 'darwin) 'osx-notifier)
                        (t 'message))))

;; Inherit environment variables from shell in graphical frames and daemon.
(use-package exec-path-from-shell
  :if (or (memq window-system '(mac ns x)) (daemonp))
  :config
  (exec-path-from-shell-initialize))

(use-package mise
  :if (executable-find "mise")
  :hook (after-init . global-mise-mode))

(use-package select
  :ensure nil
  :preface
  (defvar my-terminal-last-clipboard nil
    "Last clipboard text exchanged with the macOS terminal clipboard.")
  (defun my-terminal-cut-to-clipboard (text &optional _push)
    "Send TEXT to the macOS clipboard in a terminal frame.
_PUSH is ignored."
    (unless (display-graphic-p)
      (let ((coding-system-for-write 'utf-8))
        (with-temp-buffer
          (insert text)
          (when (zerop (call-process-region (point-min) (point-max) "pbcopy"))
            (setq my-terminal-last-clipboard text))))))
  (defun my-terminal-paste-from-clipboard ()
    "Return the macOS clipboard contents in a terminal frame."
    (unless (display-graphic-p)
      (let ((coding-system-for-read 'utf-8))
        (with-temp-buffer
          (when (zerop (call-process "pbpaste" nil t nil))
            (let ((text (buffer-string)))
              (unless (or (equal text "")
                          (equal text my-terminal-last-clipboard))
                (setq my-terminal-last-clipboard text))))))))
  :custom
  ;; Share kills and yanks with the graphical desktop clipboard.
  (select-enable-clipboard t)
  :init
  ;; macOS terminal frames do not have the GUI clipboard integration.
  (when (and (eq system-type 'darwin)
             (executable-find "pbcopy")
             (executable-find "pbpaste")
             (not (display-graphic-p)))
    (setq interprogram-cut-function #'my-terminal-cut-to-clipboard
          interprogram-paste-function #'my-terminal-paste-from-clipboard)))

(use-package which-key
  :ensure nil
  :init (which-key-mode 1))

(use-package xt-mouse
  :ensure nil
  :init (xterm-mouse-mode 1))

;; Kitty Keyboard Protocol: richer key events in supporting terminal emulators.
(use-package kkp
  :hook (tty-setup . global-kkp-mode))

(use-package savehist
  :ensure nil
  :demand t
  :config
  (defvar my-org-babel-trusted-projects nil
    "Local project roots trusted for Org Babel evaluation.")
  (add-to-list 'savehist-additional-variables 'my-org-babel-trusted-projects)
  (savehist-mode 1))

(use-package autorevert
  :ensure nil
  :init (global-auto-revert-mode 1))

(use-package saveplace
  :ensure nil
  :init (save-place-mode 1))

(use-package recentf
  :ensure nil
  :custom
  (recentf-max-saved-items 100)
  (recentf-exclude '("/elpa/" "/\\.git/"))
  :init
  (recentf-mode 1))

(use-package repeat
  :ensure nil
  :init (repeat-mode 1))

;;; Frame size

(use-package my-frame-size
  :ensure nil
  :custom
  (my-frame-size-file (expand-file-name "frame-size.el" user-emacs-directory))
  :init
  (setq frame-resize-pixelwise t)
  :config
  (my-frame-size-mode 1))

;;; Basic editing and display

(use-package emacs
  :ensure nil
  :preface
  (defun my-enable-line-numbers ()
    "Enable line numbers in the current buffer."
    (display-line-numbers-mode 1))
  :hook ((prog-mode text-mode) . my-enable-line-numbers)
  :custom
  ;; Keep backup files together under the configuration directory.
  (backup-directory-alist `(("." . ,(expand-file-name "backups/" user-emacs-directory))))
  (version-control t)
  (delete-old-versions t)
  (kept-old-versions 2)
  (kept-new-versions 6)
  (enable-recursive-minibuffers t)
  (auto-revert-verbose nil)
  :init
  ;; Keep lock files outside the directories being edited.
  (let ((lock-directory (expand-file-name "locks/" user-emacs-directory)))
    (make-directory lock-directory t)
    (setq lock-file-name-transforms `((".*" ,lock-directory t))))
  (when (fboundp 'menu-bar-mode) (menu-bar-mode -1))
  (when (fboundp 'tool-bar-mode) (tool-bar-mode -1))
  (when (fboundp 'scroll-bar-mode) (scroll-bar-mode -1)))

(use-package paren
  :ensure nil
  :init (show-paren-mode 1))

(use-package electric
  :ensure nil
  :init (electric-pair-mode 1))

(use-package delsel
  :ensure nil
  :init (delete-selection-mode 1))

(use-package pixel-scroll
  :ensure nil
  :init (pixel-scroll-precision-mode 1))

(use-package hl-line
  :ensure nil
  :init (global-hl-line-mode 1))

(use-package editorconfig
  :ensure nil
  :init (editorconfig-mode 1))

(use-package expand-region
  :bind ("C-=" . er/expand-region))

(use-package drag-stuff
  :config
  ;; Avoid overriding Org's M-<up>/<down>/<left>/<right> structure commands.
  (add-to-list 'drag-stuff-except-modes 'org-mode)
  (drag-stuff-global-mode 1)
  (drag-stuff-define-keys))

(use-package multiple-cursors
  :bind (("C-S-c C-S-c" . mc/edit-lines)
         ("C->" . mc/mark-next-like-this)
         ("C-<" . mc/mark-previous-like-this)
         ("C-c C-<" . mc/mark-all-like-this)))

(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

;;; Appearance

(use-package dashboard
  :custom
  (dashboard-projects-backend 'project-el)
  (dashboard-items '((recents . 5) (projects . 5) (bookmarks . 5) (agenda . 5)))
  :config
  (dashboard-setup-startup-hook))

(use-package faces
  :ensure nil
  :preface
  (defun my-setup-fonts (&optional frame)
    "Configure fonts for graphical FRAME (or the current frame when nil).
Terminal frames keep the font configured in the terminal emulator."
    (when (display-graphic-p frame)
      (when (find-font (font-spec :family "SF Mono") frame)
        (set-face-attribute 'default frame :family "SF Mono" :height 140)
        (set-face-attribute 'fixed-pitch frame :family "SF Mono"))
      (when (find-font (font-spec :family "Avenir Next") frame)
        (set-face-attribute 'variable-pitch frame :family "Avenir Next"))
      (when (find-font (font-spec :family "Hiragino Sans") frame)
        (dolist (script '(kana han cjk-misc))
          (set-fontset-font t script "Hiragino Sans" frame)))
      ;; Terminal programs emit Nerd Font characters without face properties.
      (when (find-font (font-spec :family "Symbols Nerd Font Mono") frame)
        (dolist (range '((#xe000 . #xf8ff) (#xf0000 . #xffffd)))
          (set-fontset-font t range "Symbols Nerd Font Mono" frame)))))
  :init
  (when (display-graphic-p)
    (my-setup-fonts))
  (when (daemonp)
    (add-hook 'after-make-frame-functions #'my-setup-fonts)))

(use-package my-os-appearance
  :ensure nil
  :demand t
  :custom
  (my-os-appearance-fallback 'dark)
  :config
  (my-os-appearance-mode 1))

(use-package catppuccin-theme
  :after my-os-appearance
  :preface
  (defface my-tab-line-group-face
    '((t :inherit region))
    "Face for the tab that opens the buffer group list."
    :group 'tab-line)

  (defface my-tab-line-group-hover-face
    '((t :inherit my-tab-line-group-face))
    "Face for the group tab under the mouse."
    :group 'tab-line)

  (defun my-catppuccin-apply-appearance (appearance)
    "Apply the Catppuccin flavor matching APPEARANCE."
    (setq catppuccin-flavor (if (eq appearance 'light) 'latte 'mocha))
    (catppuccin-reload)
    (set-face-attribute 'my-tab-line-group-face nil
                        :background (catppuccin-color 'blue)
                        :foreground (catppuccin-color 'base))
    (set-face-attribute 'my-tab-line-group-hover-face nil
                        :background (if (eq appearance 'light)
                                        (catppuccin-darken (catppuccin-color 'blue) 10)
                                      (catppuccin-lighten (catppuccin-color 'blue) 10))
                        :foreground (catppuccin-color 'base)))
  :config
  (load-theme 'catppuccin t)
  (my-catppuccin-apply-appearance (my-os-appearance-current))
  (add-hook 'my-os-appearance-change-functions #'my-catppuccin-apply-appearance))

(use-package all-the-icons)

(use-package all-the-icons-nerd-fonts
  :after all-the-icons
  :config
  (all-the-icons-nerd-fonts-prefer))

(use-package doom-modeline
  :custom
  (doom-modeline-icon t)
  :config
  (doom-modeline-mode 1))

(use-package olivetti
  :preface
  (defvar-local my-olivetti-previous-line-numbers nil
    "Line-number mode state saved before entering Olivetti.")
  (defun my-olivetti-line-numbers ()
    "Hide line numbers in Olivetti and restore their previous state."
    (if olivetti-mode
        (progn
          (setq my-olivetti-previous-line-numbers display-line-numbers-mode)
          (display-line-numbers-mode -1))
      (when my-olivetti-previous-line-numbers
        (display-line-numbers-mode 1))))
  :commands (olivetti-mode)
  :hook (olivetti-mode . my-olivetti-line-numbers))

(use-package mixed-pitch
  :commands (mixed-pitch-mode))

;;; Completion and navigation

(use-package vertico
  :init
  (vertico-mode 1))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion)))))

(use-package marginalia
  :init
  (marginalia-mode 1))

(use-package nerd-icons-completion
  :after marginalia
  :hook (marginalia-mode . nerd-icons-completion-marginalia-setup)
  :config
  (nerd-icons-completion-mode))

(use-package consult
  :bind (("C-x b" . consult-buffer)
         ("M-s l" . consult-line)
         ("M-s r" . consult-ripgrep)
         ("M-s d" . consult-find)
         ("M-g g" . consult-goto-line)
         ("M-g i" . consult-imenu)
         ("M-y" . consult-yank-pop))
  :init
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref))

(use-package embark
  :bind (("C-." . embark-act)
         ("C-;" . embark-dwim)
         ("C-h B" . embark-bindings)))

(use-package embark-consult
  :after (embark consult))

(use-package corfu
  :custom
  (corfu-auto t)
  :init
  (global-corfu-mode 1)
  :config
  (corfu-popupinfo-mode 1)
  (corfu-history-mode 1))

(use-package cape
  :init
  (add-to-list 'completion-at-point-functions #'cape-file)
  (add-to-list 'completion-at-point-functions #'cape-dabbrev))

(use-package project
  :ensure nil
  :demand t)

(use-package nerd-icons
  :demand t)

(use-package tab-line
  :ensure nil
  :after (project nerd-icons)
  :demand t
  :preface
  (defun my-tab-line-group (buffer)
  "Return the tab group for BUFFER."
  (with-current-buffer buffer
    (let ((project (and (not (file-remote-p default-directory))
                        (project-current nil))))
      (cond (project (project-name project))
            ((derived-mode-p 'magit-mode) "Magit")
            ((derived-mode-p 'shell-mode) "Shell")
            ((derived-mode-p 'eshell-mode) "EShell")
            ((derived-mode-p 'dired-mode) "Dired")
            ((derived-mode-p 'org-mode 'org-agenda-mode 'diary-mode) "OrgMode")
            ((derived-mode-p 'emacs-lisp-mode) "Elisp")
            ((string-prefix-p "*" (buffer-name)) "Emacs")
            (t "Other")))))

  (defun my-tab-line-name (buffer &optional _buffers)
  "Return a tab label for BUFFER with its icon."
  (with-current-buffer buffer
    (concat (when buffer-file-name
              (concat (nerd-icons-icon-for-file (file-name-nondirectory buffer-file-name)) " "))
            (buffer-name))))

  (defun my-tab-line-tabs ()
    "Return grouped tabs that select the most recent buffer in a group."
    (let ((choosing-group (window-parameter nil 'tab-line-groups))
          (tabs (tab-line-tabs-buffer-groups)))
      (when choosing-group
        (dolist (tab tabs)
          (let ((group (alist-get 'name tab))
                (select (alist-get 'select tab)))
            (setf (alist-get 'select tab)
                  (lambda ()
                    (let* ((buffers (funcall tab-line-tabs-buffer-list-function))
                           (recent (cons (window-buffer)
                                         (mapcar #'car (window-prev-buffers))))
                           (buffer (seq-find
                                    (lambda (candidate)
                                      (and (memq candidate buffers)
                                           (equal group (my-tab-line-group candidate))))
                                    (append recent buffers))))
                      (funcall select)
                      (when buffer
                        (switch-to-buffer buffer))))))))
      tabs))

  (defun my-tab-line-format (tab tabs)
    "Format TAB among TABS with padding and preserve its icon font."
    (let* ((label (if (bufferp tab)
                      (my-tab-line-name tab tabs)
                    (cdr (assq 'name tab))))
           (icon-face (and label (get-text-property 0 'face label)))
           (formatted (tab-line-tab-name-format-default tab tabs)))
      (when (and icon-face (string-match (regexp-quote (substring label 0 1)) formatted))
        (add-face-text-property (match-beginning 0) (match-end 0)
                                icon-face nil formatted))
      (when (and (not (bufferp tab)) (assq 'group-tab tab))
        (add-face-text-property 0 (length formatted) 'my-tab-line-group-face nil formatted)
        (put-text-property 0 (length formatted) 'mouse-face
                           'my-tab-line-group-hover-face formatted))
      (let ((padding (apply #'propertize " "
                            (text-properties-at (if icon-face 1 0) formatted))))
        (concat padding formatted padding))))

  :bind (("C-x <left>" . tab-line-switch-to-prev-tab)
         ("C-x <right>" . tab-line-switch-to-next-tab))
  :hook (treemacs-mode . (lambda () (tab-line-mode -1)))
  :custom
  (tab-line-tabs-function #'my-tab-line-tabs)
  (tab-line-tabs-buffer-group-function #'my-tab-line-group)
  (tab-line-tab-name-function #'my-tab-line-name)
  (tab-line-tab-name-format-function #'my-tab-line-format)
  :config
  (global-tab-line-mode 1))

;;; Version control

(use-package magit
  :bind ("C-x g" . magit-status))

(use-package forge
  :after magit)

(use-package diff-hl
  :demand t
  :hook ((diff-hl-mode . diff-hl-flydiff-mode)
         (magit-pre-refresh . diff-hl-magit-pre-refresh)
         (magit-post-refresh . diff-hl-magit-post-refresh))
  :config
  (global-diff-hl-mode 1))

;;; Development and project tools

;; Prefer Emacs 31's built-in Tree-sitter mode selection.  It populates
;; `major-mode-remap-alist' once at startup, whereas treesit-auto rebuilt it
;; for every buffer and made startup and file opening noticeably slow.
(use-package treesit
  :ensure nil
  :init
  (setopt treesit-enabled-modes t))

(use-package eglot
  :ensure nil
  :commands (eglot eglot-ensure)
  ;; Add or remove entries to match the language servers you have installed.
  :hook ((typescript-ts-mode . eglot-ensure)
         (tsx-ts-mode        . eglot-ensure)
         (js-ts-mode         . eglot-ensure)
         (python-ts-mode     . eglot-ensure))
  :custom
  (eglot-autoshutdown t)
  :init
  ;; Larger reads keep LSP traffic from being split into tiny chunks.
  (setq read-process-output-max (* 1024 1024)))

;; Show Flymake diagnostics in a floating popup next to the offending line.
(use-package flymake-popon
  :hook (flymake-mode . flymake-popon-mode))

(use-package treemacs
  :defer t
  :bind (("C-x t t" . treemacs)
         ("C-x t 1" . treemacs-delete-other-windows)
         ("C-x t d" . treemacs-select-directory)
         ("C-x t B" . treemacs-bookmark)
         ("C-x t C-t" . treemacs-find-file)
         ("C-x t M-t" . treemacs-find-tag))
  :config
  (treemacs-follow-mode t)
  (treemacs-filewatch-mode t)
  (treemacs-fringe-indicator-mode 'always)
  (treemacs-project-follow-mode t)
  (pcase (cons (not (null (executable-find "git")))
               (not (null treemacs-python-executable)))
    (`(t . t)
     (treemacs-git-mode 'deferred))
    (`(t . _)
     (treemacs-git-mode 'simple))))

(use-package treemacs-nerd-icons
  :after treemacs
  :demand t
  :config
  ;; Replace directory chevrons with one space to align icons with files.
  (let ((theme (treemacs--find-theme "nerd-icons")))
    (dolist (icons (list (treemacs-theme->gui-icons theme)
                         (treemacs-theme->tui-icons theme)))
      (maphash
       (lambda (key icon)
         (when (and (string-match-p "\\`\\(?:dir\\|.*\\)-\\(?:open\\|closed\\)\\'"
                                    (if (symbolp key) (symbol-name key) key))
                    (not (memq key '(root-open root-closed))))
           (let* ((display (get-text-property 0 'display icon))
                  (text (if (stringp display) display icon)))
             (when (and (> (length text) 1) (eq (aref text 1) ?\t))
               (let ((replacement (concat " " (substring text 1))))
                 (puthash key (if (stringp display)
                                  (propertize " " 'display replacement)
                                replacement)
                          icons))))))
       icons)))
  (treemacs-nerd-icons-config))

(use-package treemacs-icons-dired
  :hook (dired-mode . treemacs-icons-dired-enable-once))

(use-package treemacs-magit
  :after (treemacs magit))

;; Keep agent-shell data (transcripts, screenshots, worktrees) out of project
;; directories and together under `user-emacs-directory'.
(use-package agent-shell
  :preface
  (defun my-agent-shell-dot-subdir (subdir)
    "Return path to agent-shell SUBDIR under `user-emacs-directory'."
    (expand-file-name (file-name-concat ".agent-shell" subdir)
                      user-emacs-directory))
  (defun my-agent-shell-fix-busy-marker (marker)
    "Apply fixed pitch to the busy frame in chat MARKER."
    (when-let* ((frame (agent-shell-chat--busy-frame)))
      (add-face-text-property 0 (length frame) 'fixed-pitch nil marker))
    marker)
  (defun my-agent-shell-fix-busy-prompt (&rest _)
    "Apply fixed pitch to the busy frame before the shell prompt."
    (when-let* ((overlay agent-shell--busy-prompt-overlay)
                (frame (overlay-get overlay 'before-string)))
      (add-face-text-property 0 (length frame) 'fixed-pitch nil frame)
      (overlay-put overlay 'before-string frame)))
  (defun my-agent-shell-subscribe-notifications ()
    "Notify about completed turns and permission requests in inactive shells."
    (let ((shell-buffer (current-buffer)))
      (agent-shell-subscribe-to
       :shell-buffer shell-buffer
       :on-event (lambda (event)
                   (when-let* ((description (pcase (map-elt event :event)
                                              ('turn-complete "Response finished")
                                              ('permission-request "Permission requested")))
                               ((buffer-live-p shell-buffer))
                               ((not (eq shell-buffer
                                         (window-buffer (selected-window))))))
                     (alert (format "%s in %s" description (buffer-name shell-buffer))
                            :title "Agent Shell"))))))
  :commands (agent-shell agent-shell-switch-buffer
              agent-shell-send-file agent-shell-send-dwim)
  :bind (("C-c s a" . agent-shell)
         ("C-c s b" . agent-shell-switch-buffer)
         ("C-c s f" . agent-shell-send-file)
         ("C-c s d" . agent-shell-send-dwim)
         :map project-prefix-map
              ("a" . agent-shell)
         :map agent-shell-mode-map
              ("RET" . newline)
              ("C-c C-c" . agent-shell-submit)
              ("C-c C-k" . agent-shell-interrupt))
  :hook ((agent-shell-mode . mixed-pitch-mode)
         (agent-shell-mode . my-agent-shell-subscribe-notifications))
  :custom
  (agent-shell-preferred-agent-config 'codex)
  (agent-shell-session-restore-verbosity 'full)
  (agent-shell-dot-subdir-function #'my-agent-shell-dot-subdir)
  :config
  ;; The prompt marker can itself be an overlay display string.
  (advice-add 'agent-shell-chat--live-marker :filter-return
              #'my-agent-shell-fix-busy-marker)
  (advice-add 'agent-shell--animate-busy-prompt :after
              #'my-agent-shell-fix-busy-prompt)
  :init
  (with-eval-after-load 'project
    (add-to-list 'project-switch-commands '(agent-shell "Agent shell") t)))

;; Keep generated HTML previews out of the directories holding Markdown files.
;; Mirror the source path beneath this directory so same-named files in
;; different projects do not overwrite each other.
(use-package markdown-mode
  :preface
  (defvar my-markdown-preview-directory
    (expand-file-name "markdown-preview" user-emacs-directory)
    "Directory where Markdown HTML previews are written.")

  (defun my-markdown-export-file-name (original &optional extension)
    "Relocate the export path returned by ORIGINAL to `my-markdown-preview-directory'.
Keep ORIGINAL's extension handling and its nil result for non-file buffers.
Mirror the absolute path so same-named files in different projects do not
overwrite each other.  EXTENSION is passed through to ORIGINAL."
    (when-let* ((name (funcall original extension)))
      (let* ((absolute (expand-file-name name))
             (target (expand-file-name
                      (string-trim-left absolute "/")
                      my-markdown-preview-directory)))
        (make-directory (file-name-directory target) t)
        target)))
  :mode (("\\.markdown\\'" . markdown-mode)
         ("\\.md\\'" . markdown-mode)
         ("README\\.md\\'" . gfm-mode))
  :hook ((markdown-mode . olivetti-mode)
         (markdown-mode . mixed-pitch-mode))
  :custom
  (markdown-hide-markup t)
  (markdown-fontify-code-blocks-natively t)
  :config
  ;; Export, export-and-preview, and live preview all use this function.
  (advice-add 'markdown-export-file-name :around #'my-markdown-export-file-name))

;;; Terminal

;; Ghostel downloads a prebuilt native module on first use, so no toolchain is
;; required.  Its shell integration (directory tracking, prompt navigation) is
;; injected automatically for bash, zsh, fish, and nushell.
(use-package ghostel
  :hook ((after-init . ghostel-status-indicator-mode))
  :bind (("C-x m" . ghostel)))

;; Ships with Ghostel, so there is no separate package to install.
(use-package ghostel-project
  :ensure nil
  :bind (:map project-prefix-map
              ("m" . ghostel-project)
              ("M" . ghostel-project-list-buffers))
  :init
  (with-eval-after-load 'project
    (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
    (add-to-list 'project-switch-commands
                 '(ghostel-project-list-buffers "Ghostel buffers") t)
    ;; Have `C-x p k' kill the project's terminals too.
    (add-to-list 'project-kill-buffer-conditions
                 '(derived-mode . ghostel-mode))))

;; Bundle extensions: run visual programs, async commands and comint output
;; through Ghostel's terminal emulation rather than plain ANSI handling.
(use-package ghostel-eshell
  :ensure nil
  :hook (eshell-load . ghostel-eshell-visual-command-mode))

(use-package ghostel-shell-command
  :ensure nil
  :hook (after-init . ghostel-shell-command-global-mode))

(use-package ghostel-comint
  :ensure nil
  :hook (after-init . ghostel-comint-global-mode))

;;; Org

(use-package org
  :ensure nil
  :preface
  (defun my-org-babel-confirm-evaluate (_language _body)
    "Ask to trust local projects before allowing Babel evaluation."
    (require 'project)
    (let* ((file (buffer-file-name (or (buffer-base-buffer) (current-buffer))))
           (project (and file (not (file-remote-p file))
                         (project-current nil (file-name-directory file))))
           (root (and project (file-name-as-directory
                               (file-truename (project-root project))))))
      (cond
       ((not root) t)
       ((member root my-org-babel-trusted-projects) nil)
       ((yes-or-no-p (format "Trust project %s for Org Babel evaluation? " root))
        (push root my-org-babel-trusted-projects)
        (savehist-save)
        nil)
       (t t))))
  (defun my-org-babel-forget-trusted-project (root)
    "Remove ROOT from the projects trusted for Org Babel evaluation."
    (interactive (list (completing-read "Forget trusted project: "
                                        my-org-babel-trusted-projects nil t)))
    (setq my-org-babel-trusted-projects (delete root my-org-babel-trusted-projects))
    (savehist-save))
  (defvar my-org-babel-inserting-result nil
    "Non-nil while Org Babel inserts an evaluation result.")
  (defun my-org-babel-inserting-result (original &rest args)
    "Call ORIGINAL with ARGS while marking result insertion."
    (let ((my-org-babel-inserting-result t))
      (apply original args)))
  (defun my-org-babel-indent-example (original beg end &optional switches inline)
    "Indent the body when ORIGINAL wraps BEG to END as an example block.
SWITCHES and INLINE are passed through to ORIGINAL."
    (if (and my-org-babel-inserting-result (not inline)
             (>= (count-lines beg end) org-babel-min-lines-for-block-output))
        (let ((end-marker (copy-marker end t)))
          (unwind-protect
              (progn
                (indent-rigidly beg end-marker 2)
                (funcall original beg end-marker switches inline))
            (set-marker end-marker nil)))
      (funcall original beg end switches inline)))
  (defun my-org-babel-indent-result-block (args)
    "Indent the contents of Babel example and source result blocks in ARGS."
    (let* ((result (nth 0 args))
           (params (nth 1 args))
           (info (nth 2 args))
           (wrap (cdr (assq :wrap (nth 2 info))))
           (wrap-type (and wrap (car (split-string wrap)))))
      (when (and (stringp result)
                 (not (member "silent" params))
                 (not (org-element-type-p (org-element-context)
                                          '(inline-src-block inline-babel-call)))
                 (if wrap
                     (member (downcase (or wrap-type "")) '("example" "src"))
                   (or (member "code" params) (member "org" params))))
        (setcar args (replace-regexp-in-string "^\\(.+\\)" "  \\1" result)))
      args))
  :bind (("C-c a" . org-agenda)
         ("C-c c" . org-capture)
         ("C-c l" . org-store-link))
  :hook ((org-mode . olivetti-mode)
         (org-mode . mixed-pitch-mode))
  :custom
  (org-directory "~/org")
  (org-default-notes-file "~/org/inbox.org")
  (org-agenda-files '("~/org"))
  (org-capture-templates
   '(("t" "Task" entry (file+headline "inbox.org" "Tasks")
      "* TODO %?\n%a")))
  ;; Display
  (org-startup-folded 'content)
  (org-hide-emphasis-markers t)
  (org-pretty-entities t)
  ;; Editing
  (org-confirm-babel-evaluate #'my-org-babel-confirm-evaluate)
  (org-insert-heading-respect-content t)
  (org-src-fontify-natively t)
  (org-use-fast-todo-selection t)
  (org-log-done 'time)
  (org-log-into-drawer t)
  :config
  (advice-add 'org-babel-insert-result :filter-args
              #'my-org-babel-indent-result-block)
  (advice-add 'org-babel-insert-result :around
              #'my-org-babel-inserting-result)
  (advice-add 'org-babel-examplify-region :around
              #'my-org-babel-indent-example)
  (org-babel-do-load-languages 'org-babel-load-languages
                               '((emacs-lisp . t)
                                 (js . t)
                                 (python . t)
                                 (ruby . t)
                                 (shell . t))))

(use-package ox
  :ensure nil
  :preface
  (defun my-org-html-export-assets (options backend)
    "Embed local HTML assets into export OPTIONS for BACKEND."
    (when (org-export-derived-backend-p backend 'html)
      (let ((assets
             (mapcar (lambda (name)
                       (with-temp-buffer
                         (insert-file-contents
                          (expand-file-name (concat "org-html/" name)
                                            user-emacs-directory))
                         (buffer-string)))
                     '("style.css" "script.js"))))
        (setq options (plist-put options :html-head-include-default-style nil))
        (setq options
              (plist-put options :html-head-extra
                         (concat "<style>\n" (car assets) "\n</style>\n"
                                 "<script>\n" (cadr assets) "\n</script>\n"
                                 (or (plist-get options :html-head-extra) ""))))))
    options)
  :config
  (add-hook 'org-export-filter-options-functions #'my-org-html-export-assets))

(use-package htmlize
  :defer t)

(use-package ox-html
  :ensure nil
  :custom
  (org-html-checkbox-type 'my-icon)
  (org-html-htmlize-output-type 'css)
  :config
  (add-to-list 'org-html-checkbox-types
               '(my-icon
                 (on . "<span class=\"org-checkbox org-checkbox--on\" role=\"img\" aria-label=\"Checked\"></span>")
                 (off . "<span class=\"org-checkbox org-checkbox--off\" role=\"img\" aria-label=\"Unchecked\"></span>")
                 (trans . "<span class=\"org-checkbox org-checkbox--trans\" role=\"img\" aria-label=\"Partially checked\"></span>"))))

(use-package ob-js
  :ensure nil
  :custom
  (org-babel-js-cmd "bun"))

(use-package ob-python
  :ensure nil
  :custom
  (org-babel-python-command-nonsession "uv run -"))

(use-package org-roam
  :bind (("C-c n f" . org-roam-node-find)
         ("C-c n i" . org-roam-node-insert)
         ("C-c n l" . org-roam-buffer-toggle)
         ("C-c n g" . org-roam-graph)
         ("C-c n c" . org-roam-capture)
         ("C-c n j" . org-roam-dailies-capture-today))
  :init
  (make-directory (expand-file-name "~/org-roam/") t)
  :config
  (org-roam-db-autosync-mode 1))

(use-package org-appear
  :hook (org-mode . org-appear-mode)
  :custom
  (org-appear-autoemphasis t)
  (org-appear-autosubmarkers t)
  (org-appear-autoentities t)
  (org-appear-autolinks t)
  (org-appear-inside-latex t))

(use-package org-modern
  :hook ((org-mode . org-modern-mode)
         (org-agenda-finalize . org-modern-agenda))
  :custom
  (org-modern-star 'replace)
  (org-modern-list '((43 . "◦") (45 . "•") (42 . "⁃"))))

;;;; Japanese holidays (calendar and Org agenda)

(use-package japanese-holidays
  :after calendar
  :init
  (setq org-agenda-include-diary t)
  :config
  ;; Do not append to `calendar-holidays': its default list contains US
  ;; holidays such as Thanksgiving, and this config may run twice.
  (setq calendar-holidays (append japanese-holidays
                                  holiday-local-holidays
                                  holiday-other-holidays)
        calendar-mark-holidays-flag t))

;;; init.el ends here
