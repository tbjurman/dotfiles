;; -*- lexical-binding: t -*-

;; Add MELPA
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(add-to-list 'package-archives '("gnu" . "https://elpa.gnu.org/packages/") t)

;; Added by Package.el.  This must come before configurations of
;; installed packages.  Don't delete this line.  If you don't want it,
;; just comment it out by adding a semicolon to the start of the line.
;; You may delete these explanatory comments.
(package-initialize)

;; Move customization variables to a separate file and load it
(setq custom-file (locate-user-emacs-file "custom-vars.el"))
(load custom-file 'noerror 'nomessage)

;; === TB CUSTOMIZATION START ===

;; Style it
;; (setq initial-frame-alist '((width . 180) (height . 64)))

(setenv "MACOSX_DEPLOYMENT_TARGET" "27.0")

(use-package modus-themes
  :ensure t
  :init
  ;; Add all your customizations prior to loading the themes
  (setq modus-themes-italic-constructs nil
        modus-themes-bold-constructs nil
        modus-themes-region '(bg-only)
        modus-themes-diffs 'desaturated
        modus-vivendi-palette-overrides '((bg-main "#222222"))
        modus-themes-to-toggle '(modus-operandi-tinted modus-vivendi))
  :config
  (setq modus-themes-common-palette-overrides modus-themes-preset-overrides-faint)
  :bind ("C-c t" . modus-themes-toggle))
(load-theme 'modus-operandi-tinted :no-confirm)


;; Setup load-path to ~/.emacs.d/local
(add-to-list 'load-path (expand-file-name "local" user-emacs-directory))

;; Make it lean and mean
(menu-bar-mode -1)

(if (display-graphic-p)
    (progn
      (toggle-scroll-bar -1)
      (tool-bar-mode -1)))

;; Setup exec-path
(if (display-graphic-p)
    (progn
      (defun set-exec-path-from-shell-PATH ()
        "Set up Emacs' `exec-path' and PATH environment variable to match
that used by the user's shell.

This is particularly useful under Mac OS X and macOS, where GUI
apps are not started from a shell."
      (interactive)
      (let ((path-from-shell (replace-regexp-in-string
                              "[ \t\n]*$" "" (shell-command-to-string
                                              "$SHELL --login -c 'echo $PATH'"
                                              ))))
        (message path-from-shell)
        (setenv "PATH" path-from-shell)
        (setq exec-path (split-string path-from-shell path-separator))))
      (set-exec-path-from-shell-PATH)))

(setq inhibit-startup-screen t)

(setq use-short-answers t)

(setq mode-line-compact 'long)

;; Prefer UTF-8
(prefer-coding-system 'utf-8)

;; Turn off TABS
(setq-default indent-tabs-mode nil)

;; do case sensitive search
(setq-default case-fold-search nil)

;; Turn off backup files
(setq make-backup-files nil)

;; Allow SPC in minibuffer
(define-key minibuffer-local-completion-map (kbd "SPC") 'self-insert-command)

;; Fido
(fido-vertical-mode t)

;; Ignore some file extensions when completing file names
(push ".d" completion-ignored-extensions)
(push ".fxs" completion-ignored-extensions)

;; Be quiet - flash the mode-line instead
(defun tb-mode-line-visual-bell--flash ()
  (let ((frame (selected-frame)))
    (run-with-timer
     0.1 nil
     (lambda (frame)
       (let ((inhibit-quit)
             (inhibit-redisplay t))
         (invert-face 'mode-line frame)
         (invert-face 'mode-line-inactive frame)))
     frame)
    (let ((inhibit-quit)
          (inhibit-redisplay t))
      (invert-face 'mode-line frame)
      (invert-face 'mode-line-inactive frame))))

(setq ring-bell-function 'tb-mode-line-visual-bell--flash)

;; Remeber file positions
(save-place-mode 1)

;; Verical split (possibly FIXME)
(setq split-height-threshold nil)

;; Line numbers
(global-display-line-numbers-mode t)

;; Colmn number in status bar
(column-number-mode)

;; Default 4 spaces indentation
(setq-default c-basic-offset 4)

;; Whitespace for programming modes
(defun tb-prog-mode-hook ()
  (setq whitespace-style '(face trailing tabs lines-tail empty))
  (whitespace-mode)
;;  (which-function-mode) ;; Makes vc-diff hang with emacsclient
  (show-paren-mode)
  (setq fill-column 80)
  (setq c-basic-offset 4)
  (display-fill-column-indicator-mode))
(add-hook 'prog-mode-hook 'tb-prog-mode-hook)


;; ############################################################################
;; Manual C/C++ formatting with Uncrustify.
;; Enabled only when W identifies the product checkout.
(let ((w (getenv "W")))
  (when (and w (not (string-empty-p w)))
    (defvar tb-uncrustify-config-file nil
      "Path to the product's Uncrustify configuration.")

    (setq tb-uncrustify-config-file
          (expand-file-name "support/cfmt/uncrustify.cfg" w))

    (use-package reformatter
      :ensure t
      :demand t
      :config
      (defun tb-uncrustify-args ()
        "Build Uncrustify arguments for the current buffer."
        (unless (file-readable-p tb-uncrustify-config-file)
          (user-error "Cannot read Uncrustify configuration: %s"
                      tb-uncrustify-config-file))
        (list "-q"
              "-c" tb-uncrustify-config-file
              "-l" (if (derived-mode-p 'c++-mode)
                       "CPP"
                     "C")))

      (reformatter-define tb-uncrustify
        :program "uncrustify"
        :args (tb-uncrustify-args))

      (defun tb-uncrustify-dwim ()
        "Format the active region, or the whole buffer otherwise."
        (interactive)
        (unless (executable-find "uncrustify")
          (user-error "Cannot find uncrustify on exec-path"))
        (if (use-region-p)
            (tb-uncrustify-region (region-beginning) (region-end))
          (tb-uncrustify-buffer)))

      (defun tb-uncrustify-keybindings ()
        "Install buffer-local Uncrustify bindings."
        (local-set-key (kbd "C-c C-r") #'tb-uncrustify-dwim))

      (dolist (hook '(c-mode-hook
                      c++-mode-hook))
        (add-hook hook #'tb-uncrustify-keybindings)))))

;; Revert buffer
(defun tb-revert-buffer ()
  (interactive)
  (revert-buffer t t t)
  (message (concat "Reverted buffer " (buffer-name))))

;; ;; Rebind C-x C-b to (ibuffer)
(global-set-key (kbd "C-x C-b") 'ibuffer)

;; Bind region commenting globally
(global-set-key (kbd "C-c C-c") 'comment-region)
(global-set-key (kbd "C-c C-u") 'uncomment-region)

;; Use swiper instead of isearch-forward
;; (global-set-key (kbd "C-s") 'swiper)

;; Open file under cursor
(global-set-key (kbd "C-x F") 'find-file-at-point)

;; Rebind M-z to 'zap-up-to-char (was 'zap-to-char)
(global-set-key (kbd "M-z") 'zap-up-to-char)

;; Redraw display
(global-set-key (kbd "<f1>") 'redraw-display)

;; Sroll up/down N lines
(defun tb-scroll-n-lines-down (&optional n)
  "Scroll ahead N lines (1 by default)."
  (interactive "P")
  (scroll-down (prefix-numeric-value n))
  (previous-line))

(defun tb-scroll-n-lines-up (&optional n)
  "Scroll behind N lines (1 by default)."
  (interactive "P")
  (scroll-up (prefix-numeric-value n))
  (next-line))

(global-set-key (kbd "M-n") 'tb-scroll-n-lines-up)
(global-set-key (kbd "M-p") 'tb-scroll-n-lines-down)

;; Highligt current line
(global-hl-line-mode t)

;; Copy to pasteboard using pbcopy
(defun tb-pbcopy (text &optional push)
  (let ((process-connection-type nil))
    (let ((proc (start-process "pbcopy" nil "pbcopy")))
      (process-send-string proc text)
      (process-send-eof proc))))
(setq interprogram-cut-function 'tb-pbcopy)

(defun tb-pbpaste ()
  (shell-command-to-string "pbpaste"))
(setq interprogram-paste-function 'tb-pbpaste)

;; Window move together with tmux
(if (not (display-graphic-p))
    (progn
      (defun windmove-emacs-or-tmux(dir tmux-cmd)
        (interactive)
        (if (ignore-errors (funcall (intern (concat "windmove-" dir))))
            nil ;; Moving within emacs
          (shell-command tmux-cmd)) ;; At edges, send command to tmux
        )

      (global-set-key (kbd "M-P")
                      (lambda ()
                        (interactive)
                        (windmove-emacs-or-tmux "up" "tmux select-pane -U")))
      (global-set-key (kbd "M-N")
                      (lambda ()
                        (interactive)
                        (windmove-emacs-or-tmux "down" "tmux select-pane -D")))
      (global-set-key (kbd "M-F")
                      (lambda ()
                        (interactive)
                        (windmove-emacs-or-tmux "right" "tmux select-pane -R")))
      (global-set-key (kbd "M-B")
                      (lambda ()
                        (interactive)
                        (windmove-emacs-or-tmux "left"  "tmux select-pane -L"))))
  (progn ; GUI emacs
    (global-set-key (kbd "C-s-p")
                    (lambda ()
                      (interactive)
                      (windmove-up)))
    (global-set-key (kbd "C-s-n")
                    (lambda ()
                      (interactive)
                      (windmove-down)))
    (global-set-key (kbd "C-s-f")
                    (lambda ()
                      (interactive)
                      (windmove-right)))
    (global-set-key (kbd "C-s-b")
                    (lambda ()
                      (interactive)
                      (windmove-left)))))

;; --- Vim style stuff (begin) ---------------------------------------
;; Open new line below like Vim(tm) does
;; (defun tb-open-line-below ()
;;   "Open a new line below the current point and indent."
;;   (interactive)
;;   (let ((oldpos (point)))
;;     (end-of-line)
;;     (newline-and-indent)))

;; ;; Open new line above like Vim(tm) does
;; (defun tb-open-line-above ()
;;   "Open a new line above the current line and indent."
;;   (interactive)
;;   (let ((oldpos (point)))
;;     (previous-line)
;;     (end-of-line)
;;     (newline-and-indent)))

;; Join line below point with current line
(defun tb-join-line-below ()
  "Joins the line below point with the current line."
  (interactive)
  (end-of-line)
  (delete-char 1)
  (just-one-space))

;; Bind M-j to tb-join-line-below
(global-set-key (kbd "M-j") 'tb-join-line-below)
;; --- Vim style stuff (end) -----------------------------------------

;; ############################################################################
(use-package rust-mode :ensure t)

;; ############################################################################
(use-package sql-indent :ensure t)

;; ############################################################################
(use-package graphviz-dot-mode :ensure t)

;; ############################################################################
;; (use-package realgud-lldb :ensure t)

;; ############################################################################
(use-package yaml-mode :ensure t)

;; ############################################################################
(use-package markdown-mode :ensure t)

;; ############################################################################
(use-package protobuf-mode :ensure t)

;; ############################################################################
(use-package git-gutter
  :ensure t
  :config
  ;; Git-gutter
  (global-git-gutter-mode 1)
  (global-set-key (kbd "M-]") 'git-gutter:next-hunk)
  (global-set-key (kbd "M-[") 'git-gutter:previous-hunk)
  (global-set-key (kbd "M-\\") 'git-gutter:popup-hunk)
  (setq git-gutter:diff-option "HEAD"))

;; ############################################################################
(use-package smex :ensure t)

;; ############################################################################
(use-package magit
  :ensure t
  :config
  (global-set-key (kbd "C-x g") 'magit-status))

;; ############################################################################
(use-package lux-mode
  :ensure t)

;; ############################################################################
(use-package yang-mode
  :ensure t
  :init
  (add-hook 'yang-mode-hook
            '(lambda ()
               (setq c-basic-offset 2))))

;; ############################################################################
(use-package zig-mode :ensure t)

;; ############################################################################
(use-package lsp-mode
  :ensure t
  :init
  (setq lsp-keymap-prefix "C-c C-l")
  :commands (lsp))

(use-package lsp-ui :ensure t)

;; ############################################################################
(use-package erlang :ensure t)

;; ############################################################################
(use-package erl-find-source
  :hook erlang-mode-hook
  :bind (:map erlang-mode-map
         ("M-." . erlfs-find-source-under-point)
         ("M-," . erlfs-find-source-unwind)
         ("M-?" . erlfs-find-callers)))
;;         ("M-\\" . erlfs-find-doc-under-point)))

;; ############################################################################
(use-package company
  :ensure t
  :config
  (setq company-idle-delay 0.3)
  (add-hook 'after-init-hook 'global-company-mode))

;; ############################################################################
(use-package uml-mode
  :ensure t)

;; ############################################################################
(use-package diredfl
  :ensure t
  :config
  (diredfl-global-mode 1))

;; ############################################################################
;; (use-package dired-subtree
;;   :ensure t
;;   :config
;;   (bind-keys :map dired-mode-map
;;              ("i" . dired-subtree-insert)
;;              (";" . dired-subtree-remove)))

;; ############################################################################
(use-package gptel
  :ensure t
  :bind (:map global-map
              ("C-c g" . gptel)
              ("C-c f" . gptel-add)
              ("C-c r" . gptel-remove-all)
              ("C-c d" . gptel-rewrite)
              ("C-c m" . gptel-menu))
  ;; Always start gptel-mode for my chats
  :bind (:map gptel-mode-map
              ("C-c C-c" . gptel-send)
              ("C-c c" . gptel-context-confirm))
  :config
  ;; ;; Default model
  ;; (setq gptel-model 'claude-opus-4.8)
  ;; ;; curl is nice :)
  ;; (setq gptel-use-curl t)
  ;; ;; Default to copilot
  ;; (setq gptel-backend (gptel-make-gh-copilot "Copilot")))

;; 1. Instantiate the OpenAI OAuth backend
  (setq gptel-backend
        (gptel-make-openai-oauth "OpenAI-OAuth"
          :models '("gpt-4o" "gpt-4o-mini" "o1" "o3-mini" "gpt-6.1-sol")))
  (setq gptel-model 'gpt-6.1-sol))

(use-package gptel-agent
  :ensure t
  :defer nil
  :after gptel
  :bind (:map global-map
              ("C-c C-t" . gptel-agent))
  :config
  (let ((w (getenv "W")))
    (if (stringp w)
        (let ((wgh (concat w "/.github")))
          (add-to-list 'gptel-agent-dirs (concat wgh "/agents"))
          (add-to-list 'gptel-agent-dirs (concat wgh "/instructions"))
          (add-to-list 'gptel-agent-skill-dirs (concat wgh "/skills"))
          )))
  (add-to-list 'gptel-agent-skill-dirs
               "~/dev/tailf-agent-toolkit/skills" t)
  (gptel-agent-update))

(use-package gptel-commit
  :ensure t)

(require 'gptel-integrations)

(use-package mcp
  :ensure t
  :after gptel
  :config
  (setq mcp-hub-servers
        '(("atlassian-mcp"
           :command "npx"
           :args ("-y"
                  "mcp-remote@latest"
                  "https://mcp.atlassian.com/v1/mcp")))))

(with-eval-after-load 'mcp
  (require 'mcp-hub)
  (gptel-mcp-connect)
  (add-hook 'gptel-mode-hook #'gptel-mcp--activate-tools))
