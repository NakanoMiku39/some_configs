;;; init.el -*- lexical-binding: t; -*-
;;; Commentary:

;; Bootstrap the configuration, which is divided into other files.

(defconst my/config-profile 'full
  "Configuration profile: `minimal' or `full'.")

(unless (memq my/config-profile '(minimal full))
  (error "Invalid `my/config-profile': %S" my/config-profile))

(add-to-list 'load-path "~/.emacs.d/lisp")
(setq straight-use-package-by-default t)
(require 'straight)
;; 安装use-package，包都通过use-package管理
(straight-use-package 'use-package)
(require 'theme)
(require 'org-mode)
(setq org-agenda-files '("~/org/TODO.org"))

;; yaml-mode (通过 straight 安装)
(use-package yaml-mode
  :mode ("\\.yml\\'" "\\.yaml\\'")
  :bind
  (:map yaml-mode-map
        ("RET" . newline-and-indent)))
(setq confirm-kill-emacs #'yes-or-no-p)
(electric-pair-mode 1)
(show-paren-mode 1)
(column-number-mode 1)
(global-auto-revert-mode 1)
(delete-selection-mode 1)
(setq inhibit-startup-message t)
(setq make-backup-files nil)
(setq auto-save-default nil)
(add-hook 'prog-mode-hook #'hs-minor-mode)
(global-display-line-numbers-mode 1)
(tool-bar-mode -1)
(when (display-graphic-p)
  (toggle-scroll-bar -1))

(savehist-mode 1)
(setq display-line-numbers-type 'absolute)
;; (add-hook 'window-setup-hook #'toggle-frame-maximized)
(set-face-attribute 'default nil :height 160)
(dolist (script '(han kana cjk-misc bopomofo hangul))
  (set-fontset-font t script "Noto Sans Mono CJK SC" nil 'prepend))
(set-fontset-font t 'emoji "Noto Color Emoji" nil 'prepend)

(use-package ligature
  :config
  ;; 在所有 major mode 中启用 www 连字
  (ligature-set-ligatures 't '("www"))
  ;; 在编程模式中启用常用连字
  (ligature-set-ligatures
   'prog-mode
   '("www" "**" "***" "**/" "*>" "*/" "\\\\" "\\\\\\" "{-" "::"
     ":::" ":=" "!!" "!=" "!==" "-}" "----" "-->" "->" "->>"
     "-<" "-<<" "-~" "#{" "#[" "##" "###" "####" "#(" "#?" "#_"
     "#_(" ".-" ".=" ".." "..<" "..." "?=" "??" ";;" "/*" "/**"
     "/=" "/==" "/>" "//" "///" "&&" "||" "||=" "|=" "|>" "^=" "$>"
     "++" "+++" "+>" "=:=" "==" "===" "==>" "=>" "=>>" "<="
     "=<<" "=/=" ">-" ">=" ">=>" ">>" ">>-" ">>=" ">>>" "<*"
     "<*>" "<|" "<|>" "<$" "<$>" "<!--" "<-" "<--" "<->" "<+"
     "<+>" "<=" "<==" "<=>" "<=<" "<>" "<<" "<<-" "<<=" "<<<"
     "<~" "<~~" "</" "</>" "~@" "~-" "~>" "~~" "~~>" "%%"))
  (global-ligature-mode 't))
;; 限制 undo 记录的内存大小
(setq undo-limit (* 20 1024 1024))        ; 20MB (默认是 160kb，太小了；但也别设太大)
(setq undo-strong-limit (* 30 1024 1024)) ; 30MB
(setq undo-outer-limit (* 300 1024 1024)) ; 300MB

(use-package gcmh
  :custom
  (gcmh-high-cons-threshold (* 200 1024 1024))
  :init
  (gcmh-mode 1))

(use-package project
  :straight nil)

(use-package tramp-rpc
  :straight
  (tramp-rpc
   :type git
   :host github
   :repo "ArthurHeymans/emacs-tramp-rpc"
   :files ("lisp/*.el"))
  :after tramp)

;; 测量启动速度
(add-hook 'emacs-startup-hook
    (lambda ()
        (message "Emacs ready in %s with %d garbage collections."
            (format "%.2f seconds"
                (float-time
                    (time-subtract after-init-time before-init-time)))
            gcs-done)))

;;让鼠标滚动更好用
(setq mouse-wheel-scroll-amount '(1 ((shift) . 1) ((control) . nil)))
(setq mouse-wheel-progressive-speed nil)

;; JSON 支持
(use-package json-mode)

;; Markdown
(use-package markdown-mode
  :mode ("README\\.md\\'" . gfm-mode))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides
   '((file (styles basic partial-completion)))))

;; 打开 scratch buffer，保留 C-x s 的原生保存功能。
(global-set-key (kbd "C-c s") #'scratch-buffer)

(use-package multiple-cursors
  :bind
  ("C-S-<mouse-1>" . mc/toggle-cursor-on-click))

;; minibuffer action和自适应的context menu
(use-package embark
  :bind
  ("C-;" . embark-act)
  :init
  (setq prefix-help-command 'embark-prefix-help-command))

;; 增强文件内搜索和跳转函数定义
(use-package consult
  :bind
  (("C-s" . consult-line)
   ("C-x b" . consult-buffer)
   ("M-g i" . consult-imenu)))

;; consult-imenu
(use-package embark-consult
  :after (embark consult)
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

(use-package wgrep
  :custom
  (wgrep-auto-save-buffer nil))

(define-key minibuffer-local-map (kbd "C-c C-e") #'embark-export)

;; 项目内全局搜索替换 (配合你的 ripgrep)
(use-package deadgrep
  :bind ("C-c g" . deadgrep))

(with-eval-after-load 'consult
  (setq consult-narrow-key "<"
        consult-line-numbers-widen t
        consult-async-min-input 2
        consult-async-refresh-delay  0.15
        consult-async-input-throttle 0.2
        consult-async-input-debounce 0.1))

(use-package dirvish
  :hook
  (after-init . dirvish-override-dired-mode)
  :bind
  ("C-x d" . dirvish))

;; 快速行跳转
(use-package avy
  :bind
  (("M-j" . avy-goto-char-timer)))

;; 窗口切换
(use-package ace-window
  :bind
  ("C-x o" . ace-window))

(use-package diff-hl
  :custom
  (diff-hl-ask-before-revert-hunk t)
  :init
  (diff-hl-margin-mode)
  (global-diff-hl-mode)
  (diff-hl-flydiff-mode)
  (global-diff-hl-show-hunk-mouse-mode))

(use-package git-timemachine
  :commands git-timemachine)

(use-package transient
  :after diff-hl
  :bind ("C-c v" . my-git-menu)
  :config
  (transient-define-prefix my-git-menu ()
    "显示常用 Git 操作。"
    [["当前文件"
      ("p" "上一个改动" diff-hl-previous-hunk :transient t)
      ("n" "下一个改动" diff-hl-next-hunk :transient t)
      ("d" "查看当前改动" diff-hl-show-hunk)
      ("t" "浏览文件历史" git-timemachine)
      ("s" "暂存当前改动" diff-hl-stage-current-hunk :transient t)
      ("r" "撤销当前改动" diff-hl-revert-hunk :transient t)]
     ["仓库"
      ("m" "打开 Magit" magit-status)]]))

;; 增强minibuffer补全
(use-package vertico
  :custom
  (vertico-count 15)
  (vertico-cycle t)
  :init
  (vertico-mode))

(use-package vertico-directory
  :straight nil
  :after vertico
  :bind
  (:map vertico-map
        ("RET" . vertico-directory-enter)
        ("DEL" . vertico-directory-delete-char)
        ("M-DEL" . vertico-directory-delete-word))
  :hook
  (rfn-eshadow-update-overlay . vertico-directory-tidy))

(use-package vertico-repeat
  :straight nil
  :after vertico
  :bind
  (("M-R" . vertico-repeat)
   :map vertico-map
   ("M-P" . vertico-repeat-previous)
   ("M-N" . vertico-repeat-next))
  :hook
  (minibuffer-setup . vertico-repeat-save))

;; 注释增强
(use-package evil-nerd-commenter
  :bind ("M-;" . evilnc-comment-or-uncomment-lines))

;; 高亮 TODO/FIXME 等关键词
(use-package hl-todo
  :hook (prog-mode . hl-todo-mode)
  :config
  (setq hl-todo-keyword-faces
        '(("TODO"   . "#FF0000")
          ("FIXME"  . "#FF0000")
          ("NOTE"   . "#00FF00")
          ("HACK"   . "#FF00FF"))))

;; magit
(use-package magit
  :hook
  (magit-post-refresh . diff-hl-magit-post-refresh))

;; 显示缩进线
(use-package highlight-indent-guides
  :hook (prog-mode . highlight-indent-guides-mode)
  :config
  (setq highlight-indent-guides-method 'character))

;; 彩虹模式 - 显示颜色代码的实际颜色
(use-package rainbow-mode
  :hook (prog-mode . rainbow-mode))

;; 括号上色
(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

;; 增强minibuffer的annotaion
(use-package marginalia
  :init (marginalia-mode))

;; 记录undo历史
;; (use-package undo-tree
;;   :ensure t  
;;   :init (global-undo-tree-mode)
;;   :custom
;;   (undo-tree-auto-save-history nil))

;; vundo
(use-package vundo
  :bind ("C-x u" . vundo)
  :config
  (setq vundo-glyph-alist vundo-unicode-symbols)
  (setq vundo-compact-display nil))

;; mwin 光标移动
(use-package mwim
  :bind
  ("C-a" . mwim-beginning-of-code-or-line)
  ("C-e" . mwim-end-of-code-or-line))

(use-package smart-mode-line
  :init (sml/setup))

(use-package which-key
  :init
  (setq which-key-idle-delay 0.45
        which-key-idle-secondary-delay 0.05
        which-key-side-window-max-height 0.35
        which-key-max-description-length 32
        which-key-show-remaining-keys t)
  (which-key-mode)
  :config
  ;; 先显示当前 major/minor mode 的快捷键，全局通用命令放在后面。
  (setq which-key-sort-order #'which-key-local-then-key-order))
;; (load-theme 'dracula t)

(use-package helpful
  :bind
  (([remap describe-command] . helpful-command)
   ([remap describe-function] . helpful-callable)
   ([remap describe-key] . helpful-key)
   ([remap describe-variable] . helpful-variable)))

(use-package flycheck
  :init
  (global-flycheck-mode 1))

(use-package corfu
  :custom
  (corfu-auto t)
  (corfu-auto-delay 0.2)
  (corfu-auto-prefix 2)
  (corfu-cycle t)
  :init
  (global-corfu-mode))

(use-package cape
  :init
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file))

(use-package simple
  :straight nil
  :hook
  (after-init . size-indication-mode))

;; ============================================================
;; LSP 客户端切换配置
;; ============================================================

;; 定义一个变量来决定使用哪个 LSP 客户端
;; 可选值: 'eglot 或 'lsp-mode
;; 修改这里的值并重启 Emacs (或者重新求值) 即可切换
(defconst my/lsp-client nil)

(unless (memq my/lsp-client '(nil eglot lsp-mode))
  (error "Invalid `my/lsp-client': %S" my/lsp-client))

;; ------------------------------------------------------------
;; 方案 A: Eglot (轻量级，Emacs 原生风格)
;; ------------------------------------------------------------
(when (and (eq my/config-profile 'full)
           (eq my/lsp-client 'eglot))
  (use-package eglot
    :straight nil
    :hook
    ;; 在这里统一管理所有语言的启动 Hook
    ((c-mode . eglot-ensure)
     (c++-mode . eglot-ensure)
     (rust-mode . eglot-ensure)
     (scala-mode . eglot-ensure)
     (python-mode . eglot-ensure))
    :config
    ;; 优化性能
    (setq eglot-events-buffer-size 0) ;; 关闭 event log 以提升性能
    (setq eglot-autoshutdown t)       ;; 关闭最后一个 buffer 时关闭 server
    ;; 禁止 Inlay Hints 和 请求语义高亮
    (setq eglot-ignored-server-capabilities '(:inlayHintProvider
					      :semanticTokensProvider))

    ;; 配置 C/C++ 使用特定的 clangd 版本
    (add-to-list 'eglot-server-programs '((c-mode c++-mode) "clangd-19"))

    ;; Eglot 默认使用 Flymake。
    ;; 如果你开启了 global-flycheck-mode，为了避免冲突或重复显示，
    ;; 可以选择在 eglot 启动时禁用 flycheck，或者安装 flycheck-eglot。
    ;; 下面这个 hook 会在 eglot 启动时关闭当前 buffer 的 flycheck
    (add-hook 'eglot-managed-mode-hook (lambda () (flycheck-mode -1)))
    ))

;; ------------------------------------------------------------
;; 方案 B: LSP-Mode (功能丰富，界面华丽)
;; ------------------------------------------------------------
(when (and (eq my/config-profile 'full)
           (eq my/lsp-client 'lsp-mode))
  (use-package lsp-mode
    :commands lsp
    :hook
    (scala-mode . lsp)
    (rust-mode . lsp-deferred)
    (lsp-mode . lsp-lens-mode)
    :custom
    (lsp-eldoc-render-all t)
    (lsp-idle-delay 0.6)
    (lsp-completion-provider :capf) ;; 只有 lsp-mode 需要显式设置这个
    :config
    (add-hook 'lsp-mode-hook 'lsp-ui-mode))

  (use-package lsp-ui
    :commands lsp-ui-mode
    :custom
    (lsp-ui-peek-always-show t)
    (lsp-ui-sideline-show-hover t)
    (lsp-ui-doc-enable nil))

  ;; Scala 专用 (lsp-mode 独有)
  (use-package lsp-metals)

  ;; Treemacs 集成 (lsp-mode 独有)
  (use-package lsp-treemacs
    :after (treemacs lsp)))

;; ============================================================
;; 语言模式 (基础 Mode，无论用哪个 LSP 都需要)
;; ============================================================

;; Emacs 29+ 内置 tree-sitter
(use-package treesit-auto
  :config
  (setq treesit-auto-install t)
  (global-treesit-auto-mode 1))

;; Rust Mode
(use-package rust-mode)

;; Scala Mode
(use-package scala-mode
  :interpreter ("scala" . scala-mode))

;; SBT Mode
(use-package sbt-mode
  :commands sbt-start sbt-command
  :config
  (substitute-key-definition
   'minibuffer-complete-word
   'self-insert-command
   minibuffer-local-completion-map)
   (setq sbt:program-options '("-Dsbt.supershell=false")))

(when (eq my/config-profile 'full)
  (use-package dashboard
    :init
    (setq dashboard-banner-logo-title
          "安和すばるで一す、よろしくね!")
    (setq dashboard-projects-backend 'project-el)
    (setq dashboard-startup-banner
          (expand-file-name "banners/logo.jpeg" user-emacs-directory))
    (setq dashboard-image-banner-max-width 300)
    (setq dashboard-image-banner-max-height 200)
    (setq dashboard-items '((recents . 10)
                            (bookmarks . 5)
                            (projects . 10)))
    :config
    (dashboard-setup-startup-hook)))

;; ============================================================
;; Treemacs (通用文件树，不依赖具体 LSP)
;; ============================================================
(when (eq my/config-profile 'full)
  (use-package treemacs
    :defer t
    :config
    (treemacs-tag-follow-mode)
    :bind
    (:map global-map
          ("M-0" . treemacs-select-window)
          ("C-x t 1" . treemacs-delete-other-windows)
          ("C-x t t" . treemacs)
          ("C-x t B" . treemacs-bookmark)
          ("C-x t C-t" . treemacs-find-file)
          ("C-x t M-t" . treemacs-find-tag)
          ("C-x t a" . treemacs-add-project-to-workspace)
          ("C-x t d" . treemacs-remove-project-from-workspace))
    (:map treemacs-mode-map
          ("/" . treemacs-advanced-helpful-hydra))))

(provide 'init)

;;; init.el ends here
