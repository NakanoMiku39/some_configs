;;; early-init.el -*- lexical-binding: t; -*-

;; 在 init.el 之前执行，用于最早期的优化

;; 由 Straight 管理第三方包，并在启动期间减少垃圾回收。
(setq package-enable-at-startup nil
      gc-cons-threshold (* 200 1024 1024))

;; 启动时最大化
;; (push '(fullscreen . maximized) default-frame-alist)

;; 禁止调整 frame 大小
;; (setq frame-inhibit-implied-resize t)

;; 禁止 UI 元素（比在 init.el 中设置更快）
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
