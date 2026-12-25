;;; -*- lexical-binding: t -*-

;; Measured in bytes.
(setq gc-cons-threshold most-positive-fixnum)
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 32 1000 1000)
                  gc-cons-percentage 0.2)))

(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(setq frame-inhibit-implied-resize t
      inhibit-startup-screen t
      menu-bar-mode nil
      tool-bar-mode nil
      scroll-bar-mode nil)

(when (fboundp 'pgtk-set-monitor-scale-factor)
  (pgtk-set-monitor-scale-factor "eDP-1-NE135A1M-NY1" 1))
