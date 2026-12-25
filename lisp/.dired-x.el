;;; -*- lexical-binding: t; -*-

(use-package dired-x
  :custom
  ;; supress C-x C-j not to assign dired-jump
  ;; prefer C-x C-j skk-mode
  (dired-bind-jump nil))

(provide '.dired-x)
