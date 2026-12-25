;;; -*- lexical-binding: t; -*-

(use-package simple
  :custom
  (line-number-mode t)
  (column-number-mode t)

  :bind
  ("C-M-d" . delete-trailing-whitespace)
  )

(provide '.simple)
