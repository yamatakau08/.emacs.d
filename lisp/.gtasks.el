;;; -*- lexical-binding: t; -*-
(use-package gtasks
  :unless (eq window-system 'w32)
  :ensure t

  :config
  (setq gtasks--redirect-uri "http://localhost")

  (when-let* ((client-id (plist-get (car (auth-source-search :host "gtasks")) :client-id)))
    (setopt gtasks-client-id client-id))
  (when-let* ((client-secret (auth-source-pick-first-password :host "gtasks")))
    (setopt gtasks-client-secret client-secret))

  )

(provide '.gtasks)
