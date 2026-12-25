;;; -*- lexical-binding: t; -*-
(use-package ellama
  :ensure t

  :custom
  (ellama-generate-commit-message-template "<INSTRUCTIONS>
You are a professional software developer.

Write a concise commit message based on a diff in the following format:
<FORMAT>
The first line should contain a short title describing major changes in functionality.
</FORMAT>
<EXAMPLE>
Improve abc
</EXAMPLE>

**Reply with the commit message only, and without any quotes.**
</INSTRUCTIONS>

<DIFF>
%s
</DIFF>"
   "Prompt template for `ellama-generate-commit-message'.")

  :init
  ;; setup key bindings
  ;;(setopt ellama-keymap-prefix "C-c e")
  ;; language you want ellama to translate to
  (setopt ellama-language "Japanese")
  (require 'llm-ollama)
  ;; normal conversation
  (setopt ellama-provider
	  (make-llm-ollama
	   :chat-model "gemma3:latest" ; gpt-oss-20b is too slow
	   :default-chat-non-standard-params '(("num_ctx" . 8192))))
  (setopt ellama-providers
	  '(("gemini-3-flash-preview" . (make-llm-gemini
					 :key (auth-source-pick-first-password :host "gemini" :user "gemini-api")
					 :chat-model "gemini-3-flash-preview"))
	    ;; gemini-2.5-pro is not available free tier
	    ("gemini-2.5-flash" . (make-llm-gemini
				   :key (auth-source-pick-first-password :host "gemini" :user "gemini-api")
				   :chat-model "gemini-2.5-flash"))
	    ("gemini-2.5-flash-lite" . (make-llm-gemini
				   :key (auth-source-pick-first-password :host "gemini" :user "gemini-api")
				   :chat-model "gemini-2.5-flash-lite"))
	    ))

  :config
  ;; to suppress auto-insert mode
  (advice-add 'ellama-new-session :around
              (lambda (orig-fun &rest args)
                (let ((auto-insert nil))
                  (apply orig-fun args))))

  (defun my-ellama-write ()
    "Rewrite text and insert the result one line below."
    (interactive)
    (ellama-context-reset)
    (when (region-active-p)
      (ellama-context-add-selection))
    (ellama-stream (format ellama-write-prompt-template "校正して")
		   :point (save-excursion
			    (when (= (forward-line 1) 1)
			      (goto-char (point-max))
			      (insert "\n"))
			    (insert "\n")
			    (line-beginning-position))
		   :filter (when (derived-mode-p 'org-mode)
			     #'ellama--translate-markdown-to-org-filter)))

  (defun my-ellama-generate-commit-message ()
    "Show the commit message genereated by ellama-generate-commit-message in the buffer *ellama-commit-message*"
    (interactive)
    (when-let* ((default-directory
		 (if (string= ".git"
                              (car (reverse
                                    (cl-remove
                                     ""
                                     (file-name-split default-directory)
                                     :test #'string=))))
                     (file-name-parent-directory default-directory)
                   default-directory))
		(diff (or (ellama--diff-cached)(ellama--diff))))
      (let* ((buf-name "*ellama-commit-message*")
	     (buf (get-buffer-create buf-name)))
	(pop-to-buffer buf)
	(with-current-buffer buf
	  (erase-buffer)
	  (ellama-stream
	   (format ellama-generate-commit-message-template diff)
	   :provider ellama-coding-provider)))))

  )

(provide '.ellama)
