;;; dot-config/doom/load/gptel.el -*- lexical-binding: t; -*-

(defvar dr/gptel-directory
  (expand-file-name ".local/share/gptel/" abbreviated-home-dir)
  "Directory for persistent gptel conversations.")

(defun dr/gptel-sanitize-name (name)
  "Convert NAME into a filesystem-friendly conversation name."
  (let* ((name (string-trim name "\\*+" "\\*+"))
         (name (string-trim name))
         (name (replace-regexp-in-string
                "[^[:alnum:]_-]+" "_" name)))
    (if (string-empty-p name)
        "chat"
      name)))

(defun dr/gptel-save-conversation (&rest _)
  "Save the current gptel conversation after a response."
  (when (and (bound-and-true-p gptel-mode)
             buffer-file-name
             (buffer-modified-p))
    (save-buffer)))

(defun dr/gptel-create-file ()
  "Associate a new gptel buffer with a timestamped Org file."
  (let* ((name (dr/gptel-sanitize-name (buffer-name)))
         (prefix (format-time-string "%Y-%m-%d_%H-%M-%S-"))
         (suffix (concat "-" name ".org")))

    (make-directory dr/gptel-directory t)

    (set-visited-file-name
     (make-temp-file
      (expand-file-name prefix dr/gptel-directory)
      nil suffix))))

(defun dr/gptel-setup-persistence ()
  "Initialize persistence for new and existing gptel conversations."
  (when (and (bound-and-true-p gptel-mode)
             (derived-mode-p 'org-mode))

    ;; Create a file only for new conversations.
    (unless buffer-file-name
      (dr/gptel-create-file))

    ;; Configure persistence for managed conversations only.
    (when (file-in-directory-p buffer-file-name
                               dr/gptel-directory)

      (auto-save-mode -1)

      (add-hook 'gptel-post-response-functions
                #'dr/gptel-save-conversation nil t))))

(add-hook 'gptel-post-response-functions
          #'dr/gptel-save-conversation nil t)

(add-hook 'gptel-mode-hook #'dr/gptel-setup-persistence)

(defun dr/gptel-format-conversation (file)
  "Return a human-readable conversation title for FILE."
  (let ((name (file-name-base file)))
    (if (string-match
         (concat
          "\\`"
          "\\([0-9-]+\\)_"
          "\\([0-9-]+\\)-"
          "[[:alnum:]]\\{6\\}-"
          "\\(.+\\)"
          "\\'")
         name)
        (let ((date  (match-string 1 name))
              (time  (match-string 2 name))
              (title (match-string 3 name)))
          (format "%s  %s   %s"
                  date
                  (subst-char-in-string ?- ?: time)
                  (subst-char-in-string ?_ ?\s title)))
      name)))

(defun dr/gptel-list-conversations ()
  "Select and resume a saved gptel conversation."
  (interactive)
  (require 'gptel)

  (unless (file-directory-p dr/gptel-directory)
    (user-error "No saved gptel conversations"))

  (let* ((files
          (nreverse
           (directory-files
            dr/gptel-directory nil "\\`[0-9].*\\.org\\'")))
         (candidates nil))

    (unless files
      (user-error "No saved gptel conversations"))

    ;; Associate human-readable titles with actual filenames.
    (dolist (file files)
      (let* ((title (dr/gptel-format-conversation file))
             (label title)
             (index 2))

        ;; Preserve conversations with identical displayed titles.
        (while (assoc label candidates)
          (setq label (format "%s <%d>" title index)
                index (1+ index)))

        (push (cons label file) candidates)))

    (setq candidates (nreverse candidates))

    (let* ((choice
            (completing-read "Conversation: "
                             candidates nil t))
           (file
            (expand-file-name
             (cdr (assoc choice candidates))
             dr/gptel-directory)))

      (find-file file)

      (unless (bound-and-true-p gptel-mode)
        (gptel-mode 1))

      (add-hook 'gptel-post-response-functions
                #'dr/gptel-save-conversation nil t)

      (goto-char (point-max)))))

(with-eval-after-load 'gptel
  (let ((hline (make-string 60 ?-)))
    (setf (alist-get 'org-mode gptel-prompt-prefix-alist)
          (concat hline hline "\n\n* ")
          (alist-get 'org-mode gptel-response-prefix-alist)
          (concat hline hline "\n\n"))))

(defun dr/gptel-agent-prompt (name)
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name
      (format "agents/%s.md" name)
      doom-user-dir))
    (buffer-string)))

(advice-add 'gptel :after #'doom/windows-maximize-vertically)

(after! gptel
  (setq gptel-model 'gpt-6.3-astra
        gptel-backend
        ; gptel-org-convert-response nil
        ; gptel-use-tools nil
        ; gptel-tools nil
        ; gptel-confirm-tool-calls t
        (gptel-make-openai-oauth "OpenAI-sub"
                                 :stream t
                                 :models '(gpt-6.3-astra
                                           gpt-6.2-sol
                                           gpt-6-astra
                                           gpt-6.1-sol
                                           gpt-6.1-terra
                                           gpt-6.1-luna
                                           gpt-6-sol)))

  (gptel-make-preset 'teacher
                     :description "Technical teacher"
                     :system (dr/gptel-agent-prompt "teacher")
                     ; :use-tools t
                     ; :tools '("Read" "Glob" "Grep")
                     ; :confirm-tool-calls t
                     :use-tools nil)

  (gptel-make-preset 'communication
                     :description "Writing and Communication Agent"
                     :system (dr/gptel-agent-prompt "communication")
                     :use-tools nil)

  (gptel-make-preset 'network_engineer
                     :description "Senior network engineer"
                     :system (dr/gptel-agent-prompt "network_engineer")
                     :use-tools nil)

  (gptel-make-preset 'sysadmin
                     :description "Linux system administrator"
                     :system (dr/gptel-agent-prompt "sysadmin")
                     :use-tools nil)

  (gptel-make-preset 'code-reviewer
                     :description "Code Reviewer"
                     :system (dr/gptel-agent-prompt "coding/code-reviewer")
                     :use-tools nil)

  (gptel-make-preset 'code-security-auditor
                     :description "Code Security Auditor"
                     :system (dr/gptel-agent-prompt "coding/security-auditor")
                     :use-tools nil)

  (gptel-make-preset 'code-test-engineer
                     :description "Code test engineer"
                     :system (dr/gptel-agent-prompt "coding/test-engineer")
                     :use-tools nil

  )
  (gptel-make-preset 'web-performance-auditor
                     :description "Code web performance auditor"
                     :system (dr/gptel-agent-prompt "coding/web-performance-auditor")
                     :use-tools nil
  )

  (gptel--apply-preset 'teacher #'set-default)
)
