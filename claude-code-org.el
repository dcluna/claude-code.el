;;; claude-code-org.el --- Org links that resume Claude Code sessions -*- lexical-binding: t; -*-

;; Author: Daniel Luna <dluna@homeroom.com>
;; Keywords: tools, ai, org
;; URL: https://github.com/stevemolitor/claude-code.el

;;; Commentary:
;; Adds a "claude-session" Org link type.  Run `org-store-link' in a
;; Claude buffer, insert the link anywhere, and follow it to resume that
;; session with "claude --resume".
;;
;; The session id is read on demand: storing a link sends /status to
;; the Claude buffer, reads its "Session ID:" line and closes the dialog.
;;
;; The link also keeps the buffer's instance name, so following it
;; reopens the session under that name.  It only prompts for a new name
;; when a buffer with the saved one is already running.  If the session
;; itself is running under another name, it asks whether to switch to
;; it, fork it into a new buffer, or rename that buffer.
;;
;; Link format: [[claude-session:/abs/project/dir/::SESSION-UUID::INSTANCE][desc]]
;; ("::INSTANCE" is omitted for the default, unnamed instance.)

;;; Code:
(require 'ol)
(require 'claude-code)

(defvar-local claude-code-org--session-id nil
  "Session id last read from /status in this buffer.

Only used to find a running buffer when following a link; it goes stale
after /clear or /resume until the next `org-store-link'.")

(defun claude-code-org--read-session-id ()
  "Return the session id of the Claude CLI in the current buffer.

Send /status, wait up to 5 seconds for its \"Session ID:\" line, then
send <escape> to close the dialog."
  ;; ponytail: scrapes the /status TUI; breaks if the CLI renames the field.
  (claude-code--term-send-string claude-code-terminal-backend "/status")
  (sit-for 0.1)
  (claude-code--term-send-string claude-code-terminal-backend (kbd "RET"))
  (unwind-protect
      (with-timeout (5 (user-error "No \"Session ID:\" in /status output"))
        ;; Only search the screen, where the dialog renders, not the scrollback.
        (while (not (save-excursion
                      (goto-char (point-max))
                      (re-search-backward "Session ID: +\\([0-9a-f-]\\{36\\}\\)"
                                          (save-excursion (forward-line -60) (point)) t)))
          (accept-process-output (get-buffer-process (current-buffer)) 0.1))
        (match-string-no-properties 1))
    (claude-code--term-send-string claude-code-terminal-backend (kbd "ESC"))))

(defvar claude-code-org--renamed-buffers nil
  "Alist of (ORIGINAL-NAME . BUFFER) for Claude buffers renamed by links.

The CLI keeps sending hook events under the name its buffer started
with (its CLAUDE_BUFFER_NAME), so `claude-code-org--translate-hook-buffer'
maps that name to the buffer's current one.")

(defun claude-code-org--translate-hook-buffer (args)
  "Point `claude-code-handle-hook' ARGS at a buffer renamed by a link.

Leave ARGS alone when a live buffer has the original name again, since
its hooks then belong to that buffer."
  (pcase-let ((`(,type ,name . ,rest) args))
    (if-let* (((not (get-buffer name)))
              (buffer (alist-get name claude-code-org--renamed-buffers nil nil #'equal))
              ((buffer-live-p buffer)))
        `(,type ,(buffer-name buffer) ,@rest)
      args)))

(advice-add 'claude-code-handle-hook :filter-args #'claude-code-org--translate-hook-buffer)

(defun claude-code-org--buffer-name (dir instance)
  "Return the Claude buffer name for INSTANCE in DIR."
  (cl-letf (((symbol-function 'claude-code--directory) (lambda () dir)))
    (claude-code--buffer-name instance)))

(defun claude-code-org--rename (buffer name)
  "Rename Claude BUFFER to NAME, keeping its CLI hook events routed to it."
  (unless (rassq buffer claude-code-org--renamed-buffers)
    (push (cons (buffer-name buffer) buffer) claude-code-org--renamed-buffers))
  (with-current-buffer buffer
    (rename-buffer name)))

(defun claude-code-org--resume (dir switches instance)
  "Start Claude in DIR with SWITCHES under INSTANCE.

Prompt for a new instance name only if a buffer for INSTANCE is already
running."
  (let ((prompt (symbol-function 'claude-code--prompt-for-instance-name)))
    (cl-letf (((symbol-function 'claude-code--directory) (lambda () dir))
              ((symbol-function 'claude-code--prompt-for-instance-name)
               (lambda (dir existing-instance-names &optional force-prompt)
                 ;; `claude-code--start' lists the unnamed instance as "default".
                 (if (member (or instance "default") existing-instance-names)
                     (funcall prompt dir existing-instance-names force-prompt)
                   instance))))
      (claude-code--start nil switches nil t))))

(defun claude-code-org--open-running (buffer dir id instance)
  "Open session ID, already running in BUFFER, as INSTANCE in DIR.

Switch to BUFFER when its name already matches INSTANCE.  Otherwise ask
whether to switch to it, fork the session into a new INSTANCE buffer, or
rename BUFFER to INSTANCE (offered only when that name is free)."
  (let ((name (claude-code-org--buffer-name dir instance)))
    (if (equal (buffer-name buffer) name)
        (pop-to-buffer buffer)
      (pcase (car (read-multiple-choice
                   (format "Session already running in %s" (buffer-name buffer))
                   `((?s "switch" ,(format "Switch to %s" (buffer-name buffer)))
                     (?f "fork" ,(format "Resume a copy with a new session id in %s" name))
                     ,@(unless (get-buffer name)
                         `((?r "rename" ,(format "Rename %s to %s" (buffer-name buffer) name)))))))
        (?s (pop-to-buffer buffer))
        (?f (claude-code-org--resume dir (list "--resume" id "--fork-session") instance))
        (?r (claude-code-org--rename buffer name)
            (pop-to-buffer buffer))))))

(defun claude-code-org-follow (path _arg)
  "Resume the Claude session in PATH (\"DIR::SESSION-ID[::INSTANCE]\").

Start it under INSTANCE (the default instance when absent), prompting
for a new instance name only if a buffer with that name is already
running.  If the session is already running, see
`claude-code-org--open-running'."
  (pcase-let ((`(,dir ,id ,instance) (split-string path "::")))
    (if-let* ((buffer (seq-find (lambda (buf)
                                  (equal id (buffer-local-value 'claude-code-org--session-id buf)))
                                (claude-code--find-all-claude-buffers))))
        (claude-code-org--open-running buffer dir id instance)
      (claude-code-org--resume dir (list "--resume" id) instance))))

(defun claude-code-org-store-link ()
  "Store a link to the Claude session in the current claude-code buffer."
  (when (claude-code--buffer-p (current-buffer))
    (let ((dir (claude-code--directory))
          (id (setq claude-code-org--session-id (claude-code-org--read-session-id)))
          (instance (claude-code--extract-instance-name-from-buffer-name (buffer-name))))
      (org-link-store-props
       :type "claude-session"
       :link (concat (format "claude-session:%s::%s" dir id)
                     (when instance (format "::%s" instance)))
       :description (format "Claude %s%s (%s)" (abbreviate-file-name dir)
                            (if instance (format ":%s" instance) "")
                            (substring id 0 8))))))

(org-link-set-parameters "claude-session"
                         :follow #'claude-code-org-follow
                         :store #'claude-code-org-store-link)

(provide 'claude-code-org)
;;; claude-code-org.el ends here
