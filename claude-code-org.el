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
;; when a buffer with the saved one is already running.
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

(defun claude-code-org-follow (path _arg)
  "Resume the Claude session in PATH (\"DIR::SESSION-ID[::INSTANCE]\").

Switch to its buffer instead if the session is already running.  Start
it under INSTANCE (the default instance when absent), prompting for a
new instance name only if a buffer with that name is already running."
  (pcase-let ((`(,dir ,id ,instance) (split-string path "::")))
    (if-let* ((buffer (seq-find (lambda (buf)
                                  (equal id (buffer-local-value 'claude-code-org--session-id buf)))
                                (claude-code--find-all-claude-buffers))))
        (pop-to-buffer buffer)
      (let ((prompt (symbol-function 'claude-code--prompt-for-instance-name)))
        (cl-letf (((symbol-function 'claude-code--directory) (lambda () dir))
                  ((symbol-function 'claude-code--prompt-for-instance-name)
                   (lambda (dir existing-instance-names &optional force-prompt)
                     ;; `claude-code--start' lists the unnamed instance as "default".
                     (if (member (or instance "default") existing-instance-names)
                         (funcall prompt dir existing-instance-names force-prompt)
                       instance))))
          (claude-code--start nil (list "--resume" id) nil t))))))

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
