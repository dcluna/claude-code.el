;;; claude-code-org.el --- Org links that resume Claude Code sessions -*- lexical-binding: t; -*-

;; Author: Daniel Luna <dluna@homeroom.com>
;; Keywords: tools, ai, org
;; URL: https://github.com/stevemolitor/claude-code.el

;;; Commentary:
;; Adds a "claude-session" Org link type.  Run `org-store-link' in a
;; Claude buffer, insert the link anywhere, and follow it to resume that
;; session with "claude --resume".
;;
;; The session id comes from the Claude CLI's SessionStart hook.  Add
;; this to ~/.claude/settings.json, with bin/claude-code-hook-wrapper
;; on your PATH:
;;
;;   "SessionStart": [{"matcher": "",
;;                     "hooks": [{"type": "command",
;;                                "command": "claude-code-hook-wrapper session-start"}]}]
;;
;; Link format: [[claude-session:/abs/project/dir/::SESSION-UUID][desc]]

;;; Code:
(require 'ol)
(require 'claude-code)

(defvar-local claude-code-org--session-id nil
  "Id of the Claude session running in this buffer.

Set from the CLI's SessionStart hook, so it follows /clear and /resume.")

(defun claude-code-org--track-session (message)
  "Record the session id from a session-start MESSAGE in its Claude buffer.

MESSAGE is a `claude-code-event-hook' plist.  Always return nil so other
hook functions still run and nothing is sent back to the CLI."
  (when-let* (((eq (plist-get message :type) 'session-start))
              (buffer (get-buffer (plist-get message :buffer-name)))
              (json (plist-get message :json-data)))
    (with-current-buffer buffer
      (setq claude-code-org--session-id
            (gethash "session_id" (json-parse-string json)))))
  nil)

(add-hook 'claude-code-event-hook #'claude-code-org--track-session)

(defun claude-code-org-follow (path _arg)
  "Resume the Claude session in PATH (\"DIR::SESSION-ID\").

Switch to its buffer instead if the session is already running."
  (pcase-let ((`(,dir ,id) (split-string path "::")))
    (if-let* ((buffer (seq-find (lambda (buf)
                                  (equal id (buffer-local-value 'claude-code-org--session-id buf)))
                                (claude-code--find-all-claude-buffers))))
        (pop-to-buffer buffer)
      (cl-letf (((symbol-function 'claude-code--directory) (lambda () dir)))
        (claude-code--start nil (list "--resume" id) nil t)))))

(defun claude-code-org-store-link ()
  "Store a link to the Claude session in the current claude-code buffer."
  (when (claude-code--buffer-p (current-buffer))
    (let ((dir (claude-code--directory))
          (id (or claude-code-org--session-id
                  (user-error "No session id yet; add a SessionStart hook running \"claude-code-hook-wrapper session-start\""))))
      (org-link-store-props
       :type "claude-session"
       :link (format "claude-session:%s::%s" dir id)
       :description (format "Claude %s (%s)" (abbreviate-file-name dir) (substring id 0 8))))))

(org-link-set-parameters "claude-session"
                         :follow #'claude-code-org-follow
                         :store #'claude-code-org-store-link)

(provide 'claude-code-org)
;;; claude-code-org.el ends here
