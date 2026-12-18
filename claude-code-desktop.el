;;; claude-code-desktop.el --- Restore Claude sessions with desktop-save-mode -*- lexical-binding: t; -*-

;; Author: Daniel Luna <dluna@homeroom.com>
;; Keywords: tools, ai
;; URL: https://github.com/stevemolitor/claude-code.el

;;; Commentary:
;; Saves each Claude buffer's directory, session id and instance name in
;; the desktop file, and resumes them with "claude --resume" when
;; `desktop-read' restores the desktop.
;;
;; The session id is `claude-code-org--session-id'.  When Emacs exits,
;; it is refreshed from /status in every running Claude buffer before
;; desktop saves; desktop's idle autosaves use the stored value.  A
;; buffer with no session id is not restored.
;;
;; Usage: (require 'claude-code-desktop) and turn on `desktop-save-mode'.

;;; Code:
(require 'desktop)
(require 'claude-code-org)

(defun claude-code-desktop--save (_desktop-dirname)
  "Return what resumes this Claude buffer: (DIR SESSION-ID INSTANCE)."
  (list (claude-code--directory)
        claude-code-org--session-id
        (claude-code--extract-instance-name-from-buffer-name (buffer-name))))

(defun claude-code-desktop--enable ()
  "Save the current Claude buffer in the desktop."
  (setq-local desktop-save-buffer #'claude-code-desktop--save))

(add-hook 'claude-code-start-hook #'claude-code-desktop--enable)

(defun claude-code-desktop--refresh-session-ids ()
  "Read the session id of every running Claude buffer from /status.

Keep a buffer's stored id when /status doesn't answer, e.g. while its
CLI is busy.  Always return t, so Emacs goes on exiting."
  (when desktop-save-mode
    ;; ponytail: up to 5s per unresponsive buffer, one at a time; send
    ;; /status to every buffer before waiting if shutdown drags.
    (dolist (buffer (claude-code--find-all-claude-buffers))
      (when (process-live-p (get-buffer-process buffer))
        (with-current-buffer buffer
          (when-let* ((id (ignore-errors (claude-code-org--read-session-id))))
            (setq claude-code-org--session-id id))))))
  t)

;; Depth -50 so it runs before `desktop-kill' saves the desktop.
(add-hook 'kill-emacs-query-functions #'claude-code-desktop--refresh-session-ids -50)

(defun claude-code-desktop--restore (_file-name _buffer-name misc)
  "Resume the Claude session in MISC, a list (DIR SESSION-ID INSTANCE).

Return its buffer, or nil when MISC has no session id."
  (pcase-let ((`(,dir ,id ,instance) misc))
    (when id
      (claude-code-org--resume dir (list "--resume" id) instance)
      (get-buffer (claude-code-org--buffer-name dir instance)))))

;; Claude buffers keep their terminal backend's major mode.
;; ponytail: claims every desktop-saved buffer in these modes; only
;; Claude buffers set `desktop-save-buffer' in them today.
(dolist (mode '(eat-mode vterm-mode ghostel-mode))
  (add-to-list 'desktop-buffer-mode-handlers
               (cons mode #'claude-code-desktop--restore)))

(provide 'claude-code-desktop)
;;; claude-code-desktop.el ends here
