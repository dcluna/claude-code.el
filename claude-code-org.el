;;; claude-code-org.el --- Org links that resume Claude Code sessions -*- lexical-binding: t; -*-

;; Author: Daniel Luna <dluna@homeroom.com>
;; Keywords: tools, ai, org
;; URL: https://github.com/stevemolitor/claude-code.el

;;; Commentary:
;; Adds a "claude-session" Org link type.  Run `org-store-link' in a
;; Claude buffer, insert the link anywhere, and follow it to resume that
;; session with "claude --resume".
;;
;; Link format: [[claude-session:/abs/project/dir/::SESSION-UUID][desc]]

;;; Code:
(require 'ol)
(require 'claude-code)

(defun claude-code-org--project-dir (dir)
  "Return Claude CLI's transcript directory for project DIR."
  ;; Claude CLI munges the path by replacing every non-alphanumeric char with "-".
  (expand-file-name
   (replace-regexp-in-string "[^[:alnum:]]" "-"
                             (directory-file-name (file-truename dir)))
   "~/.claude/projects/"))

(defun claude-code-org--latest-session-id (dir)
  "Return the id of the most recently written session for DIR."
  ;; ponytail: newest transcript wins; wrong if two instances share DIR. Upgrade: SessionStart hook.
  (when-let* ((files (directory-files (claude-code-org--project-dir dir) t "\\.jsonl\\'"))
              (newest (car (sort files #'file-newer-than-file-p))))
    (file-name-base newest)))

(defun claude-code-org-follow (path _arg)
  "Resume the Claude session in PATH (\"DIR::SESSION-ID\")."
  (pcase-let ((`(,dir ,id) (split-string path "::")))
    (cl-letf (((symbol-function 'claude-code--directory) (lambda () dir)))
      (claude-code--start nil (list "--resume" id) nil t))))

(defun claude-code-org-store-link ()
  "Store a link to the Claude session in the current claude-code buffer."
  (when (claude-code--buffer-p (current-buffer))
    (let* ((dir (claude-code--directory))
           (id (claude-code-org--latest-session-id dir)))
      (when id
        (org-link-store-props
         :type "claude-session"
         :link (format "claude-session:%s::%s" dir id)
         :description (format "Claude %s (%s)" (abbreviate-file-name dir) (substring id 0 8)))))))

(org-link-set-parameters "claude-session"
                         :follow #'claude-code-org-follow
                         :store #'claude-code-org-store-link)

(provide 'claude-code-org)
;;; claude-code-org.el ends here
