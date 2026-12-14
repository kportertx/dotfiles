;;; init-agent-quota.el --- Show plan quota next to the agent-shell "Me" label -*- lexical-binding: t; -*-
;;; Commentary:
;; agent-shell (the kportertx fork, branch quota-status-update) keeps the
;; latest `quota/status_update' notification in the shell state as :quota and
;; draws a summary in its text header.  This draws the same summary, such as
;; "5h 46%  7d 81%", after the "Me" label above the live prompt.  Hovering the
;; summary shows every meter with its reset time.
;;
;; Chat mode already relabels on every shell event, including `quota-update',
;; so the label follows new quota data without extra hooks.  With an
;; agent-shell that lacks the quota functions the label is left unchanged.
;;; Code:

(require 'map)

(declare-function agent-shell-chat-boxed-label "agent-shell-chat-mode")
(defvar agent-shell--state)
(declare-function agent-shell--format-quota-indicator "agent-shell-usage")
(declare-function agent-shell--format-quota "agent-shell-usage")
(defvar agent-shell-chat-label-function)

(defun my-agent-quota-label (label)
  "Draw LABEL as `agent-shell-chat-boxed-label' does, plus quota on the live \"Me\".
The live label is the user's one with no :prompt-start."
  (let ((base (agent-shell-chat-boxed-label label))
        (quota (and (fboundp 'agent-shell--format-quota-indicator)
                    (eq (map-elt label :role) 'user)
                    (not (map-elt label :prompt-start))
                    (map-elt agent-shell--state :quota))))
    (if-let* ((summary (and quota (agent-shell--format-quota-indicator quota))))
        (concat base "  "
                (propertize summary 'help-echo (agent-shell--format-quota quota)))
      base)))

;;;###autoload
(define-minor-mode my-agent-quota-mode
  "Show plan quota after the agent-shell \"Me\" label."
  :global t :group 'agent-shell
  (if my-agent-quota-mode
      (setq agent-shell-chat-label-function #'my-agent-quota-label)
    (when (eq agent-shell-chat-label-function #'my-agent-quota-label)
      (setq agent-shell-chat-label-function #'agent-shell-chat-boxed-label))))

(provide 'init-agent-quota)
;;; init-agent-quota.el ends here
