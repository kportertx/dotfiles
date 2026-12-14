;;; init-agent-ui-gate.el --- Give Agent UI only to agent-workspace agents -*- lexical-binding: t; -*-
;;; Commentary:
;; `agent-ui-mode' is global: it adds the canvas text to every agent-shell
;; system prompt, sets AGENT_UI_SESSION in every ACP client's environment, and
;; lists its MCP server for every session.  agent-workspace needs all three for
;; its agents, but a standard agent-shell should answer in chat only.  This
;; keeps the mode on and gates those three points on `my-agent-ui-session-p'.
;;; Code:

(require 'map)
(require 'seq)

(defvar agent-workspace--starting)
(defvar agent-workspace--agent)

(defun my-agent-ui-session-p ()
  "Return non-nil in an agent-workspace agent's buffer, or while one starts.
`agent-workspace--starting' is bound while the agent's client and system
prompt are made, and `agent-workspace--agent' is set in its buffer after."
  (or (bound-and-true-p agent-workspace--starting)
      (bound-and-true-p agent-workspace--agent)))

(defun my-agent-ui-gate--args (orig args)
  "Call ORIG on ARGS in a workspace agent, and return ARGS unchanged elsewhere."
  (if (my-agent-ui-session-p) (funcall orig args) args))

(defun my-agent-ui-gate--prompt (orig prompt)
  "Call ORIG on PROMPT in a workspace agent, and return PROMPT unchanged elsewhere."
  (if (my-agent-ui-session-p) (funcall orig prompt) prompt))

(defun my-agent-ui-gate--servers (servers)
  "Return the vector SERVERS without Agent UI's MCP server outside a workspace.
Returns nil when nothing is left, as `agent-shell--mcp-servers' does for none.

For example, outside a workspace [((name . \"agent-ui\"))] returns nil."
  (if (my-agent-ui-session-p)
      servers
    (when-let* ((kept (seq-remove (lambda (server)
                                    (equal (map-elt server 'name) "agent-ui"))
                                  servers))
                ((not (seq-empty-p kept))))
      (vconcat kept))))

;;;###autoload
(define-minor-mode my-agent-ui-gate-mode
  "Limit Agent UI to agent-workspace agents."
  :global t :group 'agent-shell
  (if my-agent-ui-gate-mode
      (progn
        (advice-add 'agent-ui--client-environment-a :around #'my-agent-ui-gate--args)
        (advice-add 'agent-ui--system-prompt-a :around #'my-agent-ui-gate--prompt)
        (advice-add 'agent-shell--mcp-servers :filter-return #'my-agent-ui-gate--servers))
    (advice-remove 'agent-ui--client-environment-a #'my-agent-ui-gate--args)
    (advice-remove 'agent-ui--system-prompt-a #'my-agent-ui-gate--prompt)
    (advice-remove 'agent-shell--mcp-servers #'my-agent-ui-gate--servers)))

(provide 'init-agent-ui-gate)
;;; init-agent-ui-gate.el ends here
