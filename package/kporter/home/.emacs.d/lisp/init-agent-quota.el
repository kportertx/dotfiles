;;; init-agent-quota.el --- Show plan quota next to the agent-shell "Me" label -*- lexical-binding: t; -*-
;;; Commentary:
;; The Claude adapter sends `quota/status_update' notifications that agent-shell
;; does not handle (they show up as "Unhandled" blocks when ACP logging is on).
;; This keeps the latest one per shell and draws a short summary, such as
;; "5h 46%  7d 81%", after the "Me" label above the live prompt.  Hovering the
;; summary shows every meter with its reset time.
;;
;; Relies on agent-shell internals: `agent-shell--on-notification',
;; `agent-shell-chat-label-function', and `agent-shell-chat--relabel'.
;;; Code:

(require 'map)
(require 'seq)
(require 'subr-x)

(declare-function agent-shell-chat-boxed-label "agent-shell-chat-mode")
(declare-function agent-shell-chat--relabel "agent-shell-chat-mode")
(defvar agent-shell-chat-label-function)

(defvar-local my-agent-quota--params nil
  "Params of the last `quota/status_update' this shell buffer received.")

(defun my-agent-quota--window (iso)
  "Return ISO, a duration such as \"PT5H\" or \"P7D\", as \"5h\" or \"7d\".
Returns nil for anything else."
  (when (and (stringp iso)
             (string-match "\\`P\\(?:\\([0-9]+\\)D\\)?\\(?:T\\(?:\\([0-9]+\\)H\\)?\\(?:\\([0-9]+\\)M\\)?\\)?\\'" iso))
    (cond ((match-string 1 iso) (concat (match-string 1 iso) "d"))
          ((match-string 2 iso) (concat (match-string 2 iso) "h"))
          ((match-string 3 iso) (concat (match-string 3 iso) "m")))))

(defun my-agent-quota--meters (params)
  "Return every meter of PARAMS as (POOL . METER), across pools."
  (seq-mapcat (lambda (pool)
                (mapcar (lambda (meter) (cons pool meter))
                        (append (map-elt pool 'meters) nil)))
              (append (map-elt params 'pools) nil)))

(defun my-agent-quota--name (pool meter)
  "Return the short name that heads METER's percentage in POOL.
The plan pool is the default and gets only the window, such as \"5h\".  Any
other pool adds the first word of its label first, such as \"fable 7d\" or
\"extra\" when the meter has no window."
  (let* ((window (my-agent-quota--window (map-elt meter 'window)))
         (word (unless (equal (map-elt pool 'poolId) "plan")
                 (car (split-string (downcase (or (map-elt pool 'label) "")))))))
    (string-join (delq nil (list word (or window (unless word (map-elt meter 'label))))) " ")))

(defun my-agent-quota--summary (params)
  "Return a short usage string for PARAMS, or nil when no meter has a percentage.
A meter that reports a status other than ok is drawn in `warning' or `error'."
  (let ((parts (delq nil
                     (mapcar
                      (lambda (entry)
                        (let ((meter (cdr entry)))
                          (when-let* ((pct (map-elt meter 'usedPercent)))
                            (let ((text (format "%s %d%%" (my-agent-quota--name (car entry) meter)
                                                (round pct)))
                                  (status (map-elt meter 'status)))
                              (cond ((equal status "warning") (propertize text 'face 'warning))
                                    ((and status (not (equal status "ok")))
                                     (propertize text 'face 'error))
                                    (t text))))))
                      (my-agent-quota--meters params)))))
    (when parts (string-join parts "  "))))

(defun my-agent-quota--help (params)
  "Return a multi-line description of every meter in PARAMS."
  (mapconcat
   (lambda (entry)
     (let ((pool (car entry)) (meter (cdr entry)))
       (concat (unless (equal (map-elt pool 'poolId) "plan")
                 (concat (map-elt pool 'label) ", "))
               (or (map-elt meter 'label) (map-elt meter 'meterId))
               (when-let* ((pct (map-elt meter 'usedPercent))) (format ": %s%%" pct))
               (when-let* ((status (map-elt meter 'status))) (format " (%s)" status))
               (when-let* ((used (map-elt meter 'used)) (limit (map-elt meter 'limit)))
                 (format ", %s of %s%s" used limit
                         (if-let* ((unit (map-elt meter 'unit))) (concat " " unit) "")))
               (when-let* ((at (map-elt meter 'resetsAt))
                           (time (ignore-errors (date-to-time at))))
                 (format ", resets %s" (format-time-string "%a %b %e %H:%M" time))))))
   (my-agent-quota--meters params)
   "\n"))

(defun my-agent-quota-label (label)
  "Draw LABEL as `agent-shell-chat-boxed-label' does, plus quota on the live \"Me\".
The live label is the user's one with no :prompt-start."
  (let ((base (agent-shell-chat-boxed-label label))
        (summary (and my-agent-quota--params
                      (eq (map-elt label :role) 'user)
                      (not (map-elt label :prompt-start))
                      (my-agent-quota--summary my-agent-quota--params))))
    (if summary
        (concat base "  "
                (propertize summary
                            'help-echo (my-agent-quota--help my-agent-quota--params)))
      base)))

(defun my-agent-quota--on-notification (orig &rest args)
  "Around advice for `agent-shell--on-notification'.
Keep a `quota/status_update' in its shell buffer and redraw the label, instead
of letting it become an \"Unhandled\" block.  ORIG and ARGS are the advised call."
  (let* ((notification (plist-get args :acp-notification)))
    (if (equal (map-elt notification 'method) "quota/status_update")
        (when-let* ((buffer (map-elt (plist-get args :state) :buffer))
                    ((buffer-live-p buffer)))
          (with-current-buffer buffer
            (setq my-agent-quota--params (map-elt notification 'params))
            (ignore-errors (agent-shell-chat--relabel))))
      (apply orig args))))

;;;###autoload
(define-minor-mode my-agent-quota-mode
  "Show plan quota after the agent-shell \"Me\" label."
  :global t :group 'agent-shell
  (if my-agent-quota-mode
      (progn
        (setq agent-shell-chat-label-function #'my-agent-quota-label)
        (advice-add 'agent-shell--on-notification :around #'my-agent-quota--on-notification))
    (when (eq agent-shell-chat-label-function #'my-agent-quota-label)
      (setq agent-shell-chat-label-function #'agent-shell-chat-boxed-label))
    (advice-remove 'agent-shell--on-notification #'my-agent-quota--on-notification)))

(provide 'init-agent-quota)
;;; init-agent-quota.el ends here
