;;; init-buffer-menu.el --- Mouse actions on the modeline buffer name -*- lexical-binding: t; -*-
;;; Commentary:
;; Left click on the buffer name in the modeline copies the file path, or the
;; buffer name when the buffer has no file.  Right click pops up a menu of
;; actions on that buffer.  doom-modeline's buffer segment uses
;; `mode-line-buffer-identification-keymap', so rebinding it there covers the
;; segment.  Tests: ~/.emacs.d/test/init-buffer-menu-tests.el.
;;; Code:

(require 'seq)
(require 'project)

(declare-function agent-shell-session-id "agent-shell")
(declare-function agent-shell-reload "agent-shell")
(defvar doom-modeline--buffer-file-name)

;;; Actions
;; Each takes the clicked BUFFER and the clicked WINDOW (which may be nil).

(defun my-buffer-menu--copy (text)
  "Put TEXT on the kill ring and say so."
  (kill-new text)
  (message "Copied: %s" text))

(defun my-buffer-menu-copy-name (buffer _window)
  "Copy BUFFER's name."
  (my-buffer-menu--copy (buffer-name buffer)))

(defun my-buffer-menu-copy-path (buffer _window)
  "Copy the full path of the file BUFFER visits."
  (my-buffer-menu--copy (buffer-file-name buffer)))

(defun my-buffer-menu-copy-primary (buffer window)
  "Copy BUFFER's file path, or its name when it has no file."
  (if (buffer-file-name buffer)
      (my-buffer-menu-copy-path buffer window)
    (my-buffer-menu-copy-name buffer window)))

(defun my-buffer-menu--relative-path (buffer)
  "Return BUFFER's file path relative to its project root, or nil."
  (when-let* ((file (buffer-file-name buffer))
              (project (with-current-buffer buffer (project-current))))
    (file-relative-name file (project-root project))))

(defun my-buffer-menu-copy-relative-path (buffer _window)
  "Copy BUFFER's file path relative to its project root."
  (my-buffer-menu--copy (my-buffer-menu--relative-path buffer)))

(defun my-buffer-menu-copy-session-id (buffer _window)
  "Copy the agent-shell session id of BUFFER."
  (my-buffer-menu--copy (agent-shell-session-id :shell-buffer buffer)))

(defun my-buffer-menu-reload-agent-shell (buffer _window)
  "Reload the agent-shell session in BUFFER."
  (with-current-buffer buffer (agent-shell-reload)))

(defun my-buffer-menu-revert (buffer _window)
  "Revert BUFFER to its file, asking first when it has unsaved changes."
  (with-current-buffer buffer
    (when (or (not (buffer-modified-p))
              (yes-or-no-p "Discard unsaved changes? "))
      (revert-buffer :ignore-auto :noconfirm))))

(defun my-buffer-menu-save (buffer _window)
  "Save BUFFER."
  (with-current-buffer buffer (save-buffer)))

(defun my-buffer-menu-rename (buffer _window)
  "Rename BUFFER, asking for the new name."
  (with-current-buffer buffer
    (rename-buffer (read-string "Rename buffer: " (buffer-name)) t)))

(defun my-buffer-menu-kill (buffer _window)
  "Kill BUFFER."
  (kill-buffer buffer))

(defun my-buffer-menu-kill-with-window (buffer window)
  "Kill BUFFER and delete WINDOW, or just kill it when there is no window."
  (if (window-live-p window)
      (with-selected-window window (kill-buffer-and-window))
    (kill-buffer buffer)))

;;; Menu

(defun my-buffer-menu--items (buffer)
  "Return the (LABEL . COMMAND) menu items that apply to BUFFER."
  (let ((file (buffer-file-name buffer)))
    (delq nil
          (list
           '("Copy buffer name" . my-buffer-menu-copy-name)
           (and file '("Copy file path" . my-buffer-menu-copy-path))
           (and (my-buffer-menu--relative-path buffer)
                '("Copy project-relative path"
                  . my-buffer-menu-copy-relative-path))
           (and (eq (buffer-local-value 'major-mode buffer) 'agent-shell-mode)
                '("Copy session id" . my-buffer-menu-copy-session-id))
           (and (eq (buffer-local-value 'major-mode buffer) 'agent-shell-mode)
                '("Reload agent-shell" . my-buffer-menu-reload-agent-shell))
           (and file '("Revert buffer" . my-buffer-menu-revert))
           (and file (buffer-modified-p buffer)
                '("Save buffer" . my-buffer-menu-save))
           '("Rename buffer" . my-buffer-menu-rename)
           '("Kill buffer" . my-buffer-menu-kill)
           '("Kill buffer and window" . my-buffer-menu-kill-with-window)))))

;;; Mouse

(defun my-buffer-menu--event-window (event)
  "Return the window EVENT happened in, or nil."
  (let ((window (posn-window (event-start event))))
    (and (window-live-p window) window)))

(defun my-buffer-menu--event-buffer (event)
  "Return the buffer of the window EVENT happened in."
  (if-let* ((window (my-buffer-menu--event-window event)))
      (window-buffer window)
    (current-buffer)))

(defun my-buffer-menu-mouse-copy (event)
  "Copy the file path, or the name, of the buffer whose modeline EVENT hit."
  (interactive "e")
  (my-buffer-menu-copy-primary (my-buffer-menu--event-buffer event)
                               (my-buffer-menu--event-window event)))

(defun my-buffer-menu-mouse-menu (event)
  "Pop up the buffer actions menu for the modeline EVENT hit."
  (interactive "e")
  (let* ((buffer (my-buffer-menu--event-buffer event))
         (choice (x-popup-menu
                  event
                  (list "Buffer" (cons "" (my-buffer-menu--items buffer))))))
    (when choice
      (funcall choice buffer (my-buffer-menu--event-window event)))))

;;; Tooltip
;; doom-modeline hard-codes the old click descriptions in the buffer name's
;; `help-echo' tooltip, so the text is rewritten after the segment is built.

(defconst my-buffer-menu--old-help
  "mouse-1: Previous buffer\nmouse-3: Next buffer"
  "The click description doom-modeline puts in the buffer name tooltip.")

(defconst my-buffer-menu--new-help
  "mouse-1: Copy file path\nmouse-3: Buffer actions"
  "The click description that matches the bindings below.")

(defun my-buffer-menu--fix-help-echo (string)
  "Return a copy of STRING whose string `help-echo' values describe the new clicks."
  (let ((copy (copy-sequence string))
        (pos 0))
    (while (< pos (length copy))
      (let ((end (or (next-single-property-change pos 'help-echo copy)
                     (length copy)))
            (help (get-text-property pos 'help-echo copy)))
        (when (and (stringp help)
                   (string-search my-buffer-menu--old-help help))
          (put-text-property pos end 'help-echo
                             (string-replace my-buffer-menu--old-help
                                             my-buffer-menu--new-help help)
                             copy))
        (setq pos end)))
    copy))

(defun my-buffer-menu--fix-cached-name (&rest _)
  "Rewrite the tooltip of doom-modeline's cached buffer name in this buffer."
  (when (stringp (bound-and-true-p doom-modeline--buffer-file-name))
    (setq doom-modeline--buffer-file-name
          (my-buffer-menu--fix-help-echo doom-modeline--buffer-file-name))))

(with-eval-after-load 'doom-modeline
  (advice-add 'doom-modeline-update-buffer-file-name
              :after #'my-buffer-menu--fix-cached-name))

(define-key mode-line-buffer-identification-keymap [mode-line mouse-1]
            #'my-buffer-menu-mouse-copy)
(define-key mode-line-buffer-identification-keymap [mode-line mouse-3]
            #'my-buffer-menu-mouse-menu)

(provide 'init-buffer-menu)
;;; init-buffer-menu.el ends here
