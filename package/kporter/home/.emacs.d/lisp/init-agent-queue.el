;;; init-agent-queue.el --- Show queued agent-shell prompts above the prompt -*- lexical-binding: t; -*-
;;; Commentary:
;; Draws an agent-shell session's queued prompts as a stack between the last
;; output and the live prompt, and lets you steer or remove the selected one.
;; The stack is the `before-string' of an overlay on the live prompt, so it is
;; never buffer text and never reaches the transcript or the agent.
;;
;; Relies on agent-shell internals: `:pending-prompts' in `agent-shell--state',
;; `comint-last-prompt', and the queue functions advised in
;; `my-agent-queue-mode'.  Design: ~/.emacs.d/docs/agent-queue-stack-design.md.
;;; Code:

(require 'map)
(require 'seq)
(require 'comint)
(require 'agent-shell-prompt nil t)

(declare-function agent-shell-busy-submit-steer "agent-shell-prompt-queue")
(declare-function agent-shell-steering-supported-p "agent-shell")
(declare-function agent-shell--shell-buffer "agent-shell")
(defvar agent-shell--state)
(defvar agent-shell-mode-map)

(defface my-agent-queue-selected
  '((t :inherit highlight))
  "Face of the selected line in the queued prompt stack."
  :group 'agent-shell)

(defvar-local my-agent-queue--selected 0
  "Zero-based index of the selected queued prompt in this shell buffer.")

(defvar-local my-agent-queue--overlay nil
  "Overlay on the live prompt whose `before-string' is the stack.")

(defvar my-agent-queue-line-map
  (let ((map (make-sparse-keymap)))
    ;; The down event is bound so that the default `mouse-drag-region' does not
    ;; take the press and start a region; the click and drag events that follow
    ;; are what the commands below handle.
    (define-key map [down-mouse-1] #'ignore)
    (define-key map [mouse-1] #'my-agent-queue-mouse-select)
    (define-key map [drag-mouse-1] #'my-agent-queue-mouse-drag)
    (define-key map [down-mouse-3] #'my-agent-queue-mouse-menu)
    (define-key map [mouse-3] #'ignore)
    map)
  "Keymap on the stack's prompt lines.
Text properties, not the buffer's map, carry it because the stack is overlay
text that point cannot enter.")

(defcustom my-agent-queue-max-lines 5
  "Most lines the stack shows for one queued prompt.
Longer prompts end with a line counting the lines left out."
  :type 'natnum
  :group 'agent-shell)

(defun my-agent-queue--format (prompts selected width)
  "Return the stack string for PROMPTS, or nil when PROMPTS is empty.
SELECTED is the zero-based index drawn with `my-agent-queue-selected'.  Each
prompt shows its non-blank lines, at most `my-agent-queue-max-lines' of them,
each cut to WIDTH columns.  Every line of a prompt carries its index, so a
click or drag on any of them acts on that prompt."
  (when prompts
    (let ((rule (propertize (concat (make-string (max 1 width) ?\u2500) "\n")
                            'face 'shadow)))
      (concat
       rule
       (mapconcat
        (lambda (item)
          (let* ((idx (car item))
                 (text-lines (or (seq-remove #'string-blank-p
                                             (split-string
                                              (substring-no-properties (cdr item))
                                              "\n"))
                                 (list "")))
                 (cap (max 1 my-agent-queue-max-lines))
                 (hidden (- (length text-lines) cap))
                 (prefix (format " %d  " (1+ idx)))
                 (indent (make-string (length prefix) ?\s))
                 (lines (append
                         (seq-map-indexed
                          (lambda (text i) (concat (if (= i 0) prefix indent) text))
                          (seq-take text-lines cap))
                         (when (> hidden 0)
                           (list (format "%s... (+%d more line%s)"
                                         indent hidden (if (= hidden 1) "" "s")))))))
            (mapconcat
             (lambda (line)
               (concat (propertize (truncate-string-to-width line width nil nil t)
                                   'my-agent-queue-index idx
                                   'keymap my-agent-queue-line-map
                                   'mouse-face 'highlight
                                   'help-echo "drag: reorder, right-click: menu"
                                   'face (if (= idx selected)
                                             'my-agent-queue-selected
                                           'default))
                       "\n"))
             lines "")))
        (seq-map-indexed (lambda (prompt idx) (cons idx prompt)) prompts)
        "")
       rule))))

(defun my-agent-queue--delete-overlay ()
  "Remove this buffer's stack overlay, if any."
  (when (overlayp my-agent-queue--overlay)
    (delete-overlay my-agent-queue--overlay))
  (setq my-agent-queue--overlay nil))

(defun my-agent-queue-refresh ()
  "Redraw the queued prompt stack in the current shell buffer.
Clamps the selection into the queue.  The overlay is made with `front-advance'
so output inserted at the prompt's start lands before the overlay, which keeps
the stack attached to the prompt instead of sliding above new output."
  (let ((prompts (map-elt agent-shell--state :pending-prompts))
        (prompt comint-last-prompt))
    ;; A prompt that agent output follows is a submitted one, not the live one.
    (if (or (null prompts)
            (null prompt)
            (not (marker-position (car prompt)))
            (not (marker-position (cdr prompt)))
            (and (fboundp 'agent-shell--live-input-prompt-p)
                 (not (agent-shell--live-input-prompt-p prompt))))
        (my-agent-queue--delete-overlay)
      ;; A queue that was empty starts over at its first prompt.
      (unless (and (overlayp my-agent-queue--overlay)
                   (overlay-buffer my-agent-queue--overlay))
        (setq my-agent-queue--selected 0))
      (setq my-agent-queue--selected
            (max 0 (min my-agent-queue--selected (1- (length prompts)))))
      (let ((start (marker-position (car prompt)))
            (end (marker-position (cdr prompt)))
            (width (if-let* ((win (get-buffer-window (current-buffer) t)))
                       ;; `window-body-width' counts the line-number column,
                       ;; which the text cannot use.  The last column is
                       ;; reserved on a terminal, so a rule that fills it
                       ;; wraps.
                       (1- (window-max-chars-per-line win))
                     79)))
        (unless (overlayp my-agent-queue--overlay)
          (setq my-agent-queue--overlay (make-overlay start end nil t nil))
          ;; A prompt that is deleted or erased collapses to nothing, and a
          ;; collapsed overlay would keep drawing its stack at the buffer end.
          (overlay-put my-agent-queue--overlay 'evaporate t))
        (move-overlay my-agent-queue--overlay start end (current-buffer))
        (overlay-put my-agent-queue--overlay 'before-string
                     (my-agent-queue--format
                      prompts my-agent-queue--selected width))))))

;;; Selection

(defun my-agent-queue--require-queue ()
  "Return the pending prompts, or signal a `user-error' when there are none."
  (or (map-elt agent-shell--state :pending-prompts)
      (user-error "No queued prompts")))

(defun my-agent-queue--move-selection (step)
  "Move the selection by STEP, wrapping around the queue, and redraw."
  (let ((count (length (my-agent-queue--require-queue))))
    (setq my-agent-queue--selected (mod (+ my-agent-queue--selected step) count))
    (my-agent-queue-refresh)))

(defun my-agent-queue-select-next ()
  "Select the next queued prompt in the stack."
  (interactive)
  (my-agent-queue--move-selection 1))

(defun my-agent-queue-select-previous ()
  "Select the previous queued prompt in the stack."
  (interactive)
  (my-agent-queue--move-selection -1))

;;; Redraw hooks

(defconst my-agent-queue--advised
  '(agent-shell--prompt-queue-enqueue
    agent-shell--prompt-queue-process-next
    agent-shell-prompt-queue-remove
    ;; Changes :pending-prompts directly, so it needs its own redraw.
    agent-shell-busy-submit-reroute-queue-to-steer
    ;; Prints the live prompt when a prompt is submitted, including one
    ;; submitted while the queue is not empty and no turn is running.
    agent-shell--print-prompt)
  "Functions after which the stack is redrawn.")

(defun my-agent-queue--safe-refresh (buffer)
  "Redraw the stack in BUFFER, reporting an error instead of signaling it.
Redrawing runs inside advice on the queue functions, and a drawing error
there must not stop a prompt from being queued or sent."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (condition-case err
          (my-agent-queue-refresh)
        (error (message "Queue stack: %s" (error-message-string err)))))))

(defun my-agent-queue--after-queue-change (&rest _)
  "Redraw the stack of the shell whose queue or prompt just changed."
  (let ((buffer (if (derived-mode-p 'agent-shell-mode)
                    (current-buffer)
                  (ignore-errors (agent-shell--shell-buffer :no-create t)))))
    (when (buffer-live-p buffer)
      (my-agent-queue--safe-refresh buffer))))

(defun my-agent-queue--on-window-size-change (frame)
  "Redraw the stack in each shell shown in FRAME that has one.
The stack is cut to the window width when it is drawn, so a resize or a
buffer swap leaves it too wide or too narrow until it is drawn again."
  (dolist (window (window-list frame 'never))
    (let ((buffer (window-buffer window)))
      (when (and (buffer-local-boundp 'my-agent-queue--overlay buffer)
                 (overlayp (buffer-local-value 'my-agent-queue--overlay buffer)))
        (my-agent-queue--safe-refresh buffer)))))

(define-minor-mode my-agent-queue-mode
  "Show queued agent-shell prompts as a stack above the prompt."
  :global t
  :group (quote agent-shell)
  (if my-agent-queue-mode
      (add-hook 'window-size-change-functions #'my-agent-queue--on-window-size-change)
    (remove-hook 'window-size-change-functions #'my-agent-queue--on-window-size-change))
  (dolist (fn my-agent-queue--advised)
    (if my-agent-queue-mode
        (advice-add fn :after #'my-agent-queue--after-queue-change)
      (advice-remove fn #'my-agent-queue--after-queue-change))))

;;; Steer and remove

(defun my-agent-queue--take-selected ()
  "Remove the selected prompt from the queue and return (INDEX . PROMPT)."
  (let* ((prompts (my-agent-queue--require-queue))
         (idx (min my-agent-queue--selected (1- (length prompts)))))
    (map-put! agent-shell--state :pending-prompts
              (append (seq-take prompts idx) (seq-drop prompts (1+ idx))))
    (cons idx (nth idx prompts))))

(defun my-agent-queue-steer ()
  "Steer the selected queued prompt into the running turn.
The prompt leaves the queue and goes straight to the agent.  When sending it
signals, the prompt returns to its old place in the queue."
  (interactive)
  (my-agent-queue--require-queue)
  (unless (agent-shell-steering-supported-p)
    (user-error "This agent does not support steering"))
  (unless (shell-maker-busy)
    (user-error "No running turn to steer into"))
  (let* ((taken (my-agent-queue--take-selected))
         (sent nil))
    (unwind-protect
        (progn
          (agent-shell-busy-submit-steer (cdr taken))
          (setq sent t))
      (unless sent
        (let ((current (map-elt agent-shell--state :pending-prompts)))
          (map-put! agent-shell--state :pending-prompts
                    (append (seq-take current (car taken))
                            (list (cdr taken))
                            (seq-drop current (car taken))))))
      (my-agent-queue-refresh))))

(defun my-agent-queue-remove ()
  "Remove the selected queued prompt without sending it."
  (interactive)
  (my-agent-queue--take-selected)
  (my-agent-queue-refresh))

;;; Copy

(defun my-agent-queue-copy ()
  "Copy the whole text of the selected queued prompt to the kill ring."
  (interactive)
  (let* ((prompts (my-agent-queue--require-queue))
         (text (nth (min my-agent-queue--selected (1- (length prompts)))
                    prompts)))
    (kill-new (substring-no-properties text))
    (message "Copied queued prompt")))

;;; Edit

(defvar-local my-agent-queue--edit-shell nil
  "Shell buffer whose queued prompt this edit buffer changes.")

(defvar-local my-agent-queue--edit-original nil
  "The queued prompt string being edited.
Saving finds it with `eq', not by index, because the queue can be reordered,
shortened, or sent while the edit is open.")

(defvar my-agent-queue-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'my-agent-queue-edit-finish)
    (define-key map (kbd "C-c C-k") #'my-agent-queue-edit-cancel)
    map)
  "Keymap for `my-agent-queue-edit-mode'.")

(define-derived-mode my-agent-queue-edit-mode text-mode "Queued-Prompt"
  "Edit a queued agent-shell prompt.
\\<my-agent-queue-edit-mode-map>\\[my-agent-queue-edit-finish] saves it back to the queue, \
\\[my-agent-queue-edit-cancel] discards the edit.")

(defun my-agent-queue-edit ()
  "Edit the whole text of the selected queued prompt in its own buffer.
Return the edit buffer."
  (interactive)
  (let* ((prompts (my-agent-queue--require-queue))
         (idx (min my-agent-queue--selected (1- (length prompts))))
         (original (nth idx prompts))
         (shell (current-buffer))
         (edit (generate-new-buffer
                (format "*Queued prompt %d: %s*" (1+ idx) (buffer-name shell)))))
    (with-current-buffer edit
      (insert (substring-no-properties original))
      (goto-char (point-min))
      (my-agent-queue-edit-mode)
      (setq my-agent-queue--edit-shell shell
            my-agent-queue--edit-original original)
      (setq header-line-format
            (substitute-command-keys
             "\\<my-agent-queue-edit-mode-map>Queued prompt: \
\\[my-agent-queue-edit-finish] save, \\[my-agent-queue-edit-cancel] cancel")))
    (pop-to-buffer edit '(display-buffer-below-selected (window-height . fit-window-to-buffer)))
    edit))

(defun my-agent-queue-edit-finish ()
  "Save the edit back in place of the original queued prompt.
Blank text removes the prompt.  When the original already left the queue
\(sent or steered), the edited text joins the back of the queue."
  (interactive)
  (let ((shell my-agent-queue--edit-shell)
        (original my-agent-queue--edit-original)
        (text (buffer-substring-no-properties (point-min) (point-max))))
    (unless (buffer-live-p shell)
      (user-error "The shell is gone; the text stays here"))
    (with-current-buffer shell
      (let* ((prompts (map-elt agent-shell--state :pending-prompts))
             (idx (seq-position prompts original #'eq))
             (blank (string-empty-p (string-trim text))))
        (map-put! agent-shell--state :pending-prompts
                  (cond
                   ((and idx blank)
                    (append (seq-take prompts idx) (seq-drop prompts (1+ idx))))
                   (idx
                    (append (seq-take prompts idx) (list text)
                            (seq-drop prompts (1+ idx))))
                   (blank prompts)
                   (t
                    (message "That prompt was already sent; queued the edit at the back")
                    (append prompts (list text)))))
        (my-agent-queue--safe-refresh shell)))
    (quit-window t)))

(defun my-agent-queue-edit-cancel ()
  "Discard the edit and leave the queue as it is."
  (interactive)
  (quit-window t))

;;; Reordering

(defun my-agent-queue--move (from to)
  "Move the queued prompt at index FROM to index TO and select it there."
  (let* ((prompts (my-agent-queue--require-queue))
         (item (nth from prompts))
         (rest (append (seq-take prompts from) (seq-drop prompts (1+ from)))))
    (map-put! agent-shell--state :pending-prompts
              (append (seq-take rest to) (list item) (seq-drop rest to)))
    (setq my-agent-queue--selected to)
    (my-agent-queue-refresh)))

(defun my-agent-queue-move-up ()
  "Move the selected queued prompt one place toward the front of the queue."
  (interactive)
  (my-agent-queue--require-queue)
  (when (<= my-agent-queue--selected 0)
    (user-error "Already first in the queue"))
  (my-agent-queue--move my-agent-queue--selected (1- my-agent-queue--selected)))

(defun my-agent-queue-move-down ()
  "Move the selected queued prompt one place toward the back of the queue."
  (interactive)
  (let ((count (length (my-agent-queue--require-queue))))
    (when (>= my-agent-queue--selected (1- count))
      (user-error "Already last in the queue"))
    (my-agent-queue--move my-agent-queue--selected
                          (1+ my-agent-queue--selected))))

;;; Mouse

(defun my-agent-queue--posn-index (posn)
  "Return the queue index of the stack line under POSN, or nil."
  (let ((object (posn-string posn)))
    (when (stringp (car object))
      (get-text-property (cdr object) 'my-agent-queue-index (car object)))))

(defun my-agent-queue--event-buffer (event)
  "Return the buffer EVENT happened in."
  (let ((window (posn-window (event-start event))))
    (if (window-live-p window) (window-buffer window) (current-buffer))))

(defun my-agent-queue-mouse-select (event)
  "Select the stack line clicked by EVENT."
  (interactive "e")
  (with-current-buffer (my-agent-queue--event-buffer event)
    (when-let* ((idx (my-agent-queue--posn-index (event-start event))))
      (setq my-agent-queue--selected idx)
      (my-agent-queue-refresh))))

(defun my-agent-queue-mouse-drag (event)
  "Move the stack line where drag EVENT started to the line where it ended.
A drag that starts or ends off the stack changes nothing."
  (interactive "e")
  (with-current-buffer (my-agent-queue--event-buffer event)
    (let ((from (my-agent-queue--posn-index (event-start event)))
          (to (my-agent-queue--posn-index (event-end event))))
      (when (and from to)
        (if (= from to)
            (my-agent-queue-mouse-select event)
          (my-agent-queue--move from to))))))

(defun my-agent-queue-mouse-menu (event)
  "Pop up a menu of actions for the stack line clicked by EVENT."
  (interactive "e")
  (with-current-buffer (my-agent-queue--event-buffer event)
    (when-let* ((idx (my-agent-queue--posn-index (event-start event))))
      (setq my-agent-queue--selected idx)
      (my-agent-queue-refresh)
      (let ((choice (x-popup-menu
                     event
                     (list "Queued prompt"
                           (list ""
                                 '("Copy" . my-agent-queue-copy)
                                 '("Edit" . my-agent-queue-edit)
                                 '("Steer" . my-agent-queue-steer)
                                 '("Delete" . my-agent-queue-remove)
                                 '("Move up" . my-agent-queue-move-up)
                                 '("Move down" . my-agent-queue-move-down))))))
        (when choice
          (call-interactively choice))))))

;;; Keys

(with-eval-after-load 'agent-shell
  (define-key agent-shell-mode-map (kbd "M-<up>") #'my-agent-queue-select-previous)
  (define-key agent-shell-mode-map (kbd "M-<down>") #'my-agent-queue-select-next)
  (define-key agent-shell-mode-map (kbd "M-S") #'my-agent-queue-steer)
  (define-key agent-shell-mode-map (kbd "M-K") #'my-agent-queue-remove)
  (define-key agent-shell-mode-map (kbd "M-E") #'my-agent-queue-edit))

(provide 'init-agent-queue)
;;; init-agent-queue.el ends here
