;;; Package --- Summary -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

;; HiDPI fringe bitmap scaling — must run before any package loads that calls
;; define-fringe-bitmap (diff-hl, flycheck, git-gutter, …).
;; Adapted from github.com/blahgeek/emacs-fringe-scale.
(defcustom my/fringe-scale-width 16
  "Target width for all fringe bitmaps."
  :type 'integer :group 'display)

(defun my/fringe-scale--width (bits-row orig-w new-w)
  (let ((res 0) (i 0))
    (while (< i new-w)
      (let* ((j (floor (* orig-w (/ (float i) new-w))))
             (bit (logand 1 (lsh bits-row (- j)))))
        (setq res (logior res (lsh bit i))))
      (setq i (1+ i)))
    res))

(defun my/fringe-scale--height (vec orig-h new-h)
  (let ((res (make-vector new-h nil)) (i 0))
    (while (< i new-h)
      (aset res i (elt vec (floor (* orig-h (/ (float i) new-h)))))
      (setq i (1+ i)))
    res))

(defun my/fringe-scale--advice (orig-func &rest args)
  (let* ((bitmap (nth 0 args))
         (bits   (nth 1 args))
         (height (or (nth 2 args) (length bits)))
         (width  (or (nth 3 args) 8))
         (align  (or (nth 4 args) 'center)))
    (when (< width my/fringe-scale-width)
      (let* ((nw my/fringe-scale-width)
             (nh (floor (* height (/ (float nw) width))))
             (scaled (my/fringe-scale--height
                      (mapcar (lambda (r) (my/fringe-scale--width r width nw)) bits)
                      height nh)))
        (setq bits scaled height nh width nw)))
    (funcall orig-func bitmap bits height width align)))

(advice-add 'define-fringe-bitmap :around #'my/fringe-scale--advice)

(use-package better-jumper
  ;; Better-jumper is configurable jump list implementation for Emacs that can be used
  ;; to easily jump back to previous locations. That provides optional integration with
  ;; evil.
  :ensure t
  :init
  (better-jumper-mode 1)
  :custom
  ;; Each window keeps its own history; a new split starts empty rather
  ;; than copying its parent's.
  (better-jumper-context 'window)
  (better-jumper-new-window-behavior 'empty)
  ;;(better-jumper-max-length 100)
  (better-jumper-add-jump-behavior 'replace)
  :preface
  (defun my-jump-advice (oldfun &rest args)
    (let ((old-buf (current-buffer))
          (old-pos (point)))
      (apply oldfun args)
      ;; A buffer change is recorded by the switch-to-buffer advice; recording
      ;; OLD-POS here would pin it to the new buffer.
      (when (and (eq (current-buffer) old-buf)
                 (> (abs (- (line-number-at-pos old-pos)
                            (line-number-at-pos (point))))
                    1))
        (better-jumper-set-jump old-pos))))
  (defun my-record-jump-before-buffer-switch (buffer-or-name &rest _)
    "Record current position in better-jumper before switching to a different buffer."
    (let ((target (ignore-errors (get-buffer buffer-or-name))))
      (when (and target (not (eq target (current-buffer))))
        (better-jumper-set-jump))))
  :config
  ;; Non-file buffers are only jump targets if their name matches this
  ;; (default: *scratch* and *new*).  Add agent-shell ("Claude Agent @ dir").
  (setq better-jumper--buffer-targets
        "\\*\\(new\\|scratch\\)\\*\\|\\` *[^ ]+ Agent @ ")
  ;; jump scenarios
  ;; use M-x view-lossage
  (advice-add 'vertico-exit :around #'my-jump-advice)         ; may handle jumps from M-x commands
  (advice-add 'exit-minibuffer :around #'my-jump-advice)      ; handles goto-line
  (advice-add 'mouse-set-point :around #'my-jump-advice)
  (advice-add 'xref-find-def :around #'my-jump-advice)        ; FIXME - working?
  (advice-add 'xref-find-references :around #'my-jump-advice) ; FIXME - working?
  (advice-add 'switch-to-buffer :before #'my-record-jump-before-buffer-switch)
  (advice-add 'pop-to-buffer :before #'my-record-jump-before-buffer-switch)
  :bind
  ("M-<left>" . better-jumper-jump-backward)
  ("M-<right>" . better-jumper-jump-forward)
  )

(use-package consult
  ;; Consult implements a set of `consult-<thing>' commands, which aim to
  ;; improve the way you use Emacs.  The commands are founded on
  ;; `completing-read', which selects from a list of candidate strings.
  ;; Consult provides an enhanced buffer switcher `consult-buffer' and
  ;; search and navigation commands like `consult-imenu' and
  ;; `consult-line'.  Searching through multiple files is supported by the
  ;; asynchronous `consult-grep' command.  Many Consult commands support
  ;; previewing candidates.  If a candidate is selected in the completion
  ;; view, the buffer shows the candidate immediately.
  :ensure t
  ;; Replace bindings. Lazily loaded due by `use-package'.
  :bind
  (;; C-c bindings in `mode-specific-map'
    ("C-c M-x" . consult-mode-command)
    ("C-c h" . consult-history)
    ("C-c k" . consult-kmacro)
    ("C-c m" . consult-man)
    ("C-c i" . consult-info)
    ([remap Info-search] . consult-info)
    ;; C-x bindings in `ctl-x-map'
    ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
    ;; ("C-x b" . consult-buffer)             ;; left at Emacs default switch-to-buffer
    ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
    ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
    ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
    ;; Custom M-# bindings for fast register access
    ("M-#" . consult-register-load)
    ("M-'" . consult-register-store)          ;; orig. abbrev-prefix-mark (unrelated)
    ("C-M-#" . consult-register)
    ;; Other custom bindings
    ("M-y" . consult-yank-pop)                ;; orig. yank-pop
    ;; M-g bindings in `goto-map'
    ("M-g e" . consult-compile-error)
    ("M-g f" . consult-flymake)               ;; Alternative: consult-flycheck
    ("M-g g" . consult-goto-line)             ;; orig. goto-line
    ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
    ("C-x g" . consult-goto-line)             ;; goto-line - eclipse emacs
    ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
    ("M-g m" . consult-mark)
    ("M-g k" . consult-global-mark)
    ("M-g i" . consult-imenu)
    ("M-g I" . consult-imenu-multi)
    ;; M-s bindings in `search-map'
    ("M-s d" . consult-find)
    ("M-s D" . consult-locate)
    ("M-s g" . consult-grep)
    ("M-s G" . consult-git-grep)
    ("M-s r" . consult-ripgrep)
    ("M-s l" . consult-line)
    ("M-s L" . consult-line-multi)
    ("M-s k" . consult-keep-lines)
    ("M-s u" . consult-focus-lines)
    ;; Isearch integration
    ("M-s e" . consult-isearch-history)
    :map isearch-mode-map
    ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
    ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
    ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
    ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
    ;; Minibuffer history
    :map minibuffer-local-map
    ("M-s" . consult-history)                 ;; orig. next-matching-history-element
    ("M-r" . consult-history))                ;; orig. previous-matching-history-element

  ;; Enable automatic preview at point in the *Completions* buffer. This is
  ;; relevant when you use the default completion UI.
  :hook (completion-list-mode . consult-preview-at-point-mode)
  :custom
  ;; Optionally configure the register formatting. This improves the register
  ;; preview for `consult-register', `consult-register-load',
  ;; `consult-register-store' and the Emacs built-ins.
  (register-preview-delay 0.5)
  (register-preview-function #'consult-register-format)
  ;; Use Consult to select xref locations with preview
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref)
  ;; The narrowing key.
  (consult-narrow-key "<") ;; "C-+"
  :init
  ;; Optionally tweak the register preview window.
  ;; This adds thin lines, sorting and hides the mode line of the window.
  (advice-add #'register-preview :override #'consult-register-window)
  :config

  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  ;; (setq consult-preview-key "M-.")
  ;; (setq consult-preview-key '("S-<down>" "S-<up>"))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
    consult-buffer :sort nil
    consult-theme :preview-key '(:debounce 0.2 any)
    consult-ripgrep consult-git-grep consult-grep
    consult-bookmark consult-recent-file consult-xref
    consult-source-bookmark consult-source-file-register
    consult-source-recent-file consult-source-project-recent-file
    ;; :preview-key "M-."
    :preview-key '(:debounce 0.4 any))
  )

(use-package consult-dir
  ;; Consult-dir implements commands to easily switch between "active"
  ;; directories. The directory candidates are collected from user bookmarks,
  ;; projectile project roots (if available), project.el project roots and recentf
  ;; file locations. The `default-directory' variable not changed in the process.
  :ensure t
  :after (consult)
  :bind
  (("C-x C-d" . consult-dir)
    :map vertico-map
    ("C-x C-d" . consult-dir)
    ("C-x C-j" . consult-dir-jump-file)))

(use-package corfu
  ;; Corfu enhances in-buffer completion with a small completion popup.
  ;; The current candidates are shown in a popup below or above the
  ;; point.  The candidates can be selected by moving up and down.
  ;; Corfu is the minimalistic in-buffer completion counterpart of the
  ;; Vertico minibuffer UI.
  :ensure t
  :init
  (global-corfu-mode)
  ;; Optional customizations
  :custom
  (corfu-auto nil)               ; Popup on TAB; `corfu-candidate-overlay' needs this nil
  (corfu-quit-no-match t)        ; Close the popup at once on "No match"; the default
                                 ; `separator' keeps it open once the input has a space
  (corfu-cycle t)                ; Enable cycling for `corfu-next/previous'
  (corfu-preselect 'valid)       ; Preselect the prompt
  ;; (corfu-separator ?\s)          ; Orderless field separator
  ;; (corfu-quit-at-boundary nil)   ; Never quit at completion boundary
  ;; (corfu-quit-no-match nil)      ; Never quit, even if there is no match
  ;; (corfu-preview-current nil)    ; Disable current candidate preview
  ;; (corfu-on-exact-match nil)     ; Configure handling of exact matches
  ;; (corfu-scroll-margin 5)        ; Use scroll margin

  ;; Enable Corfu only for certain modes.
  ;; :hook ((prog-mode . corfu-mode)
  ;;        (shell-mode . corfu-mode)
  ;;        (eshell-mode . corfu-mode))

  ;; Recommended: Enable Corfu globally.
  ;; This is recommended since Dabbrev can be used globally (M-/).
  ;; See also `corfu-exclude-modes'.
  :bind
  (:map corfu-map
    ("TAB" . corfu-next)
    ([tab] . corfu-next)
    ("S-TAB" . corfu-previous)
    ([backtab] . corfu-previous)))

(use-package corfu-candidate-overlay
  ;; Shows the first completion candidate inline as you type.  The mode
  ;; does nothing while `corfu-auto' is non-nil.  TAB opens the popup
  ;; through `tab-always-indent'.
  :ensure t
  :after corfu
  :demand t ; `:bind' would otherwise defer `:config' until the first keypress
  :config
  ;; Corfu now keeps `corfu-auto-prefix' and `corfu-auto-commands' in
  ;; corfu-auto.el and loads it only when `corfu-auto' is t.  This package
  ;; reads both inside `ignore-errors', so without them it silently never
  ;; shows a suggestion.  Loading the file adds no hook while `corfu-auto' is nil.
  (require 'corfu-auto)
  (corfu-candidate-overlay-mode +1)
  :bind
  ("C-<iso-lefttab>" . corfu-candidate-overlay-complete-at-point))

(defun my-overlay-suggestion-at-point-p ()
  "Return non-nil when the inline suggestion is showing at point.
Key lookup runs before the package's pre-command hook blanks the overlay,
so this sees what the user saw when pressing the key."
  (let ((o (bound-and-true-p corfu-candidate-overlay--overlay)))
    (and (overlayp o)
         (eq (overlay-buffer o) (current-buffer))
         (eq (overlay-get o 'window) (selected-window))
         (= (overlay-start o) (point))
         (let ((s (overlay-get o 'after-string))) (and (stringp s) (> (length s) 0)))
         (not (and (frame-live-p corfu--frame) (frame-visible-p corfu--frame))))))

(defvar my-overlay-tab-map
  (let ((map (make-sparse-keymap))
        (accept `(menu-item "" corfu-candidate-overlay-complete-at-point
                            :filter ,(lambda (cmd) (and (my-overlay-suggestion-at-point-p) cmd)))))
    (define-key map (kbd "TAB") accept)
    (define-key map [tab] accept)
    map)
  "TAB accepts the inline suggestion when one shows; otherwise the filter
returns nil and the mode's own TAB runs (org demote, agent-shell next item,
indent).  A minor-mode map outranks those major-mode maps, and corfu's popup
map outranks this one through `minor-mode-overriding-map-alist'.")

(define-minor-mode my-overlay-tab-mode
  "Accept the inline completion suggestion with TAB."
  :global t :keymap my-overlay-tab-map)
(my-overlay-tab-mode 1)

(defvar my-llm-url "http://127.0.0.1:8080/completion"
  "Endpoint of a local llama-server running a base model such as Qwen2.5-0.5B.")

(defvar my-llm-delay 0.12
  "Idle seconds to wait after the last keypress before asking the model.")

(defvar my-llm-words 3
  "Most words one suggestion may contain.  1 completes only the word being typed.")

(defvar my-llm-sync-commands
  '(completion-at-point indent-for-tab-command corfu-candidate-overlay-complete-at-point)
  "Commands that wait for the model.  Every other call is answered from the cache.")

(defvar-local my-llm--cache nil
  "The last answer as (START CTX WORD), reused while the typed prefix still fits WORD.")
(defvar my-llm--timer nil)
(defvar my-llm--proc nil)

(defvar my-llm-preludes
  '((agent-shell-mode . "Below is a message that a software engineer types to an AI coding assistant running in Emacs. The assistant reads and edits code, runs commands, and explains errors. The engineer writes short, direct requests in plain English.\n\n")
    (org-mode . "Below are work notes that a software engineer keeps in Emacs org-mode. They cover the Aerospike database server, Jira tickets, pull requests, code review, and daily planning.\n\n")
    (text-mode . "Below is text written by a software engineer.\n\n"))
  "Alist of (MODE . TEXT).  The first MODE the buffer derives from supplies the
text placed before what you typed.  A base model reads it as the start of a
document, so write it as a description of that document, not as an instruction.")

(defun my-llm-prelude ()
  "Return the prelude for the current buffer, or an empty string."
  (or (cdr (seq-find (lambda (e) (derived-mode-p (car e))) my-llm-preludes)) ""))

(defvar my-llm-history-chars 800
  "Characters of earlier agent-shell messages sent ahead of the one being typed.")

(defun my-llm--history ()
  "Return the engineer's recent agent-shell messages as a prompt block, or nil.
Reads `comint-input-ring' and keeps at most `my-llm-history-chars' characters,
newest messages first, then lists them oldest first."
  (when (and (derived-mode-p 'agent-shell-mode)
             (ring-p comint-input-ring) (> (ring-length comint-input-ring) 0))
    (let ((left my-llm-history-chars) out)
      (catch 'done
        (dolist (m (ring-elements comint-input-ring)) ; newest first
          (let ((s (replace-regexp-in-string
                    "[ \t\n]+" " " (string-trim (substring-no-properties m)))))
            (when (and (not (string-empty-p s)) (> left 0))
              (push (substring s 0 (min (length s) left)) out)
              (setq left (- left (length s)))
              (when (<= left 0) (throw 'done nil))))))
      (when out
        (concat "Earlier messages from the same engineer, oldest first:\n"
                (mapconcat (lambda (s) (concat "- " s)) out "\n")
                "\n\nNext message:\n")))))

(defun my-llm--tail (n)
  "Return GBNF that allows up to N more words, each after a space."
  (if (<= n 0) "" (format "(\" \" [a-zA-Z']+ %s)?" (my-llm--tail (1- n)))))

(defvar my-llm-candidates 4
  "Samples requested per suggestion.  llama-server allows at most its slot count
\(`-np', default 4), so ask for 5 only after starting it with `-np 5'.")

(defun my-llm--body (ctx sep prefix)
  "Return the JSON request for up to `my-llm-words' words, the first starting with PREFIX.
Several samples are drawn and ranked later; one sample is taken greedily."
  (let ((grammar (format "root ::= \"%s%s\" [a-zA-Z']%s %s [^a-zA-Z']"
                         (if (equal sep "\n") "\\n" sep) prefix
                         ;; With nothing typed yet the model must still produce a word.
                         (if (string-empty-p prefix) "+" "*")
                         (my-llm--tail (1- my-llm-words)))))
    (decode-coding-string
     (json-serialize `(:prompt ,ctx :n_predict ,(max 12 (* 8 my-llm-words))
                       :temperature ,(if (> my-llm-candidates 1) 1.0 0)
                       :n_cmpl ,my-llm-candidates :n_probs 1
                       :cache_prompt t :grammar ,grammar))
     'utf-8)))

(defun my-llm--words (response sep prefix)
  "Return the distinct phrases in the parsed RESPONSE, most likely first.
RESPONSE is one result, or a vector of results when several were sampled.
Each phrase is ranked by the sum of its token log probabilities."
  (let (scored)
    (dolist (r (cond ((vectorp response) (append response nil)) (response (list response))))
      (let ((content (alist-get 'content r)))
        (when (and (stringp content) (string-prefix-p (concat sep prefix) content))
          (let ((w (replace-regexp-in-string "[^A-Za-z']\\'" "" (substring content (length sep))))
                (lp (apply #'+ (mapcar (lambda (p) (alist-get 'logprob p 0))
                                       (append (alist-get 'completion_probabilities r) nil)))))
            (unless (assoc w scored) (push (cons w lp) scored))))))
    (mapcar #'car (sort scored (lambda (a b) (> (cdr a) (cdr b)))))))

(defun my-llm--store (buf start ctx words)
  "Remember the ranked WORDS for BUF and return them."
  (when words (with-current-buffer buf (setq my-llm--cache (list start ctx words))))
  words)

(defun my-llm--context (start floor)
  "Return (CTX SEP LENGTH) for a word beginning at START.
CTX is the model prompt, SEP the separator the model must generate, and
LENGTH the number of typed characters before START that CTX contains."
  (let* ((before (buffer-substring-no-properties (max floor (- start 800)) start))
         (text (string-trim-right before))
         (ws (substring before (length text))))
    (list (concat (my-llm-prelude) (my-llm--history) text)
          ;; The model generates the separator itself, so the prompt must not end in it.
          (cond ((string-search "\n" ws) "\n") ((string-empty-p ws) "") (t " "))
          (length text))))

(defun my-llm--floor ()
  "Return the earliest position whose text may be sent to the model.
In comint buffers such as `agent-shell' that is the end of the prompt, so the
transcript above it is left out."
  (or (and (derived-mode-p 'comint-mode) comint-last-prompt
           (marker-position (cdr comint-last-prompt)))
      (point-min)))

(defun my-llm--cached-span (floor &optional empty-ok)
  "Return (START . PHRASES) for the cached phrases that still fit what was typed.
PHRASES keep their ranking.  The typed text since START may already span
several words.  With EMPTY-OK the typed text may be empty, as right after a space."
  (pcase my-llm--cache
    (`(,s ,ctx ,ws)
     (and (if empty-ok (<= s (point)) (< s (point)))
          (>= s floor)
          (let* ((typed (buffer-substring-no-properties s (point)))
                 (fit (and (not (string-search "\n" typed))
                           (seq-filter (lambda (w) (string-prefix-p typed w)) ws))))
            (and fit
                 (equal (car (my-llm--context s floor)) ctx)
                 (cons s fit)))))))

(defun my-llm--fetch-sync (ctx sep prefix)
  "Ask the server and wait.  Used only for explicit completion commands."
  (with-temp-buffer
    (insert (my-llm--body ctx sep prefix))
    (let ((coding-system-for-write 'utf-8-unix)
          (coding-system-for-read 'utf-8-unix))
      (call-process-region (point-min) (point-max) "curl" t t nil
                           "-s" "-m" "1" "--data-binary" "@-" my-llm-url))
    (goto-char (point-min))
    (my-llm--words (ignore-errors (json-parse-buffer :object-type 'alist)) sep prefix)))

(defun my-llm--fetch-async (buf start end ctx sep prefix)
  "Ask the server without blocking, then refresh the overlay when it answers."
  (when (process-live-p my-llm--proc) (delete-process my-llm--proc))
  (when (and (buffer-live-p buf) (eq buf (window-buffer (selected-window)))
             (with-current-buffer buf
               (and (= (point) end)
                    (equal (buffer-substring-no-properties start end) prefix))))
    (let ((proc (make-process
                 :name "my-llm" :noquery t :connection-type 'pipe :coding 'utf-8-unix
                 :buffer (generate-new-buffer " *my-llm*" t)
                 :command (list "curl" "-s" "-m" "2" "--data-binary" "@-" my-llm-url)
                 :sentinel
                 (lambda (p _)
                   (unless (process-live-p p)
                     (unwind-protect
                         (when-let* ((out (process-buffer p))
                                     ((buffer-live-p out))
                                     (words (with-current-buffer out
                                              (goto-char (point-min))
                                              (my-llm--words (ignore-errors
                                                               (json-parse-buffer :object-type 'alist))
                                                             sep prefix)))
                                     ((buffer-live-p buf)))
                           (with-current-buffer buf
                             (my-llm--store buf start ctx words)
                             (when (and (= (point) end) (eq buf (window-buffer (selected-window))))
                               (ignore-errors (my-llm--refresh)))))
                       (when (buffer-live-p (process-buffer p))
                         (kill-buffer (process-buffer p)))))))))
      (setq my-llm--proc proc)
      (process-send-string proc (my-llm--body ctx sep prefix))
      (process-send-eof proc))))

(defun my-llm--schedule (&rest args)
  "Debounce: ask the model once typing has paused for `my-llm-delay'."
  (when my-llm--timer (cancel-timer my-llm--timer))
  (setq my-llm--timer (apply #'run-with-idle-timer my-llm-delay nil #'my-llm--fetch-async args)))

(defun my-llm--request (floor)
  "Return (START . PREFIX) for the text to complete at point, or nil.
A space typed after a word asks for the next word.  Inside a word, the first
word of a line needs `corfu-auto-prefix' letters and later words need one."
  (unless (looking-at-p "[A-Za-z']")
    (let* ((end (point))
           (wstart (save-excursion (skip-chars-backward "A-Za-z'") (point)))
           (prefix (buffer-substring-no-properties wstart end)))
      (cond
       ((string-empty-p prefix)
        (let ((before-space (and (> end (1+ floor)) (char-before (1- end)))))
          (and (eq (char-before) ?\s) before-space
               (or (<= ?a before-space ?z) (<= ?A before-space ?Z))
               (cons end ""))))
       ;; Leave "@file" and "/command" to agent-shell's own completion.
       ((memq (char-before wstart) '(?@ ?/)) nil)
       ((>= (length prefix)
            (if (string-match-p "[A-Za-z]" (buffer-substring-no-properties
                                            (max floor (line-beginning-position)) wstart))
                1
              (if (boundp 'corfu-auto-prefix) corfu-auto-prefix 3)))
        (cons wstart prefix))))))

(defun my-llm-capf ()
  "Complete the word at point with the local llama-server.
A GBNF grammar makes the model's first word start with the typed
letters, so a partial word like \"bre\" yields \"bread\" rather than
the model's own guess at what follows.  While typing, the answer comes
from a cache and the model runs asynchronously after a pause, so
keystrokes never wait for it."
  (let* ((end (point))
         (floor (my-llm--floor))
         (req (my-llm--request floor)))
    (when req
      (let* ((start (car req))
             (prefix (cdr req))
             (c (my-llm--context start floor))
             (ctx (nth 0 c))
             (sep (nth 1 c))
             ;; A word equal to the typed text is a valid answer ("already
             ;; complete"); treating it as a miss would re-ask the model forever.
             (hit (my-llm--cached-span floor t))
             (from (if hit (car hit) start))
             (words (cond (hit (cdr hit))
                          ((< (nth 2 c) 3) nil)
                          ((memq this-command my-llm-sync-commands)
                           (my-llm--store (current-buffer) start ctx
                                          (my-llm--fetch-sync ctx sep prefix)))
                          (t (my-llm--schedule (current-buffer) start end ctx sep prefix)
                             nil)))
             (words (seq-filter (lambda (w) (> (length w) (- end from))) words)))
        (when words
          ;; The completion region reaches back over earlier text on the line.
          ;; `corfu-candidate-overlay' ignores an empty region and one shorter
          ;; than `corfu-auto-prefix', so after a space or one letter it would
          ;; show nothing.  Prepending that text to each candidate keeps it valid.
          (let* ((region-start (max floor (line-beginning-position) (- from 8)))
                 (pre (buffer-substring-no-properties region-start from))
                 (cands (mapcar (lambda (w) (concat pre w)) words)))
            (list region-start end
                  ;; Keep the model's ranking instead of corfu's alphabetical sort.
                  (lambda (str pred action)
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity)
                                   (cycle-sort-function . identity))
                      (complete-with-action action cands str pred)))
                  :exclusive 'no)))))))

(defun my-llm--refresh ()
  "Redraw the inline suggestion after the model's answer arrives."
  (when (fboundp 'corfu-candidate-overlay--show) (corfu-candidate-overlay--show)))

(defvar my-completion-min-chars 2
  "Characters to type before names, files, or commands are offered.")

(defun my-completion--source ()
  "Return capf data for an agent-shell /command or @file, or an org-roam title."
  (cond
   ((derived-mode-p 'agent-shell-mode)
    (or (agent-shell--command-completion-at-point)
        (agent-shell--file-completion-at-point)))
   ((and (memq 'org-roam-complete-everywhere completion-at-point-functions)
         (fboundp 'my-org-roam-complete-everywhere))
    (my-org-roam-complete-everywhere))))

(defun my-completion--list-data ()
  "Return (DATA . MATCHES) when `my-completion--source' matches the typed text.
Matching uses `completion-styles', so with orderless \"Va\" finds
\"Sri Varun Poluri\".  Returns nil otherwise, which leaves the overlay
to the model."
  (when-let* ((data (my-completion--source))
              ((>= (- (nth 1 data) (nth 0 data)) my-completion-min-chars))
              (cands (my-completion--matches data)))
    (cons data cands)))

(defun my-completion--matches (data)
  "Return the candidates of capf DATA that match the typed text."
  (pcase-let* ((`(,beg ,end ,table . ,plist) data)
               (typed (buffer-substring-no-properties beg end))
               (all (completion-all-completions typed table (plist-get plist :predicate)
                                                (length typed))))
    (when (consp all) (setcdr (last all) nil)) ; drop the base-size tail
    all))

(defun my-completion--show-list (data cands fn args)
  "Show the only match in CANDS inline, or open the corfu popup for DATA.
FN and ARGS are the advised overlay function.  A single match that does
not start with the typed text, such as \"Sri Varun Poluri\" for \"Va\",
goes to the popup too, because the overlay can only append text."
  (pcase-let* ((`(,beg ,end ,table . ,plist) data)
               (typed (buffer-substring-no-properties beg end)))
    (if (and (= (length cands) 1) (string-prefix-p typed (car cands)))
        (let ((completion-at-point-functions (list (lambda () data)))
              (completion-styles '(basic))
              (corfu-auto-prefix my-completion-min-chars))
          (apply fn args))
      (corfu-candidate-overlay--hide)
      ;; As `corfu-auto--complete-deferred' does it.
      (let ((completion-extra-properties plist)
            (completion-in-region-mode-predicate
             (lambda () (eql (car-safe (my-completion--source)) beg))))
        (corfu--setup beg end table (plist-get plist :predicate))))))

(defun my-llm--overlay-llm-only (fn &rest args)
  "Around advice: where `my-llm-capf' is active, the inline overlay uses only it.
Agent-shell commands and files and org-roam titles take its place when
they match: one match shows inline, several open the popup."
  (if (memq 'my-llm-capf completion-at-point-functions)
      (if-let* ((hit (my-completion--list-data)))
          (my-completion--show-list (car hit) (cdr hit) fn args)
        (let ((completion-at-point-functions '(my-llm-capf))) (apply fn args)))
    (apply fn args)))

(advice-add 'corfu-candidate-overlay--show :around #'my-llm--overlay-llm-only)

;; In org buffers the model runs after org-roam (depth 0) and before ispell
;; (depth 10).  It always has a guess, so running first would hide roam titles
;; such as people's names from the TAB popup.  While typing, roam titles still
;; come before the model, through `my-llm--overlay-llm-only'.
(dolist (hook '(text-mode-hook agent-shell-mode-hook))
  (add-hook hook
            (lambda () (add-hook 'completion-at-point-functions #'my-llm-capf
                                 (if (derived-mode-p 'org-mode) 5 -90) t))))

(use-package dirvish ; dired replacement
  :ensure t
  :init
  (dirvish-override-dired-mode)
  :config
  ;; Guard against orphaned dirvish buffers crashing the mode-line.
  ;; When a dirvish session is killed but its dired buffers linger,
  ;; (dirvish-curr) returns nil and the mode-line eval errors on every
  ;; redisplay cycle, causing significant UI lag.
  (advice-add 'dirvish-curr :filter-return
              (lambda (dv)
                (or dv
                    (when (derived-mode-p 'dired-mode)
                      (kill-buffer (current-buffer))
                      nil))))
  :custom
  (dirvish-hide-details nil)
  (dirvish-attributes
    '(nerd-icons collapse file-size file-time subtree-state vc-states))
  (dired-listing-switches
    "-l --all --human-readable --group-directories-first --no-group")
  :bind
  (("C-c f" . dirvish-fd)
    :map dirvish-mode-map ; Dirvish inherits `dired-mode-map'
    ("a"   . dirvish-quick-access)
    ("f"   . dirvish-file-info-menu)
    ("y"   . dirvish-yank-menu)
    ("N"   . dirvish-narrow)
    ("^"   . dirvish-history-last)
    ("h"   . dirvish-history-jump) ; remapped `describe-mode'
    ("TAB" . dirvish-subtree-toggle)
    ("M-f" . dirvish-history-go-forward)
    ("M-b" . dirvish-history-go-backward)
    ("M-l" . dirvish-ls-switches-menu)
    ("M-m" . dirvish-mark-menu)
    ("M-t" . dirvish-layout-toggle)
    ("M-s" . dirvish-setup-menu)
    ("M-e" . dirvish-emerge-menu)
    ("M-j" . dirvish-fd-jump)))

(use-package eldoc
  ;; shows argument list of function call you are writing
  :ensure t
  :diminish
  :hook
  (prog-mode       . turn-on-eldoc-mode)
  (cider-repl-mode . turn-on-eldoc-mode))

(defun embark-which-key-indicator ()
  "An embark indicator that displays keymaps using which-key.
The which-key help message will show the type and value of the
current target followed by an ellipsis if there are further
targets."
  (lambda (&optional keymap targets prefix)
    (if (null keymap)
        (which-key--hide-popup-ignore-command)
      (which-key--show-keymap
       (if (eq (plist-get (car targets) :type) 'embark-become)
           "Become"
         (format "Act on %s '%s'%s"
                 (plist-get (car targets) :type)
                 (embark--truncate-target (plist-get (car targets) :target))
                 (if (cdr targets) "\u2026" "")))
       (if prefix
           (pcase (lookup-key keymap prefix 'accept-default)
             ((and (pred keymapp) km) km)
             (_ (key-binding prefix 'accept-default)))
         keymap)
       nil nil t (lambda (binding)
                   (not (string-suffix-p "-map" (cdr binding))))))))

(defun embark-hide-which-key-indicator (fn &rest args)
  "Hide the which-key indicator when using the completing-read prompter."
  (which-key--hide-popup-ignore-command)
  (let ((embark-indicators
         (remq #'embark-which-key-indicator embark-indicators)))
    (apply fn args)))

(use-package embark
  ;; This package provides a sort of right-click contextual menu for
  ;; Emacs, accessed through the `embark-act' command (which you should
  ;; bind to a convenient key), offering you relevant actions to use on
  ;; a target determined by the context:
  :ensure t
  :bind
  (("C-." . embark-act)         ;; pick some comfortable binding
   ("M-." . embark-dwim)
   ("C-h B" . embark-bindings)) ;; alternative for `describe-bindings'
  :custom
  (embark-indicators '(embark-which-key-indicator
                       embark-highlight-indicator
                       embark-isearch-highlight-indicator))
  ;; Optionally replace the key help with a completing-read interface
  (prefix-help-command #'embark-prefix-help-command)
  :init
  ;; Show the Embark target at point via Eldoc.  You may adjust the Eldoc
  ;; strategy, if you want to see the documentation from multiple providers.
  (add-hook 'eldoc-documentation-functions #'embark-eldoc-first-target)
  ;; (setq eldoc-documentation-strategy #'eldoc-documentation-compose-eagerly)
  :config
  (advice-add #'embark-completing-read-prompter
              :around #'embark-hide-which-key-indicator)
  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none))))
  ;; Follow the Hyperbole button at point from any target type.
  (define-key embark-general-map (kbd "M-RET") #'hkey-either)
  ;; Add agent-shell actions for regions
  (define-key embark-region-map (kbd "g") #'agent-shell-send-region)
  (define-key embark-region-map (kbd "G") #'agent-shell-send-region-to)
  ;; Add eglot actions for identifiers
  (define-key embark-identifier-map (kbd "c") #'eglot-show-call-hierarchy)
  (define-key embark-identifier-map (kbd "T") #'eglot-show-type-hierarchy))

(use-package embark-consult
  ;; This package provides integration between Embark and Consult.  The package
  ;; will be loaded automatically by Embark.
  :ensure t ; only need to install it, embark loads it after consult if found
  :after (consult)
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

(use-package golden-ratio
  ;; Enlarge the selected window to the golden ratio; others shrink.
  :ensure t
  :demand t
  :custom
  ;; Emacs's floor for every window, so golden-ratio and balance-windows
  ;; never shrink one below 40 columns or 8 lines.
  (window-min-width 40)
  (window-min-height 8)
  :config
  ;; Resize on winum jumps too, not just C-x o.
  (dolist (n (number-sequence 0 9))
    (add-to-list 'golden-ratio-extra-commands
                 (intern (format "winum-select-window-%d" n))))
  (add-to-list 'golden-ratio-extra-commands 'winum-select-window-0-or-10)
  ;; Leave popper popups and side panels at their own size.
  (add-to-list 'golden-ratio-inhibit-functions
               (lambda () (and (fboundp 'popper-popup-p)
                               (popper-popup-p (current-buffer)))))
  (add-to-list 'golden-ratio-exclude-modes 'treemacs-mode)
  (add-to-list 'golden-ratio-exclude-modes 'ediff-mode)
  ;; Wide screen: golden-ratio alone leaves the unselected windows lopsided
  ;; with 3+ columns (e.g. 127/236/19 at 380 cols) and makes the selected
  ;; window huge.  Cap its width, then share the rest evenly.
  (setq golden-ratio-adjust-factor 1.0)
  (defvar my-golden-ratio-max-width 160
    "Widest the selected window grows, unless an even share is wider.")
  (defun my-golden-ratio-balance-others (&rest _)
    (let ((w (selected-window)))
      (unless (or (window-minibuffer-p w) (one-window-p)
                  (window-parameter w 'window-side))
        ;; Measure the column holding W, even when W is stacked inside it.
        (let* ((col (let ((x w))
                      (while (and x (not (window-combined-p x t)))
                        (setq x (window-parent x)))
                      x))
               (n (if col (window-combinations (window-parent col) t) 1))
               (cap (max my-golden-ratio-max-width
                         (/ (frame-width) n)))
               (extra (- (window-total-width w) cap)))
          (when (and (> extra 0) (window-resizable-p w (- extra) t))
            (window-resize w (- extra) t)))
        (window-preserve-size w t t)
        (window-preserve-size w nil t)
        (unwind-protect (balance-windows)
          (window-preserve-size w t nil)
          (window-preserve-size w nil nil)))))
  (advice-add 'golden-ratio :after #'my-golden-ratio-balance-others)
  (golden-ratio-mode 1))

(use-package helpful
  ;; Helpful is a replacement for *help* buffers that provides much more
  ;; contextual information.
  :ensure t
  :commands (helpful-callable helpful-variable helpful-key)
  :bind
  ("C-h f" . helpful-callable)
  ("C-h v" . helpful-variable)
  ("C-h k" . helpful-key))

(use-package imenu-anywhere
  ;; `imenu-anywhere` provides navigation for imenu tags across all buffers that
  ;; satisfy grouping criteria. Available criteria include - all buffers with the
  ;; same major mode, same project buffers and user defined list of friendly mode
  ;; buffers.
  :ensure t
  :defer t
  :bind ("C-c C-SPC" . imenu-anywhere))

(use-package indent-bars
  ;; indent-bars highlights indentation with vertical bar characters.
  :ensure t
  :custom
  (indent-bars-prefer-character t)
  (indent-bars-treesit-support t)
  (indent-bars-color '(highlight :face-bg t :blend 0.2))
  (indent-bars-color-by-depth '(:regexp "outline-\\([0-9]+\\)" :blend 1))
  (indent-bars-highlight-current-depth '(:blend 0.5))
  (indent-bars-display-on-blank-lines t)
  :hook
  (prog-mode . indent-bars-mode))

(use-package marginalia
  ;; Enrich existing commands with completion annotations
  :ensure t
  :defer t
  :init
  (marginalia-mode))

(use-package num3-mode
  :ensure t
  :init
  (global-num3-mode))

(use-package orderless
  ;; This package provides an `orderless' completion style that divides
  ;; the pattern into components (space-separated by default), and
  ;; matches candidates that match all of the components in any order.
  :ensure t
  :custom
  ;; Configure a custom style dispatcher (see the Consult wiki)
  ;; (orderless-style-dispatchers '(+orderless-consult-dispatch orderless-affix-dispatch)
  ;;       orderless-component-separator #'orderless-escapable-split-on-space)
  (completion-styles '(orderless basic partial-completion emacs22))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion)))))

(use-package popper
  ;; Transient buffers (help, compilation, messages...) open in one bottom
  ;; window instead of taking over a main window.  C-` toggles, M-` cycles,
  ;; C-M-` turns the current buffer into (or out of) a popup.
  :ensure t
  :demand t
  :bind (("C-`"   . popper-toggle)
         ("M-`"   . popper-cycle)
         ("C-M-`" . popper-toggle-type))
  :custom
  (popper-reference-buffers
   '("\\*Messages\\*"
     "\\*Warnings\\*"
     "\\*Backtrace\\*"
     "\\*Async Shell Command\\*"
     "Output\\*$"
     "\\*eldoc"
     "\\*xref\\*"
     "\\*Flymake diagnostics"
     "\\*Embark Collect"
     "\\*vc-"
     "^magit-process:"
     help-mode
     helpful-mode
     compilation-mode
     grep-mode
     occur-mode))
  (popper-window-height 0.33)
  :config
  (popper-mode 1)
  (popper-echo-mode 1))

(use-package project
  :custom
  (project-switch-commands
   '((consult-ripgrep "Grep" ?g)
     (project-find-file "Find file" ?f)
     (project-switch-to-buffer "Buffer" ?b)
     (project-dired "Dired" ?d)
     (magit-project-status "Magit" ?m)))
  :bind-keymap
  ("C-x p" . project-prefix-map)
  :bind
  (:map project-prefix-map
   ("g" . consult-ripgrep)
   ;; Bound here, not in the consult block: `:bind-keymap' above turns "C-x p"
   ;; into an autoload stub, so a "C-x p b" binding fails on a reload.
   ("b" . consult-project-buffer)))

(use-package rainbow-delimiters
  ;; Rainbow-delimiters is a "rainbow parentheses"-like mode which highlights
  ;; parentheses, brackets, and braces according to their depth.
  :ensure t
  :config
  (custom-set-faces
    '(rainbow-delimiters-unmatched-face
       ((t (:background "red" :foreground "white")))))
  :hook
  ((prog-mode cider-repl-mode) . rainbow-delimiters-mode))

(use-package rainbow-mode
  ;; This minor mode sets background color to strings that match color
  ;; names, e.g. #0000ff is displayed in white with a blue background.
  :ensure t
  :diminish
  :init
  (rainbow-mode))

(use-package recentf
  ;; This package maintains a list of recently opened files and makes it
  ;; easy to visit them.  The recent files list is automatically saved
  ;; across Emacs sessions.
  :defer t
  :custom
  (recentf-max-saved-items 1000)
  (recentf-max-menu-items 1000)
  (recentf-auto-cleanup 'never)
  :preface
  (defun recentf-add-dired-directory ()
    (if (and dired-directory
          (file-directory-p dired-directory)
          (not (string= "/" dired-directory)))
      (let ((last-idx (1- (length dired-directory))))
        (recentf-add-file
          (if (= ?/ (aref dired-directory last-idx))
            (substring dired-directory 0 last-idx)
            dired-directory)))))
  :config
  (recentf-mode)
  :bind
  ("C-x C-r" . recentf)
  :hook
  (dired-mode-hook . recentf-add-dired-directory))

(defface treemacs-selected-label-face
  '((t :inherit treemacs-file-face))
  "Face for the selected node's label only, sized independent of the rest of the shrunk tree.
Background highlighting is handled separately by the full-line overlay
in `treemacs--tracked-overlay->line-overlay' -- this overlay is
deliberately narrow (label text only) so the bigger font doesn't touch
indentation/icon glyphs, but that means it's far less visually
noticeable than hl-line-mode's full-width highlight once point moves
away, which reads as \"unhighlighted\" even though it's still tracked.")

(require 'cl-lib)

(cl-defstruct (treemacs--tracked-overlay (:conc-name treemacs--tracked-overlay->))
  overlay      ; narrow: label text only, bigger font + marquee
  line-overlay ; full line: background highlight, same visual weight as hl-line
  timer offset)

(defvar-local treemacs--tracked-overlays (make-hash-table :test #'eq)
  "Per-section-kind overlay tracking (`agent-shell', `open-buffer', `file'),
so e.g. the current Agent Shells entry and the current Open Buffers entry
can be highlighted at the same time instead of one clobbering the other.")

(defun treemacs--tracked-overlay (kind)
  "Get (creating if needed) the tracked-overlay struct for KIND.
Self-healing rather than relying solely on the treemacs-mode-hook's
setq-local having already run in this buffer (its default value is one
hash table shared across every treemacs buffer/frame until something
setq's it locally -- puthash/gethash alone never trigger that)."
  (unless (hash-table-p treemacs--tracked-overlays)
    (setq-local treemacs--tracked-overlays (make-hash-table :test #'eq)))
  (or (gethash kind treemacs--tracked-overlays)
      (puthash kind (make-treemacs--tracked-overlay) treemacs--tracked-overlays)))

(defun treemacs--node-kind (btn)
  "Which section BTN's node belongs to, so it gets its own overlay slot."
  (cond
   ((treemacs-button-get btn :agent-shell-buffer) 'agent-shell)
   ((treemacs-button-get btn :open-buffer) 'open-buffer)
   (t 'file)))

(defun treemacs--marquee-stop (kind)
  (let ((tracked (treemacs--tracked-overlay kind)))
    (when (treemacs--tracked-overlay->timer tracked)
      (cancel-timer (treemacs--tracked-overlay->timer tracked))
      (setf (treemacs--tracked-overlay->timer tracked) nil))))

(defun treemacs--clear-tracked-overlay (kind)
  "Stop KIND's marquee and delete its overlays, if any."
  (treemacs--marquee-stop kind)
  (let* ((tracked (treemacs--tracked-overlay kind))
         (ov (treemacs--tracked-overlay->overlay tracked))
         (line-ov (treemacs--tracked-overlay->line-overlay tracked)))
    (when ov
      (delete-overlay ov)
      (setf (treemacs--tracked-overlay->overlay tracked) nil))
    (when line-ov
      (delete-overlay line-ov)
      (setf (treemacs--tracked-overlay->line-overlay tracked) nil))))

(defun treemacs--ensure-custom-node-visible (root-path leaf-path open-state closed-state
                                              expand-command collapse-command)
  "Make sure LEAF-PATH under ROOT-PATH is actually rendered before a goto.
Expands ROOT-PATH if closed. If it's already open but stale -- doesn't
yet contain LEAF-PATH, e.g. a buffer opened/became relevant after the
section was last rendered -- forces a refresh via collapse+expand rather
than leaving `treemacs-goto-extension-node' to fall into its buggy
fallback search (see `treemacs--custom-top-level-in-dom-p').
Must go through the interactive EXPAND-COMMAND/COLLAPSE-COMMAND (point-
based `treemacs-node-at-point' dispatch) rather than the low-level
`treemacs--do-expand-*'/`treemacs--do-collapse-*' directly -- calling
those with a manually re-fetched dom marker duplicated the section on
every call, even against a freshly-rebuilt buffer."
  (-when-let (dom-node (treemacs-find-in-dom root-path))
    (-when-let (pos (treemacs-dom-node->position dom-node))
      (let ((state (treemacs-button-get pos :state)))
        (cond
         ((eq state closed-state)
          (save-excursion (goto-char pos) (funcall expand-command)))
         ((and (eq state open-state) (not (treemacs-find-in-dom leaf-path)))
          (save-excursion
            (goto-char pos)
            (funcall collapse-command)
            (goto-char pos)
            (funcall expand-command))))))))

(defun treemacs--custom-top-level-in-dom-p (root-path)
  "Whether the top-level extension at ROOT-PATH is currently rendered.
`treemacs--find-custom-node' (used by `treemacs-goto-extension-node') has
a bug: when a path's ancestors are entirely missing from the dom, its
fallback search shrinks the path down to a bare keyword and then errors
with `(wrong-type-argument listp :custom)' instead of failing cleanly.
Check first and skip the goto rather than ever hitting that."
  (and (treemacs-find-in-dom root-path) t))

(defun treemacs--marquee-render-width (win btn)
  "Pixel width of whatever is currently rendered for BTN in WIN.
Live measurement, so it always matches reality regardless of which
face-remaps (`treemacs-text-scale', etc.) are active in this buffer."
  (car (window-text-pixel-size win (treemacs-button-start btn) (treemacs-button-end btn))))

(defun treemacs--marquee-fit (win btn overlay candidate avail-pixel)
  "Binary-search the longest prefix of CANDIDATE that fits AVAIL-PIXEL,
actually displaying each guess in OVERLAY and measuring the real result."
  (let ((lo 0) (hi (length candidate)))
    (while (< lo hi)
      (let ((mid (/ (+ lo hi 1) 2)))
        (overlay-put overlay 'display (substring candidate 0 mid))
        (if (<= (treemacs--marquee-render-width win btn) avail-pixel)
            (setq lo mid)
          (setq hi (1- mid)))))
    (overlay-put overlay 'display (substring candidate 0 lo))))

(defun treemacs--marquee-tick (buf kind overlay btn avail-pixel full-text)
  "Slide FULL-TEXT through AVAIL-PIXEL worth of space in OVERLAY."
  (if (not (and (buffer-live-p buf) (overlay-buffer overlay)))
      (with-current-buffer buf (treemacs--marquee-stop kind))
    (with-current-buffer buf
      (-if-let (win (get-buffer-window buf t))
          (let* ((tracked (treemacs--tracked-overlay kind))
                 (offset (treemacs--tracked-overlay->offset tracked))
                 (padded (concat full-text "   "))
                 (len (length padded))
                 (start (mod offset len))
                 (rotated (concat (substring padded start) (substring padded 0 start))))
            (treemacs--marquee-fit win btn overlay rotated avail-pixel)
            (setf (treemacs--tracked-overlay->offset tracked) (1+ offset)))
        (treemacs--marquee-stop kind)))))

(defun treemacs--update-selected-label-overlay (&optional kind)
  "Move KIND's label-size overlay to the button on the current line.
KIND defaults to whatever section the current button belongs to
\(`treemacs--node-kind'), so different sections track independently and
can be highlighted simultaneously instead of one clobbering another.
Leaves indentation guides and the icon at `treemacs-text-scale' size.
Marquees the label text if it would overflow the panel width."
  (-when-let (btn (treemacs-current-button))
    (let* ((kind (or kind (treemacs--node-kind btn)))
           (tracked (treemacs--tracked-overlay kind)))
      (treemacs--marquee-stop kind)
      (when (treemacs--tracked-overlay->overlay tracked)
        (delete-overlay (treemacs--tracked-overlay->overlay tracked)))
      (setf (treemacs--tracked-overlay->overlay tracked)
            (make-overlay (treemacs-button-start btn) (treemacs-button-end btn)))
      (overlay-put (treemacs--tracked-overlay->overlay tracked) 'face 'treemacs-selected-label-face)
      ;; Full-line background overlay, same visual weight as hl-line's own
      ;; highlight, so this stays equally noticeable once point (and
      ;; hl-line's overlay) moves elsewhere to track a different kind.
      (when (treemacs--tracked-overlay->line-overlay tracked)
        (delete-overlay (treemacs--tracked-overlay->line-overlay tracked)))
      (setf (treemacs--tracked-overlay->line-overlay tracked)
            (make-overlay (line-beginning-position) (min (point-max) (1+ (line-end-position)))))
      (overlay-put (treemacs--tracked-overlay->line-overlay tracked) 'face 'hl-line)
      (overlay-put (treemacs--tracked-overlay->line-overlay tracked) 'priority -60)
      (-when-let (win (get-buffer-window (current-buffer) t))
        (let* ((full-text (buffer-substring-no-properties
                            (treemacs-button-start btn) (treemacs-button-end btn)))
               (prefix-pixel (car (window-text-pixel-size
                                   win (line-beginning-position) (treemacs-button-start btn))))
               (avail-pixel (- (window-body-width win t) prefix-pixel))
               (label-pixel (treemacs--marquee-render-width win btn)))
          (when (> label-pixel avail-pixel)
            (setf (treemacs--tracked-overlay->offset tracked) 0)
            (setf (treemacs--tracked-overlay->timer tracked)
                  (run-with-timer 0 0.3 #'treemacs--marquee-tick
                                   (current-buffer) kind (treemacs--tracked-overlay->overlay tracked)
                                   btn avail-pixel full-text))))))))

(use-package treemacs
  :ensure t
  :defer t
  :init
  (with-eval-after-load 'winum
    (define-key winum-keymap (kbd "M-0") #'treemacs-select-window))
  :custom
  (treemacs-collapse-dirs 3) ; fewer nodes to render/git-decorate on deep monorepo trees
  (treemacs-width 18)
  (treemacs-text-scale -3)
  :config
  (treemacs-git-mode 'deferred)
  (treemacs-git-commit-diff-mode t)
  (treemacs-resize-icons 10)
  ;; ponytail: filewatch-mode auto-enables on load and inotify-watches every
  ;; expanded dir; costly on core/aerospike-size trees. Off here, use `g` to
  ;; refresh manually. Re-enable with (treemacs-filewatch-mode t) if external
  ;; file changes (branch switches, build output) need to auto-reflect.
  (treemacs-filewatch-mode -1)
  (treemacs-follow-mode t)
  ;; Selected node's label renders at the -1 scale used before the last
  ;; shrink (not full original size), since that's what "prior" meant here.
  ;; face-remap (where text-scale-mode-step lives) isn't guaranteed loaded
  ;; this early in startup -- require it rather than assume.
  (require 'face-remap)
  (set-face-attribute 'treemacs-selected-label-face nil
                       :height (expt text-scale-mode-step (- -1 treemacs-text-scale)))
  ;; `treemacs--follow' (file-follow) runs off an idle timer, not the
  ;; command loop, so our buffer-local `post-command-hook' overlay updater
  ;; never fires for it. Refresh explicitly once it's done moving point.
  ;; `treemacs--follow' restores the original window/buffer before
  ;; returning, so the advice must re-select the treemacs window itself --
  ;; otherwise the overlay updater runs against the wrong buffer and no-ops.
  (advice-add 'treemacs--follow :after
              (lambda (&rest _)
                (-when-let (win (treemacs-get-local-window))
                  (with-selected-window win
                    (treemacs--update-selected-label-overlay)))))
  ;; treemacs--follow only ever acts for file-visiting buffers -- it never
  ;; runs (and so never clears anything) when focus moves to something
  ;; else, e.g. an agent-shell. Without this, the 'file kind's highlight
  ;; (real project-tree node) would stay lit indefinitely once set.
  (defvar treemacs--file-kind-clear-timer nil)
  (defun treemacs--file-kind-clear-now ()
    (setq treemacs--file-kind-clear-timer nil)
    (unless (buffer-file-name)
      (-when-let (win (treemacs-get-local-window))
        (with-selected-window win
          (treemacs--clear-tracked-overlay 'file)))))
  (defun treemacs--file-kind-clear-on-blur ()
    (unless treemacs--file-kind-clear-timer
      (setq treemacs--file-kind-clear-timer
            (run-with-timer 0 nil #'treemacs--file-kind-clear-now))))
  (add-hook 'buffer-list-update-hook #'treemacs--file-kind-clear-on-blur)
  ;; treemacs-follow-mode only expands the trail down to the current file; it
  ;; never collapses old trails, so expanded dirs pile up across a session.
  ;; Auto-collapse any expanded directory with no open file-visiting buffer
  ;; beneath it. Debounced on idle, skipped while you're navigating the tree
  ;; yourself (so it never fights your own expand/collapse). `keep' holds every
  ;; ancestor dir of an open file; anything expanded and not in it gets folded,
  ;; shallowest-first so collapsing a parent drops its descendants for free.
  (defvar treemacs--collapse-closed-timer nil)
  (defun treemacs--collapse-closed-dirs-now ()
    (setq treemacs--collapse-closed-timer nil)
    (-when-let (win (treemacs-get-local-window))
      (unless (eq (selected-window) win)
        (with-selected-window win
          (let ((keep (make-hash-table :test #'equal)))
            (dolist (buf (buffer-list))
              (-when-let (f (buffer-file-name buf))
                (let ((d (directory-file-name (file-name-directory f))))
                  (while (and d (not (gethash d keep)) (not (string= d "/")))
                    (puthash d t keep)
                    (setq d (directory-file-name (file-name-directory d)))))))
            (let (targets)
              (maphash
               (lambda (key node)
                 (when (and (stringp key) (not (gethash key keep)))
                   (-when-let (pos (treemacs-dom-node->position node))
                     (when (eq (treemacs-button-get pos :state) 'dir-node-open)
                       (push key targets)))))
               treemacs-dom)
              ;; save-excursion restores point but not the scroll position;
              ;; folding dirs above the viewport would otherwise snap the
              ;; window to the top mid-scroll. Restore window-start too. Both
              ;; markers shift equally for deletions above them, so point stays
              ;; on-screen relative to the restored top.
              (let ((ws (copy-marker (window-start))))
                (save-excursion
                  (dolist (key (sort targets (lambda (a b) (< (length a) (length b)))))
                    ;; find-in-dom returns nil once a parent collapse has
                    ;; already dropped this node -- re-check state so we only
                    ;; fold what's still open.
                    (-when-let (node (treemacs-find-in-dom key))
                      (-when-let (pos (treemacs-dom-node->position node))
                        (when (eq (treemacs-button-get pos :state) 'dir-node-open)
                          (goto-char pos)
                          (treemacs-toggle-node))))))
                (set-window-start win ws)
                (set-marker ws nil))))
          (treemacs--update-selected-label-overlay)))))
  (defun treemacs--collapse-closed-dirs-schedule ()
    (unless treemacs--collapse-closed-timer
      (setq treemacs--collapse-closed-timer
            (run-with-idle-timer 1 nil #'treemacs--collapse-closed-dirs-now))))
  (add-hook 'buffer-list-update-hook #'treemacs--collapse-closed-dirs-schedule)
  ;; When treemacs is not the selected window, follow-mode still parks its
  ;; window-point near the top (the current file/shell node). Mouse-wheeling
  ;; the tree moves window-start but not that point, so redisplay keeps hauling
  ;; the view back up to reveal it. Pin window-point to the top visible line on
  ;; every scroll of an unselected tree, so point is always on-screen and
  ;; redisplay has nothing to chase. Paired with scroll-margin 0 (below) so the
  ;; top line itself satisfies the margin.
  (defun treemacs--pin-point-to-scroll (win new-start)
    (when (and (not (eq win (selected-window)))
               (eq (window-buffer win) (current-buffer))
               (/= (window-point win) new-start))
      (set-window-point win new-start)))
  :hook
  (treemacs-mode . (lambda ()
                     (display-line-numbers-mode -1)
                     (setq-local scroll-margin 0)
                     (add-hook 'window-scroll-functions #'treemacs--pin-point-to-scroll nil t)
                     ;; defvar-local's default value is one shared hash
                     ;; table until something setq's the variable in this
                     ;; buffer -- puthash/gethash alone never trigger
                     ;; that, so every treemacs buffer (one per frame)
                     ;; would otherwise share the same table.
                     (setq-local treemacs--tracked-overlays (make-hash-table :test #'eq))
                     (add-hook 'post-command-hook #'treemacs--update-selected-label-overlay nil t)))
  :bind
  (:map global-map
    ("M-0"       . treemacs-select-window)
    ("C-x t 1"   . treemacs-delete-other-windows)
    ("C-x t t"   . treemacs)
    ("C-x t d"   . treemacs-select-directory)
    ("C-x t B"   . treemacs-bookmark)
    ("C-x t C-t" . treemacs-find-file)
    ("C-x t M-t" . treemacs-find-tag)))

;; Treemacs section listing open file-visiting buffers (VSCode-style "Open
;; Editors"), same extension-API pattern as the Agent Shells section.
;; ponytail: no auto-refresh timer or follow-mode here -- unlike agent
;; shells there's no busy/pending state to go stale, and the current file
;; is already highlighted via treemacs's own file-follow on its real
;; project-tree node, so a second highlight here would be redundant. List
;; refreshes on collapse/expand (TAB) like Agent Shells did before its
;; refresh timer was added; ask if periodic refresh turns out to matter.
(with-eval-after-load 'treemacs
  (defun open-buffers--treemacs-shown-p (b)
    (or (buffer-file-name b) (string= (buffer-name b) "*scratch*")))

  (defun open-buffers--treemacs-buffers ()
    "Live file-visiting buffers and *scratch*, for the treemacs Open Buffers section."
    (sort (cons (get-buffer-create "*scratch*")
                (seq-filter #'buffer-file-name (buffer-list)))
          :key #'buffer-name :lessp #'string<))

  (defun open-buffers--treemacs-visit (&optional _arg)
    (interactive "P")
    (-when-let (node (treemacs-node-at-point))
      (-when-let (buf (treemacs-button-get node :open-buffer))
        (if (buffer-live-p buf)
            (pop-to-buffer buf)
          (treemacs-pulse-on-failure "That buffer is gone.")))))

  (defun open-buffers--treemacs-visit-in-last-window (&optional _arg)
    "Open the clicked buffer in whichever window last had focus."
    (interactive "P")
    (-when-let (node (treemacs-node-at-point))
      (-when-let (buf (treemacs-button-get node :open-buffer))
        (if (not (buffer-live-p buf))
            (treemacs-pulse-on-failure "That buffer is gone.")
          (run-hook-with-args
           'treemacs-after-visit-functions
           (let ((win (get-mru-window (selected-frame) nil :not-selected)))
             (if win
                 (progn (select-window win) (switch-to-buffer buf))
               (pop-to-buffer buf))))))))

  (treemacs-define-leaf-node open-buffer
    (treemacs-as-icon "  " 'face 'font-lock-keyword-face)
    :ret-action #'open-buffers--treemacs-visit
    :mouse1-action #'open-buffers--treemacs-visit-in-last-window
    :visit-action #'open-buffers--treemacs-visit)

  (treemacs-define-expandable-node open-buffers
    :icon-open (treemacs-as-icon "- " 'face 'font-lock-keyword-face)
    :icon-closed (treemacs-as-icon "+ " 'face 'font-lock-keyword-face)
    :query-function (open-buffers--treemacs-buffers)
    :render-action
    (treemacs-render-node
     :icon treemacs-open-buffer-icon
     :label-form (buffer-name item)
     :state treemacs-open-buffer-state
     :key-form (buffer-name item)
     :more-properties (:open-buffer item))
    :top-level-marker t
    :root-label "Open Buffers"
    :root-face 'font-lock-keyword-face
    :root-key-form "Open Buffers")

  (treemacs-define-top-level-extension
   :extension #'treemacs-OPEN-BUFFERS-extension
   :position 'top)

  ;; Follow-mode, mirroring Agent Shells: expand the section and move the
  ;; label/marquee overlay to whatever file buffer gets focus. Unlike
  ;; agent shells there's no "clear on blur" -- these entries are just
  ;; files, and file-follow itself is sticky (no busy/pending state to go
  ;; stale), so switching to some other non-file buffer leaves it as-is.
  (defvar open-buffers--treemacs-follow-timer nil)

  (defun open-buffers--treemacs-goto-buffer (buf)
    (when (treemacs--custom-top-level-in-dom-p (list :custom "Open Buffers"))
      ;; This runs with treemacs unselected (a background follow). Moving
      ;; window-point to the node near the top and leaving it there makes
      ;; redisplay walk the window back up to keep point visible whenever the
      ;; user has scrolled elsewhere. The highlight is a standalone overlay, so
      ;; after setting it we drop point onto the top visible line and restore
      ;; window-start -- point must stay inside the viewport or redisplay chases
      ;; it.
      (let ((leaf-path (list :custom "Open Buffers" (buffer-name buf)))
            (twin (selected-window))
            (ws (copy-marker (window-start))))
        (treemacs--ensure-custom-node-visible
         (list :custom "Open Buffers") leaf-path
         treemacs-open-buffers-open-state treemacs-open-buffers-closed-state
         #'treemacs-expand-open-buffers #'treemacs-collapse-open-buffers)
        (treemacs-goto-extension-node leaf-path)
        (treemacs--update-selected-label-overlay)
        (set-window-start twin ws)
        (goto-char ws)
        (set-marker ws nil))))

  (defun open-buffers--treemacs-follow-now ()
    (setq open-buffers--treemacs-follow-timer nil)
    ;; Capture before selecting the treemacs window -- with-selected-window
    ;; changes current-buffer to treemacs itself.
    (let ((file-buf (and (buffer-file-name) (current-buffer))))
      (-when-let (win (treemacs-get-local-window))
        (with-selected-window win
          (if file-buf
              (open-buffers--treemacs-goto-buffer file-buf)
            ;; Focus moved to something with no file (e.g. an agent-shell) --
            ;; clear so this entry doesn't stay highlighted indefinitely.
            (treemacs--clear-tracked-overlay 'open-buffer))))))

  (defun open-buffers--treemacs-follow ()
    (unless open-buffers--treemacs-follow-timer
      (setq open-buffers--treemacs-follow-timer
            (run-with-timer 0 nil #'open-buffers--treemacs-follow-now))))

  (add-hook 'buffer-list-update-hook #'open-buffers--treemacs-follow)

  (defvar open-buffers--treemacs-refresh-timer nil)

  (defun open-buffers--treemacs-refresh-section ()
    "Collapse+expand the Open Buffers section to flush stale nodes."
    (-when-let (win (treemacs-get-local-window))
      (unless (eq (selected-window) win)
        (with-selected-window win
          (with-current-buffer (treemacs-get-local-buffer)
            (let* ((dom-node (treemacs-find-in-dom (list :custom "Open Buffers")))
                   (pos (and dom-node (treemacs-dom-node->position dom-node))))
              (when (and pos (eq (treemacs-button-get pos :state)
                                 treemacs-open-buffers-open-state))
                (let ((ws (copy-marker (window-start))))
                  (save-excursion
                    (goto-char pos)
                    (treemacs-collapse-open-buffers)
                    (treemacs-expand-open-buffers))
                  (hl-line-highlight)
                  (set-window-start win ws)
                  (goto-char ws)
                  (set-marker ws nil)))))))))

  (add-hook 'kill-buffer-hook
            (lambda ()
              (when (open-buffers--treemacs-shown-p (current-buffer))
                (when open-buffers--treemacs-refresh-timer
                  (cancel-timer open-buffers--treemacs-refresh-timer))
                (setq open-buffers--treemacs-refresh-timer
                      (run-with-timer 0 nil
                                      (lambda ()
                                        (setq open-buffers--treemacs-refresh-timer nil)
                                        (open-buffers--treemacs-refresh-section))))))))


(use-package uniquify
  :ensure nil ;; Package doesn't actually exists - will slow emacs startup.
  :defer t
  :custom
  (uniquify-separator " • ")
  (uniquify-after-kill-buffer-p t)
  (uniquify-ignore-buffers-re "^\\*")
  ;; (uniquify-buffer-name-style 'reverse)
  (uniquify-buffer-name-style 'post-forward)
  (uniquify-strip-common-suffix t))

(use-package vertico
  ;; Vertico provides a performant and minimalistic vertical completion UI
  ;; based on the default completion system.  By reusing the built-in
  ;; facilities, Vertico achieves full compatibility with built-in Emacs
  ;; completion commands and completion tables.
  :ensure t
  :init
  (vertico-mode)
  :custom
  ;; (vertico-scroll-margin 0)     ; Different scroll margin
  ;; (vertico-count 20)            ; Show more candidates
  ;; (vertico-resize t)            ; Grow and shrink the Vertico minibuffer
  (vertico-cycle t)                ; Optionally enable cycling for `vertico-next' and `vertico-previous'.
  )

(use-package volatile-highlights
  :ensure t
  :config
  (volatile-highlights-mode t))

(use-package which-key
  :ensure nil
  :demand t
  :config
  (which-key-mode))

;; (use-package why-this
;;   :ensure t
;;   :straight (why-this :type git :host codeberg
;;               :repo "akib/emacs-why-this.git")
;;   :init
;;   (global-why-this-mode))

(use-package winum
  ;; Window numbers for Emacs: Navigate your windows and frames using numbers.
  :ensure t
  :init
  (winum-mode)
  :custom
  (winum-auto-setup-mode-line nil)
  (winum-scope 'frame-local) ; Number from 1 in each frame, as `ace-window' does
  :bind
  ("M-0" . winum-select-window-0-or-10)
  ("M-1" . winum-select-window-1)
  ("M-2" . winum-select-window-2)
  ("M-3" . winum-select-window-3)
  ("M-4" . winum-select-window-4)
  ("M-5" . winum-select-window-5)
  ("M-6" . winum-select-window-6)
  ("M-7" . winum-select-window-7)
  ("M-8" . winum-select-window-8))

(use-package ace-window
  ;; Pick a window by label; with only two windows it just switches.
  :ensure t
  :bind
  ("C-x o" . ace-window)
  :custom
  (aw-scope 'frame)
  (aw-keys '(?1 ?2 ?3 ?4 ?5 ?6 ?7 ?8 ?9)) ; Same digits as winum's M-<n>
  :config
  ;; Resize on ace-window jumps too, as with winum.
  (with-eval-after-load 'golden-ratio
    (add-to-list 'golden-ratio-extra-commands 'ace-window)))

;; "Other window" commands (C-x 4 f, C-x 4 b, dired-other-window, ...) reach
;; `display-buffer' as a request that must not use the selected window, which
;; shows up as (inhibit-same-window . t) in the action alist.  Answer that with
;; an ace-window prompt instead of letting Emacs pick the window.
;; The entry is appended so it is only the fallback: Emacs uses just the first
;; matching `display-buffer-alist' entry, and an earlier catch-all would shadow
;; the Embark and popper entries.
(defun my-aw-select-by-winum (prompt)
  "Pick a window with `aw-select', labelling each window with its winum number.
ace-window labels candidates 1, 2, 3... in its own order, so after skipping a
window its labels no longer match M-<n>.  Every window is offered, the selected
one included, so its number works too.  Falls back to the plain labels when a
window has no single-digit number."
  (let* ((aw-ignore-current nil)
         (keys (mapcar (lambda (w) (let ((n (winum-get-number w)))
                                     (and n (<= 1 n 9) (+ ?0 n))))
                       (aw-window-list))))
    (if (memq nil keys)
        (aw-select prompt)
      (let ((aw-keys keys)) (aw-select prompt)))))

(defun my-display-buffer-ace-window (buffer alist)
  "Show BUFFER in a window chosen with `ace-window', for other-window requests.
Return nil, so `display-buffer' carries on with its usual choice, when the
request does not exclude the selected window, when BUFFER is already visible in
another window, or when there is no other window.  With exactly one other
window there is nothing to choose, so use it."
  (let ((shown (get-buffer-window buffer 'visible)))
    (when (and (alist-get 'inhibit-same-window alist)
               (or (null shown) (eq shown (selected-window))))
      (require 'ace-window)
      (let* ((candidates (let ((aw-ignore-current t)) (aw-window-list)))
             (window (cond ((null candidates) nil)
                           ((null (cdr candidates)) (car candidates))
                           (t (my-aw-select-by-winum "Open in")))))
        (and (window-live-p window)
             (window--display-buffer buffer window 'reuse alist))))))

(add-to-list 'display-buffer-alist '("." my-display-buffer-ace-window) t)

(winner-mode 1)

;;;;; Useful to switch between window / file layouts.
;; C-x r w ;; save a layout
;; C-x r j ;; load a layout

;; Minibuffer prompts are modal only in the frame that started them: focus is
;; pulled back into the prompt there, while other frames stay usable (and may
;; open their own prompts).  Relies on `minibuffer-follows-selected-frame' nil
;; and `enable-recursive-minibuffers' t, both set in init-defaults.
(defun my/minibuffer-modal-in-frame (frame)
  "Keep focus in the active minibuffer while it belongs to FRAME."
  (let ((mb (active-minibuffer-window)))
    (when (and mb
               (eq (window-frame mb) frame)
               (not (eq (frame-selected-window frame) mb)))
      (select-window mb))))

(add-hook 'window-selection-change-functions #'my/minibuffer-modal-in-frame)

(use-package read-aloud
  :ensure t
  :bind
  ("C-c r" . read-aloud-this)
  :config
  ;; Piper voice model — installed options in ~/.local/share/piper/:
  ;;   ~/.local/share/piper/en_US-ryan-medium.onnx    ; previous default
  ;;   ~/.local/share/piper/en_US-lessac-medium.onnx
  ;;   ~/.local/share/piper/glados_piper_medium.onnx  ; current
  ;; GLaDOS downloaded from https://huggingface.co/DavesArmoury/GLaDOS_TTS
  ;; (glados_piper_medium.onnx + glados_piper_medium.onnx.json under /resolve/main/).
  ;; All are 22050 Hz mono, so the aplay flags below stay unchanged.
  (defvar kp/read-aloud-piper-model
    "~/.local/share/piper/glados_piper_medium.onnx"
    "Path to the Piper .onnx voice model used by the read-aloud engine.")

  (setq read-aloud-engines
        `("piper"
          (cmd "bash"
               args ("-c" ,(format "uv run piper --length_scale 0.67 -m %s --output-raw 2>/dev/null | aplay -r 22050 -f S16_LE -c 1 -t raw -q"
                                   kp/read-aloud-piper-model)))
          ,@read-aloud-engines))
  (setq read-aloud-engine "piper")

  ;; Don't pronounce Markdown syntax (asterisks, backticks, #, links, ...).
  ;; `read-aloud--string' is the single chokepoint that feeds the TTS engine,
  ;; so filtering its text argument strips syntax from every read-aloud command
  ;; at once. On-screen highlighting is unaffected (it is computed from buffer
  ;; positions, not from this string). Underscores become spaces so code-like
  ;; identifiers (e.g. safe_lst) are spoken as words ("safe lst") instead of
  ;; being crammed into one fast-mumbled token by the neural TTS.
  (defun kp/read-aloud-strip-markdown (str)
    "Return STR with common Markdown syntax removed, for cleaner speech."
    (if (not (stringp str))
        str
      (let ((s str))
        ;; images ![alt](url) -> alt ; links [text](url) and [text][ref] -> text
        (setq s (replace-regexp-in-string "!?\\[\\([^][]*\\)\\](\\(?:[^()]*\\))" "\\1" s))
        (setq s (replace-regexp-in-string "\\[\\([^][]*\\)\\]\\[[^][]*\\]" "\\1" s))
        (setq s (replace-regexp-in-string "\\[\\([^][]*\\)\\]" "\\1" s))
        ;; fenced code blocks: drop the ``` fence lines (incl. language tag)
        (setq s (replace-regexp-in-string "^[ \t]*`\\{3,\\}[^\n]*$" "" s))
        ;; inline/remaining code: drop the backticks, keep the content
        (setq s (replace-regexp-in-string "`+" "" s))
        ;; bold/italic asterisks and ~~strikethrough~~
        (setq s (replace-regexp-in-string "\\*+" "" s))
        (setq s (replace-regexp-in-string "~~" "" s))
        ;; line-leading heading #, blockquote >, and list bullets (- or +)
        (setq s (replace-regexp-in-string "^[ \t]*#+[ \t]*" "" s))
        (setq s (replace-regexp-in-string "^[ \t]*>+[ \t]*" "" s))
        (setq s (replace-regexp-in-string "^[ \t]*[-+][ \t]+" "" s))
        ;; horizontal rules (--- ___ ===) -> nothing
        (setq s (replace-regexp-in-string "^[ \t]*\\([-_=]\\)\\1\\1+[ \t]*$" "" s))
        ;; table pipes -> spaces
        (setq s (replace-regexp-in-string "|" " " s))
        ;; underscores -> spaces, so identifiers read as words (safe_lst -> "safe lst")
        (setq s (replace-regexp-in-string "_" " " s))
        ;; comparison/arrow operators -> spoken words (longest match first), so
        ;; "lut < safe_lst" reads "lut less than safe lst" rather than mumbling.
        (setq s (replace-regexp-in-string "<=" " less than or equal to " s))
        (setq s (replace-regexp-in-string ">=" " greater than or equal to " s))
        (setq s (replace-regexp-in-string "!=" " not equal to " s))
        (setq s (replace-regexp-in-string "==" " equals " s))
        (setq s (replace-regexp-in-string "->" " to " s))
        (setq s (replace-regexp-in-string "<" " less than " s))
        (setq s (replace-regexp-in-string ">" " greater than " s))
        (setq s (replace-regexp-in-string "=" " equals " s))
        ;; section sign -> word (docs use "§9" etc.)
        (setq s (replace-regexp-in-string "§" " section " s))
        ;; intra-word . : / (file.c:1234, paths, version numbers) -> spaces, so
        ;; they read as separate words rather than one mangled token. Looped to
        ;; catch chains like a.b.c (Emacs regexps have no lookahead). Sentence
        ;; punctuation is untouched: it is followed by a space, not an alnum.
        (let ((prev ""))
          (while (not (string= prev s))
            (setq prev s)
            (setq s (replace-regexp-in-string
                     "\\([[:alnum:]]\\)[.:/]\\([[:alnum:]]\\)" "\\1 \\2" s))))
        ;; brackets/parens TTS stumbles on -> spaces (sentence . , ; : ! ? kept)
        (setq s (replace-regexp-in-string "[][(){}]" " " s))
        ;; collapse runs of horizontal whitespace left by the substitutions
        ;; (keep newlines: the TTS engine uses them for pauses)
        (setq s (replace-regexp-in-string "[ \t]\\{2,\\}" " " s))
        s)))

  (defun kp/read-aloud--strip-markdown-args (args)
    "Advice: strip Markdown from the text argument of `read-aloud--string'."
    (cons (kp/read-aloud-strip-markdown (car args)) (cdr args)))

  (advice-add 'read-aloud--string :filter-args
              #'kp/read-aloud--strip-markdown-args))

;; Context menu (built-in, Emacs 28+) with Eglot and prog-mode entries.
(when (fboundp 'context-menu-mode)
  (context-menu-mode 1)

  (defun my/context-menu-eglot (menu _click)
    "Add Eglot items to MENU when an LSP server is active."
    (when (and (fboundp 'eglot-current-server) (eglot-current-server))
      (define-key-after menu [eglot-ctx-sep]     '(menu-item "--"))
      (define-key-after menu [eglot-ctx-actions] '(menu-item "Code Actions"      eglot-code-actions))
      (define-key-after menu [eglot-ctx-rename]  '(menu-item "Rename Symbol"     eglot-rename))
      (define-key-after menu [eglot-ctx-format]  '(menu-item "Format (LSP)"      eglot-format-buffer))
      (define-key-after menu [eglot-ctx-imports] '(menu-item "Organize Imports"  eglot-code-action-organize-imports))
      (define-key-after menu [eglot-ctx-calls]   '(menu-item "Call Hierarchy"    eglot-show-call-hierarchy)))
    menu)

  (defun my/context-menu-prog (menu _click)
    "Add Apheleia format entry in prog-mode buffers."
    (when (derived-mode-p 'prog-mode)
      (define-key-after menu [prog-ctx-sep]    '(menu-item "--"))
      (define-key-after menu [prog-ctx-format] '(menu-item "Format Buffer" apheleia-format-buffer)))
    menu)

  (defun my/context-menu-file (menu _click)
    "Add a copy-full-path entry to MENU when the buffer visits a file."
    (when (buffer-file-name (or (buffer-base-buffer) (current-buffer)))
      (define-key-after menu [file-ctx-sep]  '(menu-item "--"))
      (define-key-after menu [file-ctx-path] '(menu-item "Copy Full Path" my-full-path-to-file)))
    menu)

  (add-to-list 'context-menu-functions #'my/context-menu-eglot)
  (add-to-list 'context-menu-functions #'my/context-menu-prog)
  ;; Appended, so the entry comes after the built-in and major-mode items.
  ;; `remq' first because `add-to-list' keeps an existing entry where it is.
  (setq context-menu-functions (remq #'my/context-menu-file context-menu-functions))
  (add-to-list 'context-menu-functions #'my/context-menu-file t))

(provide 'init-ui)
;;; init-ui.el ends here
