;;; Package --- Summary -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(use-package emacs
  :ensure nil
  :config
  (require 'server)
  (unless (server-running-p)
    (server-start))
  (global-unset-key [(control wheel-up)])       ; Prevent accidental brush with trackpad
  (global-unset-key [(control wheel-down)])     ; Prevent accidental brush with trackpad
  :bind
  ("RET" . newline-and-indent)
  ("DEL" . backward-delete-char)
  ("M-_" . undo-redo)
  ("C-/" . comment-or-uncomment-region)
  ("C-x C-b" . ibuffer)
  ("C-S-v" . yank)
  ("C-s" . isearch-forward-regexp)
  :init
  (setq-default fill-column 80)                 ; Set fill column to 80 rather than 70, in all cases.
  (setq-default indent-tabs-mode nil)
  (setq-default require-final-newline t)
  (setq-default show-trailing-whitespace nil)   ; Enabling shows up in terminals - leaving it disabled.
  (setq-default tab-width 4)

  (set-language-environment "UTF-8")
  (prefer-coding-system 'utf-8)

  ;; Use an explicit pixel size rather than a point :height. On this
  ;; multi-monitor X setup the stacked displays make Emacs derive a bogus
  ;; ~203 DPI (full vertical pixel span / one monitor's mm height), which
  ;; doubles point-based fonts on the ~109 DPI ultrawide. A fixed pixelsize
  ;; is DPI-independent, so new daemon frames stop coming up oversized.
  (add-to-list 'default-frame-alist '(font . "DejaVu Sans Mono:pixelsize=16"))

  (column-number-mode)                          ; Display column (and line) number in mode line
  (delete-selection-mode t)                     ; Start writing straight after deletion
  (global-display-line-numbers-mode)            ; Display line numbers in every buffer
  ;;(pixel-scroll-precision-mode)               ; (very slow) Precision scrolling
  (put 'narrow-to-region 'disabled nil)         ; Allows narrowing bound to C-x n n (region) and C-x n w (widen)
  (save-place-mode 1)                           ; https://www.emacswiki.org/emacs/SavePlace
  (savehist-mode 1)
  (show-paren-mode t)                           ; Visually indicates pair of matching parentheses

  :custom
  (custom-file (locate-user-emacs-file "custom-vars.el"))

  (completion-cycle-threshold 3)           ; TAB cycle if there are only few candidates
  (confirm-kill-processes nil)              ; Stop confirming the killing of processes
  (read-file-name-completion-ignore-case t) ; Case-insensitive file completion; the Linux default is case-sensitive.
  (create-lockfiles nil)                    ; lock files kill `npm start'
  (cursor-type 'bar)                        ; Line-style cursor similar to other text editors
  (display-line-numbers-width 3)
  (enable-recursive-minibuffers t)
  (frame-inhibit-implied-resize t)
  (frame-title-format '("%b"))              ; Make window title the buffer name
  (inhibit-compacting-font-caches t)        ; Improve performance while scrolling.
  (inhibit-startup-screen t)                ; Disable startup screen
  (initial-major-mode 'fundamental-mode)    ; No need to have an Elisp buffer when starting up
  (kill-do-not-save-duplicates t)
  (load-prefer-newer t)
  (minibuffer-follows-selected-frame nil)   ; Prompt stays on the frame that started it; see `my/minibuffer-modal-in-frame'.
  (read-process-output-max (* 1024 1024))   ; Increase the amount of data which Emacs reads from the process
  (save-interprogram-paste-before-kill t)
  (scroll-conservatively 101)               ; Improve performance while scrolling.
  (scroll-margin 1)                         ; Default; dynamically updated to 20% below.
  (mouse-wheel-tilt-scroll t)               ; Enable left/right tilt scrolling.
  (mouse-wheel-flip-direction t)            ; Flip if it scrolls the "wrong" way.
  (sentence-end-double-space nil)
  (tab-always-indent 'complete)             ; Enable indentation+completion using the TAB key.
  (tabify-regexp "^\t* [ \t]+")             ; Make `tabify' and `untabify' only affect indentation. Not tabs/spaces in the middle of a line.
  (use-short-answers t)                     ; y-or-n-p makes answering questions faster
  (visible-bell nil)

  ;; Persist Emacs session data.
  ;; Store all backup and autosave files in their own directory since it is bad to
  ;; clutter project directories. This also backs up TRAMP files locally.
  (backup-directory-alist
   `(("." . ,(concat user-emacs-directory "backups"))))

  (auto-save-file-name-transforms '((".*" "~/.emacs.d/autosave/" t)))
  (auto-save-list-file-prefix "~/.emacs.d/autosave/")
  (backup-by-copying t)                     ; Don't clobber symlinks.
  (backup-by-copying-when-linked t)         ; Don't break multiple hardlinks.
  (delete-old-versions t)
  (kept-new-versions 10)                    ; Automatic backup file housekeeping.
  (kept-old-versions 4)
  (undo-limit 5242880)                      ; Increase undo limit to 5MB per buffer.
  (vc-make-backup-files t)                  ; Backup even if file is in vc.
  (version-control t)                       ; Use version numbers for backup files.

  :hook
  (text-mode-hook . auto-fill-mode))

;; Dynamic scroll margin: 20% of window height
(defun my-set-window-scroll-margin (win &optional _start)
  "Set `scroll-margin' to 20% of WIN height.
Treemacs is left at margin 0: a large margin combined with follow-mode
pinning window-point near the top makes redisplay walk the view to the
top of an unselected, scrolled tree.  Image buffers are left at 0 too: an
image is one tall line, so a margin makes scrolling to its bottom jump back
to the top (see the `image-mode' setup below)."
  (with-selected-window win
    (unless (derived-mode-p 'treemacs-mode 'image-mode)
      (setq-local scroll-margin (max 1 (/ (window-body-height win) 5))))))

;; In `image-mode', plain `scroll-up' only moves a tall image while the margin
;; is non-zero, and then wraps to the top at the bottom.  Scroll the image with
;; its own commands instead, with no margin: the wheel through the mwheel
;; functions, and C-v / Page Down through command remaps.
(add-hook 'image-mode-hook
          (lambda ()
            ;; image-auto-resize nil: no fit-to-window scaling, which Cairo
            ;; redoes on every redraw (Emacs bug #52120).  Use `s b' to fit
            ;; an image once on demand.
            (setq-local scroll-margin 0
                        image-auto-resize nil
                        mwheel-scroll-up-function #'image-scroll-up
                        mwheel-scroll-down-function #'image-scroll-down)))
(with-eval-after-load 'image-mode
  (define-key image-mode-map [remap scroll-up-command] #'image-scroll-up)
  (define-key image-mode-map [remap scroll-down-command] #'image-scroll-down))

;; The default `auto' scaling factor computes to 1.0013 on this display, so every
;; image is scaled by 0.13% and takes the slow Cairo transform path on each
;; redraw (Emacs bug #52120).  Exactly 1.0 draws images untransformed.
(setq image-scaling-factor 1.0)

;; No line-number column in image buffers.  `global-display-line-numbers-mode'
;; turns the mode on after the major-mode hooks run, so disabling it from
;; `image-mode-hook' would be undone.  Emacs 30.1 has no exempt-modes list, so
;; skip the turn-on function for image buffers instead.
(advice-add 'display-line-numbers--turn-on :before-until
            (lambda () (derived-mode-p 'image-mode)))

(add-hook 'window-configuration-change-hook
          (lambda () (my-set-window-scroll-margin (selected-window))))
(add-hook 'window-scroll-functions #'my-set-window-scroll-margin)


;; Defer GC during minibuffer use
(defun my-minibuffer-setup-hook ()
  (setq gc-cons-threshold (* 512 1024 1024)))

(defun my-minibuffer-exit-hook ()
  (setq gc-cons-threshold 800000))

(add-hook 'minibuffer-setup-hook #'my-minibuffer-setup-hook)
(add-hook 'minibuffer-exit-hook #'my-minibuffer-exit-hook)

;; Setting `custom-file' above only tells Custom where to *write* -- it
;; doesn't load it back in, so package-selected-packages, safe-local-variable-
;; values, and saved faces silently don't apply on a fresh start unless loaded
;; explicitly here.
(load custom-file 'noerror)

(defun my-compile-config ()
  "Byte-compile, then native-compile (async), every .el in the lisp/ directory.
Skips files whose .elc is already up to date.  init.el and early-init.el are
left alone."
  (interactive)
  (let ((dir (locate-user-emacs-file "lisp")))
    (byte-recompile-directory dir 0)
    (when (native-comp-available-p)
      (native-compile-async dir 'recursively))))

(provide 'init-defaults)
;;; init-defaults.el ends here
