;;; Package --- Summary -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(use-package diff-hl
  :ensure t
  :config
  (global-diff-hl-mode)
  (diff-hl-flydiff-mode)
  :hook
  (magit-pre-refresh . diff-hl-magit-pre-refresh)
  (magit-post-refresh . diff-hl-magit-post-refresh)
  :bind
  ("M-<up>" . diff-hl-previous-hunk)
  ("M-<down>" . diff-hl-next-hunk))

(use-package git-timemachine
  :ensure t
  :bind
  ("C-c T" . git-timemachine))

(use-package magit :ensure t)

;; Review a git diff like a pull request page.  Commands: `diff-review-branch',
;; `diff-review-find-file', `diff-review-magit-commits'.  File-buffer commands
;; sit under the `C-c _' prefix.
(use-package diff-review
  :vc (:url "https://github.com/xiaoxinghu/diff-review" :rev :newest)
  :defer t
  :init
  (with-eval-after-load 'magit
    (diff-review-magit-mode)))

(provide 'init-git)
;;; init-git.el ends here
