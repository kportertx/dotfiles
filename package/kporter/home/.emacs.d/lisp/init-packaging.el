;;; Package --- Summary -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(setopt package-archives
  '(("melpa" . "https://melpa.org/packages/")
     ("elpa" . "https://elpa.gnu.org/packages/")
     ("nongnu" . "https://elpa.nongnu.org/nongnu/")))

(unless (bound-and-true-p package--initialized)
  (package-initialize))

;; `package-initialize' restores `package-archive-contents' from the on-disk
;; cache even when that cache is stale, which makes the variable-nil check
;; below skip refresh and `:ensure t' fail for any package added since the
;; cache was written. Refresh when any archive's on-disk cache is missing or
;; older than a week.
(let ((max-age (* 7 24 60 60)))
  (when (or (not package-archive-contents)
            (cl-some
             (lambda (archive)
               (let ((f (expand-file-name
                         (format "archives/%s/archive-contents" (car archive))
                         package-user-dir)))
                 (or (not (file-exists-p f))
                     (> (- (float-time)
                           (float-time
                            (file-attribute-modification-time
                             (file-attributes f))))
                        max-age))))
             package-archives))
    (package-refresh-contents)))

;; Packages installed from git (`:vc') carry their test directories, and
;; installing or upgrading byte-compiles every .el file in the clone.  The test
;; files `require' helpers that are not on `load-path', which filled
;; *Compile-Log* with "Cannot open load file" errors.  Nothing loads them at
;; run time.  `package--compile' only skips what a package's own .elpaignore
;; lists, so add test directories to that list for every package.
(define-advice package--parse-elpaignore (:filter-return (files) skip-test-dirs)
  (cons "/tests?\\'" files))

(require 'use-package)
(use-package use-package
  :ensure nil
  :custom
  (byte-compile-warnings '(cl-functions))
  (use-package-compute-statistics t))

(use-package auto-package-update
  :ensure t
  :demand t
  :config
  ;; `apu--package-up-to-date-p' returns nil for a package that no archive
  ;; lists, so every `:vc' package and any package dropped from MELPA counted
  ;; as out of date, and the installer failed on each with "Error installing
  ;; NAME" because there is nothing to download.  Only a package an archive
  ;; lists can be updated here.
  (define-advice apu--package-out-of-date-p (:around (fn package) only-archive-packages)
    (and (assq package package-archive-contents)
         (funcall fn package))))

;; Also upgrade `:vc' packages when `auto-package-update-now-async' runs.  Its
;; own update skips them: no archive lists them.  `package-vc-upgrade-all' would
;; run `git pull' for every one and then force-recompile every file, changed or
;; not.  Instead fetch each repository without blocking Emacs, and upgrade only
;; the ones that are behind their upstream.  The upgrade itself (a pull, then
;; a byte-compile) runs in the main Emacs process, so expect a short pause per
;; package that changed.
(defun my-package-vc-behind-p (dir)
  "Non-nil if the git repository in DIR is behind its upstream branch."
  (let ((default-directory dir))
    (when-let* ((n (ignore-errors
                     (car (process-lines "git" "rev-list" "--count" "HEAD..@{upstream}")))))
      (> (string-to-number n) 0))))

(defun my-package-vc-upgrade-async ()
  "Fetch every `:vc' package's repository in the background and upgrade the ones behind."
  (interactive)
  (dolist (entry package-alist)
    (dolist (desc (cdr entry))
      (when (package-vc-p desc)
        (let ((desc desc)
              (dir (file-name-as-directory (package-desc-dir desc))))
          ;; `make-process' runs git in `default-directory'.
          (let ((default-directory dir))
            (make-process
             :name (format "vc-fetch-%s" (package-desc-name desc))
             :command '("git" "fetch" "--quiet")
             :noquery t :connection-type 'pipe
             :sentinel
             (lambda (proc _event)
               (unless (process-live-p proc)
                 (if (not (eql 0 (process-exit-status proc)))
                     (message "package-vc: fetch failed for %s" (package-desc-name desc))
                   (when (my-package-vc-behind-p dir)
                     (message "package-vc: upgrading %s" (package-desc-name desc))
                     (package-vc-upgrade desc))))))))))))

(defvar my-package-vc-upgrade-pending nil
  "Non-nil while an `auto-package-update-now-async' run is waiting to upgrade `:vc' packages.")

(define-advice auto-package-update-now-async (:around (fn &rest args) with-vc)
  (setq my-package-vc-upgrade-pending t)
  (condition-case err
      (apply fn args)
    (error (setq my-package-vc-upgrade-pending nil)
           (signal (car err) (cdr err)))))

;; Only the async command sets the flag, so the daily `auto-package-update-maybe'
;; at startup leaves your `:vc' checkouts alone.
(add-hook 'auto-package-update-after-hook
          (lambda ()
            (when my-package-vc-upgrade-pending
              (setq my-package-vc-upgrade-pending nil)
              (my-package-vc-upgrade-async))))

(use-package bind-key :ensure nil :demand t)
(use-package diminish :ensure t :demand t)

(provide 'init-packaging)
;;; init-packaging.el ends here
