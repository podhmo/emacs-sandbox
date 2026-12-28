;;; probe.el --- dump startup state of a GUI emacs for bin/check -*- lexical-binding: t -*-
;;
;; Loaded from the *end of early-init.el* of a throwaway copy of rebirth/
;; (see bin/check).  Loading this early means the fallback timer is armed even
;; if init.el errors and the debugger sits in a recursive edit -- timers still
;; fire there, so a report is always written.
;;
;; env:
;;   REBIRTH_CHECK_OUT   output directory (report.txt / messages.log)
;;   REBIRTH_CHECK_WAIT  seconds after emacs-startup-hook before dumping (default 3)
;;   REBIRTH_CHECK_LIMIT fallback seconds from early-init (default 60)

(defvar rebirth-check--out (getenv "REBIRTH_CHECK_OUT"))
(defvar rebirth-check--done nil)
(defvar rebirth-check--phase "early-init")
(defvar rebirth-check--t0 (current-time))
(defvar rebirth-check--ts-report nil "alist of tree-sitter verification results")

(defun rebirth-check--verify-treesit ()
  "Install missing grammars (non-interactively) and probe markdown-ts-mode.
Runs inside the check instance, where a blocking prompt would hang the probe,
so grammars are installed directly instead of relying on `treesit-auto-install-grammar' = ask."
  (when (and (fboundp 'treesit-available-p) (treesit-available-p))
    ;; built-in recipes live in the mode files; load them so the recipes are registered
    (require 'markdown-ts-mode)
    (require 'yaml-ts-mode)
    ;; grammar cache is shared with the source rebirth/ through the rsync copy;
    ;; only grammars not shipped there (markdown / markdown-inline) are built here
    (dolist (lang '(markdown markdown-inline yaml moonbit))
      (unless (treesit-language-available-p lang t)
        (condition-case err
            (treesit-install-language-grammar lang)
          (error (push (cons (intern (format "install-error-%s" lang)) err)
                       rebirth-check--ts-report)))))
    (setq rebirth-check--ts-report
          (append
           `((enabled-modes . ,(and (boundp 'treesit-enabled-modes) treesit-enabled-modes))
             (auto-install-grammar . ,(and (boundp 'treesit-auto-install-grammar)
                                           treesit-auto-install-grammar))
             (extra-load-path . ,(and (boundp 'treesit-extra-load-path) treesit-extra-load-path))
             (lang-markdown . ,(treesit-language-available-p 'markdown))
             (lang-markdown-inline . ,(treesit-language-available-p 'markdown-inline))
             (lang-yaml . ,(treesit-language-available-p 'yaml))
             (lang-moonbit . ,(treesit-language-available-p 'moonbit)))
           rebirth-check--ts-report))
    ;; open a .md sample and record what mode / imenu we actually get
    (when-let* ((file (getenv "REBIRTH_CHECK_FILE")))
      (condition-case err
          (when (string-suffix-p ".md" file)
            (with-current-buffer (find-file-noselect file)
              (push (cons 'md-major-mode major-mode) rebirth-check--ts-report)
              (push (cons 'md-imenu-function imenu-create-index-function)
                    rebirth-check--ts-report)
              (when (and (boundp 'imenu-create-index-function)
                         imenu-create-index-function)
                (condition-case nil
                    (let ((index (funcall imenu-create-index-function)))
                      (push (cons 'md-imenu-headings
                                  (seq-take (mapcar #'car index) 5))
                            rebirth-check--ts-report))
                  (error nil))))
            (kill-buffer (get-file-buffer file)))
        (error (push (cons 'md-open-error err) rebirth-check--ts-report))))))

(defun rebirth-check--buffer (name)
  (if-let* ((b (get-buffer name)))
      (with-current-buffer b (buffer-substring-no-properties (point-min) (point-max)))
    ""))

(defun rebirth-check--dump ()
  (unless rebirth-check--done
    (setq rebirth-check--done t)
    (redisplay t)
    (rebirth-check--verify-treesit)
    (let* ((warnings (rebirth-check--buffer "*Warnings*"))
           (backtrace (rebirth-check--buffer "*Backtrace*"))
           (ok (and (eq rebirth-check--phase 'startup-done)
                    (not init-file-had-error)
                    (string-empty-p backtrace))))
      (with-temp-file (expand-file-name "messages.log" rebirth-check--out)
        (dolist (name '("*Messages*" "*Warnings*" "*Compile-Log*" "*Backtrace*"))
          (insert (format "\n===== %s =====\n%s" name (rebirth-check--buffer name)))))
      (with-temp-file (expand-file-name "report.txt" rebirth-check--out)
        (let ((print-length nil) (print-level nil))
          (dolist (kv
                   `((status . ,(if ok (quote OK) (quote NG)))
                     (phase . ,rebirth-check--phase)
                     (elapsed . ,(format "%.2fs" (float-time (time-since rebirth-check--t0))))
                     (emacs-version . ,emacs-version)
                     (window-system . ,window-system)
                     (user-emacs-directory . ,user-emacs-directory)
                     (init-file-had-error . ,init-file-had-error)
                     (has-warnings . ,(not (string-empty-p warnings)))
                     (has-backtrace . ,(not (string-empty-p backtrace)))
                     (my:use-after-init . ,(bound-and-true-p my:use-after-init))
                     (custom-enabled-themes . ,custom-enabled-themes)
                     (frame-font . ,(frame-parameter nil 'font))
                     (frame-size . ,(list (frame-width) (frame-height)
                                          (frame-pixel-width) (frame-pixel-height)))
                     (package-activated-list . ,(bound-and-true-p package-activated-list))
                     (treesit-available . ,(and (fboundp 'treesit-available-p) (treesit-available-p)))
                     (native-comp . ,(and (fboundp 'native-comp-available-p) (native-comp-available-p)))
                     (major-mode . ,major-mode)
                     (buffers . ,(mapcar #'buffer-name (buffer-list)))
                     ,@rebirth-check--ts-report))
            (insert (format "%s: %S\n" (car kv) (cdr kv))))))
      ;; init.el opens the latest ~/memo/memo*.md (private notes).  Swap the
      ;; visible buffer before the screenshot so it never leaks into a shot.
      (when-let* ((file (getenv "REBIRTH_CHECK_FILE")))
        (delete-other-windows)
        (switch-to-buffer (find-file-noselect file))
        (dolist (b (buffer-list))
          (when (and (buffer-file-name b) (not (eq b (current-buffer))))
            (kill-buffer b)))
        (setq buffer-read-only t)
        (redisplay t)
        (sit-for 0.5))
      ;; touched last: bin/check waits for this file
      (with-temp-file (expand-file-name "ready" rebirth-check--out)
        (insert (number-to-string (emacs-pid)) "\n")))))

(when rebirth-check--out
  (make-directory rebirth-check--out t)
  ;; never let the user's daily server be taken over by the probe instance
  (setq server-name (format "rebirth-check-%d" (emacs-pid)))
  (add-hook 'after-init-hook (lambda () (setq rebirth-check--phase 'after-init)))
  (add-hook 'emacs-startup-hook
            (lambda ()
              (setq rebirth-check--phase 'startup-done)
              (run-at-time (string-to-number (or (getenv "REBIRTH_CHECK_WAIT") "3"))
                           nil #'rebirth-check--dump))
            90)
  (run-at-time (string-to-number (or (getenv "REBIRTH_CHECK_LIMIT") "60"))
               nil #'rebirth-check--dump))

;;; probe.el ends here
