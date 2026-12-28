;;; -*- coding: utf-8; lexical-binding: t -*-

(setq debug-on-error t) ;; enable for debugging

(defun current-directory ()
  (if load-file-name
      (file-name-directory load-file-name)
    default-directory))

;; ignore custom-settings.el
(setq custom-file (concat (current-directory) "custom-settings.el"))


;; load individual library
(eval-and-compile
  (defvar my:local-lisp-dir (expand-file-name "lisp" (current-directory))))

(use-package macros :load-path my:local-lisp-dir
  :demand t; 即時ロードしたい
  )
(use-package utils :load-path my:local-lisp-dir
  :demand t; 即時ロードしたい
  )



(use-package emacs ; core settings
  :custom
  ;; --- UI・応答設定 ---
  ;; yes/no を y/n にし、終了時に確認する
  (use-short-answers t)
  (confirm-kill-emacs 'y-or-n-p)
  ;; ビープ音を視覚的な通知（フラッシュ）に変更 [1]
  (visible-bell t)
  ;; キー入力の表示速度、ミニウィンドウの挙動
  (echo-keystrokes 0.2)
  (resize-mini-windows t)

  ;; --- ファイル・補完設定 ---
  (read-file-name-completion-ignore-case t)
  (read-buffer-completion-ignore-case t)

  ;; --- バックアップ・保存設定 ---
  (delete-by-moving-to-trash t)    ; ゴミ箱へ移動
  (make-backup-files nil)          ; バックアップファイルを作らない
  (auto-save-default nil)          ; 自動保存をデフォルトでは無効
  (create-lockfiles nil)           ; ロックファイルを作らない
  (backup-directory-alist '((".*" . "~/.emacs.d/backup")))

  ;; --- 検索・ハイライト設定 ---
  (search-highlight t)
  (query-replace-highlight t)

  :init
  ;; バッファローカルな変数のデフォルト値設定（ロード前に行う）
  (setq-default indent-tabs-mode nil
                tab-width 4
                fill-column 120)

  :config
  ;; --- モードの有効化 ---
  ;; 外部でのファイル変更を自動反映 [3]
  (global-auto-revert-mode t)
  ;; 対応する括弧を表示
  (show-paren-mode 1)
  ;; 選択範囲（マーク）を視覚化
  (transient-mark-mode t)
  ;; 画像ファイルを自動表示
  (auto-image-file-mode t)
  ;; ' " ` などのペアを自動的に挿入する
  (electric-pair-mode t)
  (dolist (chr (mapcar #'string-to-char '("`" "'")))
    (add-to-list 'electric-pair-pairs (cons chr chr))
    )
  (add-to-list 'electric-pair-pairs (cons (string-to-char "{") (string-to-char "}")))
  (add-to-list 'electric-pair-pairs (cons (string-to-char "「") (string-to-char "」")))

  ;; --- Emacs Serverの設定 ---
  (condition-case err
      (progn
        (require 'server)
        (unless (server-running-p)
          (server-start)))
    (error (message "emacsclient load fail"))))



(use-package emacs ; auto-save
  :custom
  (auto-save-visited-interval 0.5)

  :preface
  (defvar my:disable-auto-save-visited-mode-alist nil)

  (defun my:find-file-hook--disable-auto-save ()
    (require 'cl-lib)

    (let ((fname (buffer-file-name)))
      (cl-dolist (arg my:disable-auto-save-visited-mode-alist)
        (cl-destructuring-bind (fn . x) arg
          (when (funcall fn x fname)
            (message "# auto-save-visited-mode is disabled by %s %s" fn x)
            (setq-local auto-save-visited-mode nil)
            (cl-return nil))))))

  :init
  (push `(string-prefix-p . "/tmp") my:disable-auto-save-visited-mode-alist)
  :hook
  (find-file . my:find-file-hook--disable-auto-save)
  :config
  (auto-save-visited-mode t)
  )



(use-package recentf ;; 最近使ったファイル
  :custom
  (recentf-max-saved-items 100)
  (recentf-exclude '("/tmp/" "/ssh:"))
  :config
  (recentf-mode 1))



(use-package elisp-mode
  :preface
  ;; 自作関数はバイトコンパイラの警告を避けるために :preface に記述
  (defun my:elisp-pretty-print-region (beg end)
    (interactive
     (list
      (if (use-region-p) (region-beginning) (point-min))
      (if (use-region-p) (region-end) (point-max))))
    (save-excursion
      (unwind-protect
	      (progn
	        (narrow-to-region beg end)
	        (goto-char (point-min))
	        (while (re-search-forward "[  	]+$" nil t 1)
	          (replace-match ""))
	        (indent-region (point-min) (point-max)))
        (widen))))
  :bind (:map emacs-lisp-mode-map
              ("C-c C-e" . eval-defun)
              ("C-c C-l" . eval-buffer)
              ("C-x C-s" . my:elisp-pretty-print-region))
  :init
  ;; 起動時に反映させたい変数の設定
  (setq initial-major-mode 'emacs-lisp-mode))



(use-package make-mode :defer t
  :config
  ;; auto-save中で定期的にy-or-n-pで尋ねてくるのはうるさすぎるので *Messages* に書くだけにする。元の関数を上書きしている。
  (defun makefile-warn-suspicious-lines ()
    ;; Returning non-nil cancels the save operation
    (if (derived-mode-p 'makefile-mode)
        (save-excursion
	      (goto-char (point-min))
	      (if (re-search-forward "^\\(\t+$\\| +\t\\)" nil t)
	          (message "Suspicious line %d. Save anyway? "
		               (count-lines (point-min) (point)))))))

  (defun makefile-warn-continuations ()
    (if (derived-mode-p 'makefile-mode)
        (save-excursion
	      (goto-char (point-min))
	      (if (re-search-forward "\\\\[ \t]+$" nil t)
	          (message "Suspicious continuation in line %d. Save anyway? "
		               (count-lines (point-min) (point)))))))

  )



;; javascript
(use-package js :defer t
  :mode ("\\.mjs\\'" . js-mode)
  :preface
  ;; バイトコンパイル時の警告を防ぐため、自作関数は :preface に定義
  (defun my:count-chars-of-first-line ()
    (interactive)
    (save-excursion
      (save-restriction
        (goto-char (point-min))
        (let (beg end)
          (beginning-of-line)
          (setq beg (point))
          (end-of-line)
          (setq end (point))
          (when (called-interactively-p 'interactive)
            (message "first chars is %s beg=%s end=%s" (- end beg) beg end))
          (- end beg)))))

  :config
  (defun my:open-with-low-cost-mode--if-huge-first-line ()
    (interactive)
    "先頭行が長過ぎる場合に、論理行での移動を止める"
    (let ((threashold 2000))
      (when (>= (my:count-chars-of-first-line) threashold)
        (fundamental-mode)
        (message "huge first line, so setq-local line-mode-visual nil")
        (setq-local line-move-visual nil)))) ; C-nでの移動は論理行ではなく物理行にする

  (defun my:json-mode-setup ()
    (my:open-with-low-cost-mode--if-huge-first-line)
    (setq js-indent-level 2)
    (electric-pair-mode t)
    )

  :hook
  ;; -hook サフィックスは自動補完されるため省略可能
  (js-json-mode . my:json-mode-setup)
  )



(use-package shell :defer t
  :hook (shell-mode . ansi-color-for-comint-mode-on)
  :init
  ;; M-x で *shell* bufferを開くときにはother windowに開く
  (add-to-list 'display-buffer-alist
               '("\\*shell\\*"
                 (display-buffer-at-bottom)
                 (reusable-window . t))))



(use-package text-mode
  :init
  ;; markdown-ts-modeがない場合はtext-modeに (emacs 31.1以降は組み込みなので通常はmarkdown-ts-mode)
  ;; (markdown-ts-modeはautoloadされていないので自分でautoloadを張る)
  (if (locate-library "markdown-ts-mode")
      (progn
        (autoload 'markdown-ts-mode "markdown-ts-mode" nil t)
        (add-to-list 'auto-mode-alist '("\\.md\\'" . markdown-ts-mode)))
    (add-to-list 'auto-mode-alist '("\\.md\\'" . text-mode))
    )

  :preface
  (defun my:indent-rigitly (n) (interactive "p")
         (setq n (or n 1))
         (if (use-region-p)
             (indent-rigidly
              (save-excursion (goto-char (region-beginning)) (line-beginning-position))
              (save-excursion (goto-char (region-end)) (line-end-position))
              (* n  4))
           (indent-rigidly (line-beginning-position) (line-end-position) (* n  4))))

  (defun my:unindent-rigitly (n) (interactive "p")
         (setq n (or n 1))
         (if (use-region-p)
             (indent-rigidly
              (save-excursion (goto-char (region-beginning)) (line-beginning-position))
              (save-excursion (goto-char (region-end)) (line-end-position))
              (* n  -4))
           (indent-rigidly (line-beginning-position) (line-end-position) (* n  -4))))

  :bind (:map text-mode-map
              ("C-M-i" . dabbrev-expand)
              ("TAB" . my:indent-rigitly)
              ("<tab>" . my:indent-rigitly)
              ("S-TAB" . my:unindent-rigitly)
              ("<backtab>" . my:unindent-rigitly)
              ("<S-iso-lefttab>" . my:unindent-rigitly))
  :hook (text-mode . (lambda ()
                       (setq-local line-spacing 0.05) ;; ちょっと行間を拡げる
                       ))
  )



(use-package interactives :load-path my:local-lisp-dir
  :demand t; 即時ロードしたい
  )



;; タブ移動
(use-package tab-line
  :demand t  ; global-tab-line-mode を即座に有効にするため即時ロード
  :preface
  (defun my:tab-line-tabs-window-buffers ()
    "fileを持つものだけを対象にしたbufferを集める"
    (sort
     (seq-filter
      (lambda (b) (buffer-file-name b))
      (frame-parameter (selected-frame) 'buffer-list))
     (lambda (x y) (string< (buffer-name x) (buffer-name y)))))

  (defun my:other-frame-with-clone-if-needed (arg)
    (interactive "p")
    (when (<= (length (seq-filter #'frame-visible-p (frame-list))) 1)
      (clone-frame (selected-frame))
      )
    (other-frame arg)
    )

  (defun my:tab-line-next-tab ()
    "tab-lineの表示にしたがった場合の次のタブに移動"
    (interactive)
    (require 'cl-lib)
    (funcall my:tab-line-switch-to-buffer-function
             (buffer-name
              (cl-block :b
                (let ((current-buf (current-buffer))
                      (buffers (funcall tab-line-tabs-function))
                      (foundp nil))
                  (cl-dolist (b buffers)
                    (when foundp
                      (cl-return-from :b b))
                    (when (equal current-buf b)
                      (setq foundp t)))
                  (cl-return-from :b (car buffers)))))))

  (defun my:tab-line-prev-tab ()
    "tab-lineの表示にしたがった場合の前のタブに移動"
    (interactive)
    (require 'cl-lib)
    (funcall my:tab-line-switch-to-buffer-function
             (buffer-name
              (cl-block :b
                (let ((current-buf (current-buffer))
                      (buffers (funcall tab-line-tabs-function))
                      (prev-buf nil))
                  (cl-dolist (b buffers)
                    (when (equal current-buf b)
                      (cl-return-from :b
                        (or prev-buf (car (last buffers)))))
                    (setq prev-buf b)))))))

  :bind (("C-c <muhenkan>" . my:tab-line-prev-tab)
         ("C-c C-p"         . my:tab-line-prev-tab)
         ("C-c <henkan>"   . my:tab-line-next-tab)
         ("C-c C-n"         . my:tab-line-next-tab))

  :config
  (global-tab-line-mode t)
  (setq tab-line-tabs-function 'my:tab-line-tabs-window-buffers)
  (setq my:tab-line-switch-to-buffer-function 'switch-to-buffer))



(progn ;; code reading
  (defalias 'browse-github 'my:browse-github)
  (defun browse-github-master () (interactive)
         (browse-github :branch "master"))
  (defun browse-github-main () (interactive)
         (browse-github :branch "main"))
  (defun browse-github-develop () (interactive)
         (browse-github :branch "develop"))
  )

(progn ;; view-mode
  (setq view-read-only t) ;; read-onlyのときにはview-modeで開く
  (with-eval-after-load 'view
    (defun my:dired-current-directory () (interactive)
           (dired (current-directory)))
    (defun my:view-mode-setup ()
      (hl-line-mode 1)

      ;; hjkl
      (define-key view-mode-map (kbd "h") 'backward-char)
      (define-key view-mode-map (kbd "j") 'next-line)
      (define-key view-mode-map (kbd "k") 'previous-line)
      (define-key view-mode-map (kbd "l") 'forward-char)

      ;; page-up/page-down
      (define-key view-mode-map (kbd "J") 'scroll-up)
      (define-key view-mode-map (kbd "K") 'scroll-down)

      ;; todo: next-definition/previous-definition

      ;; directory
      (define-key view-mode-map (kbd "[") 'my:dired-current-directory)
      )
    (defun my:view-mode-cleanup ()
      (hl-line-mode -1))
    (add-hook 'view-mode-on-hook 'my:view-mode-setup)
    (add-hook 'view-mode-off-hook 'my:view-mode-cleanup)
    )

  (with-eval-after-load 'help-mode
    (defun my:help-mode-setup ()
      (define-key help-mode-map (kbd "[") 'help-go-back)
      (define-key help-mode-map (kbd "]") 'help-go-forward)
      )
    (add-hook 'help-mode-hook 'my:help-mode-setup)
    )
  )


(progn ; key-binding
  (defvar my:emacs-home-directory (current-directory))
  (global-set-key (kbd "C-c x") (lambda () (interactive)
                                  (let ((file (concat my:emacs-home-directory "init.el")))
                                    (find-file file))
                                  ))
  ;; other-frame
  (global-set-key (kbd "M-o") 'my:other-frame-with-clone-if-needed)

  ;; find-file
  (global-set-key (kbd "C-x C-f") 'find-file-at-point)
  (global-set-key (kbd "C-x C-a") 'revert-buffer)
  (global-set-key (kbd "C-c C-c") 'side-pocket:toggle-buffer)

  ;; goto
  (global-set-key (kbd "C-x C-l") 'goto-line)
  ;; 標準の設定ではM-g g,  M-g nはnext-error, M-g pはprevious-error

  ;; comment
  (global-set-key (kbd "C-c q") 'comment-region)
  (global-set-key (kbd "C-c Q") 'uncomment-region)

  ;; string edit
  (global-set-key (kbd "C-c d") 'my:delete-something)
  (global-set-key (kbd "C-c e") 'my:enclose-quote)
  (global-set-key (kbd "M-r") 'replace-string)
  (global-set-key (kbd "M-R") 'replace-regexp)

  ;; undo/redo
  (global-set-key (kbd "C-/") 'undo)
  (global-set-key (kbd "C-.") 'undo-redo)

  ;; shell-command-region
  (global-set-key (kbd "M-|") 'my:shell-command-on-region-with-kill-new)

  (progn    ;; ctrl-j map
    (defvar ctrl-j-map (make-keymap))
    (define-key ctrl-j-map "c" (lambda () (interactive) (switch-to-buffer (get-buffer-create "*scratch*"))))
    (define-key ctrl-j-map "n" 'my:tab-line-next-tab)
    (define-key ctrl-j-map (kbd "C-n") 'my:tab-line-next-tab)
    (define-key ctrl-j-map "p" 'my:tab-line-prev-tab)
    (define-key ctrl-j-map (kbd "C-p") 'my:tab-line-prev-tab)

    (define-key ctrl-j-map (kbd "C-j") 'dabbrev-expand)

    (define-key ctrl-j-map (kbd "S") 'my:shell-with-current-directory)

    ;; activate ctr-j map
    (global-set-key (kbd "C-j") ctrl-j-map)

    (defun my:view-mode-setup--activate-ctrl-j-map ()
      (define-key view-mode-map (kbd "C-j") ctrl-j-map))
    (add-hook 'view-mode-on-hook 'my:view-mode-setup--activate-ctrl-j-map)
    )

  ;; remember
  (global-set-key (kbd "C-c r") 'remember)
  (global-set-key (kbd "C-c C-r") 'remember)

  (progn   ;; dired
    (defun my:dired-down-directory-or-display-file ()
      (interactive)
      (let ((fpath (dired-get-file-for-visit)))
        (cond ((file-directory-p fpath) (call-interactively 'dired-find-file))
              (t (call-interactively 'dired-display-file)))
        ))


    (defun my:dired-beginning-of-buffer-or-other-window ()
      (interactive)
      (cond ((one-window-p)
             (beginning-of-buffer)
             (dired-next-line 1))
            (t
             (beginning-of-buffer-other-window 1)))
      )

    (defun my:dired-end-of-buffer-or-other-window ()
      (interactive)
      (cond ((one-window-p)
             (end-of-buffer)
             (dired-next-line -1)
             )
            (t
             (end-of-buffer-other-window 1)
             ))
      )


    (defun my:dired-mode-setup ()
      ;; up/down
      (define-key dired-mode-map (kbd "[") 'dired-up-directory)
      (define-key dired-mode-map (kbd "]") 'my:dired-down-directory-or-display-file)

      ;; scroll-up/scroll-down other-window
      (define-key dired-mode-map (kbd "M-n") 'scroll-other-window)
      (define-key dired-mode-map (kbd "M-p") 'scroll-other-window-down)
      (define-key dired-mode-map (kbd "M-<") 'my:dired-beginning-of-buffer-or-other-window)
      (define-key dired-mode-map (kbd "M->") 'my:dired-end-of-buffer-or-other-window)
      )
    (add-hook 'dired-mode-hook 'my:dired-mode-setup)
    )

  (progn ;; windowsのWSL上で半角/全角キーを入力すると連続してタイプされるの抑制したい
    (global-set-key (kbd "<zenkaku-hankaku>") 'ignore)
    (global-set-key (kbd "C-<zenkaku-hankaku>") 'ignore)
    )
  )


(defun my:setup-mozc ()
  "mozc.el があれば japanese-mozc を既定の input method にする。なければ何もしない。
need: mozc_emacs_helper (emacs-mozc-bin) と deb から取り出した mozc.el。
      emacs-mozc パッケージ自体は apt 版 emacs を依存で引き込むため入れない。
      取り出しは tools/mozc-el-setup が行う。"
  (dolist (dir '("~/.local/share/emacs/site-lisp/mozc"
                 "/usr/share/emacs/site-lisp/mozc"))
    (when (file-directory-p dir)
      (add-to-list 'load-path dir)))
  (when (locate-library "mozc")
    (require 'mozc)
    (setq default-input-method "japanese-mozc") ; C-\ でトグル
    ;; 候補表示: 'echo-area (既定) / 'overlay / 'popup / 'posframe
    ;; posframe は derui/mozc-posframe (site-lisp に配置) + posframe.el が必要。
    ;; GUI 専用なので display-graphic-p を確認してから有効化する。
    ;; (setq mozc-candidate-style 'overlay)
    (when (and (display-graphic-p)
               (locate-library "posframe")
               (require 'mozc-posframe nil t))
      (mozc-posframe-initialize) ; dispatch-table に 'posframe を登録 (GUI のみ)
      (setq mozc-candidate-style 'posframe))
    ;; minibuffer では input method を無効にしておく
    (add-hook 'minibuffer-setup-hook 'deactivate-input-method)
    ;; desync 対策:
    ;; mode-line の [Mozc] は current-input-method 側の表示。トグルの取りこぼし等で
    ;; mozc-mode だけが ON に残ると「見た目は OFF なのに全角入力される」状態になる。
    ;; input-method が OFF になったら mozc-mode も確実に OFF にする。
    (advice-add 'deactivate-input-method :after
                (lambda () (when (bound-and-true-p mozc-mode) (mozc-mode nil))))
    t))

(defun my:mozc-reset ()
  "mozc の desync から復帰する緊急リセット。
mozc-mode はバッファローカルなので、全バッファを走査して強制 OFF にする。
session を掃除し、helper プロセスも殺す (次回入力時に自動再起動される)。

desync 中は M-x すら mozc に吸われて入力できないので、外部からは
  emacsclient --eval '(my:mozc-reset)'
として呼ぶ。"
  (interactive)
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (bound-and-true-p mozc-mode) (mozc-abort))
      (when (fboundp 'mozc-clean-up-changes-on-buffer)
        (ignore-errors (mozc-clean-up-changes-on-buffer)))))
  (when (boundp 'mozc-helper-process)
    (let ((proc mozc-helper-process))
      (when (processp proc) (kill-process proc))))
  (message "mozc reset"))

;; after initialize
(defun my:after-initialize--mac ()
  ;; remember
  (eval-after-load 'remember (setq remember-data-file "~//memo/notes"))

  ;; mozc
  (my:setup-mozc)

  ;; open memo*.md
  (let* ((cmd "ls -t ~/memo/memo*.md | head -n 1")
         (memo-file (replace-regexp-in-string "\n" ""  (shell-command-to-string cmd))))
    (find-file memo-file))
  )


(defun my:after-initialize--windows ()
  ;; remember
  (eval-after-load 'remember (setq remember-data-file "~/memo/notes"))

  ;; mozc
  (my:setup-mozc)

  ;; key binding (JISキーボードの無変換/変換キー)
  (global-set-key (kbd "<muhenkan>") 'delete-backward-char)
  (global-set-key (kbd "<henkan>")  'newline)

  ;; open memo*.txt
  (let* ((cmd "ls -t ~/memo/memo*.md | head -n 1")
         (memo-file (replace-regexp-in-string "\n" ""  (shell-command-to-string cmd))))
    (and (file-exists-p memo-file) (find-file memo-file)))
  )

;; 手抜きで "*Compile-Log*" bufferを閉じる (delete-backward-charが使われてるらしい)
(add-to-list 'display-buffer-alist
             '("^\\*Compile-Log\\*"
               (display-buffer-below-selected)
               (window-height . 0.3)
               (side . bottom)
               (inhibit-same-window . t)
               (body-function . (lambda (w)
                                  (run-at-time 3 nil 'delete-window w)))))

(load custom-file)

;;----------------------------------------
;; init after
;;----------------------------------------
;; memo*.md を開く前に読み込んでおく。後から読むと memo buffer には markdown-ts-mode の
;; optional 機能の無効化や visual-line-mode が適用されない (mode 初期化済みのため)
(defvar my:use-after-init nil "これが有効なときにはサードパーティのコードを有効にする。通常はcustom-settings.elで設定される")
(when my:use-after-init
  (load-file (concat (current-directory) "after-init.el")))

;; after initialize settings
(pcase system-type
  ('darwin
   (global-set-key (kbd "s-P") 'execute-extended-command) ;; for vscode user
   (my:after-initialize--mac))
  ('gnu/linux ; wsl
   (my:after-initialize--windows))
  (typ (message "the after initialize setting is not found in system-type='%S" typ))
  )

(setq debug-on-error nil)  ;; disable in daily life
