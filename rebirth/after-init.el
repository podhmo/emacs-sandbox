;;; -*- coding: utf-8; lexical-binding: t -*-

(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/"))
(package-initialize)


;; nixでインストールしたEmacsをFinderから起動した場合にPATHなどが引き継がれないので`executable-find'などが失敗する。 `open -a emacs`などで開けば解決するが不便。
;; 動作確認 ↓ で C-x C-e
;; (getenv "PATH")
;; exec-path
;; (executable-find "ghq")
(use-package exec-path-from-shell
  :ensure t
  :if (memq window-system '(mac ns))
  :config
  ;; .zprofile や .zshrc から引き継ぎたい環境変数を指定
  ;; NIX_SSL_CERT_FILE なども入れておくと、Emacs 内での HTTPS 通信エラーを防げます
  (setq exec-path-from-shell-variables '("PATH" "MANPATH" "NIX_SSL_CERT_FILE"))
  (exec-path-from-shell-initialize)
  )


(use-package writeroom-mode ; zen-mode in vscode
  :ensure t)


(use-package markdown-ts-mode
  :ensure nil  ; emacs 31.1 builtin
  ;; 組み込み markdown-ts-mode がない emacs では init.el 側の fallback (text-mode) に任せる
  :if (locate-library "markdown-ts-mode")
  :mode ("\\.md\\'" . markdown-ts-mode)
  :init
  ;; 初回のファイルオープン時に mode 初期化へ確実に効かせるため :init で設定する
  ;; 簡易化方針: optional な拡張機能は無効化し、highlight + imenu 中心で使う
  (setq markdown-ts-menu-bar-show nil
        markdown-ts-fontify-code-blocks-natively nil
        markdown-ts-enable-code-block-context-mode nil
        markdown-ts-enable-table-mode nil
        markdown-ts-inline-images nil
        markdown-ts-hide-markup nil)

  :bind (:map markdown-ts-mode-map
              ("C-c <henkan>" . my:tab-line-next-tab)
              ("C-c <muhenkan>" . my:tab-line-prev-tab)
              ("C-c C-p" . my:tab-line-prev-tab)
              ("C-c C-n" . my:tab-line-next-tab)

              ;; indent/unindentのtoggleだけで十分 (markdown-ts-mode の TAB は outline-cycle だが潰す)
              ("TAB" . my:indent-rigitly)
              ("<tab>" . my:indent-rigitly)
              ("S-TAB" . my:unindent-rigitly)
              ("<backtab>" . my:unindent-rigitly)
              ("S-<tab>" . my:unindent-rigitly)
              ("<S-iso-lefttab>" . my:unindent-rigitly)

              ("C-c c" . side-pocket:toggle-buffer)
              )

  :hook (markdown-ts-mode . my:markdown-ts-setup)

  :config
  (defun my:markdown-ts-setup ()
    (visual-line-mode)
    ;; markdown-ts-mode は outline-minor-mode-cycle を t にする。
    ;; minor mode の keymap は major mode より優先されるので、見出し行で TAB/backtab を押すと
    ;; my:indent-rigitly ではなく outline の折りたたみが実行されてしまう。buffer local に無効化する
    ;; (outline-minor-mode 自体は残るので見出し移動や明示的な折りたたみは使える)
    (when (boundp 'outline-minor-mode-cycle)
      (setq-local outline-minor-mode-cycle nil))
    ))


;; go-mode (外部パッケージ) が入っていればそちらを、なければ組み込みの go-ts-mode を使う
;; go-ts-mode は grammar 未導入でも autoload されているので revert-buffer 等で file-missing にならない
;; (go-mode を使う場合でも treesit-enabled-modes に go-ts-mode は入れない。remap で go-ts-mode に
;;  上書きされて go-mode が選べなくなるため)
(if (locate-library "go-mode")
    (add-to-list 'auto-mode-alist '("\\.go\\'" . go-mode))
  (add-to-list 'auto-mode-alist '("\\.go\\'" . go-ts-mode)))

;;----------------------------------------
;; tree-sitter (emacs 31.1 標準の仕組みに寄せる)
;; see: https://s.conao3.com/blog/2026/64079b
;;----------------------------------------
;; treesit-enabled-modes は :set 関数付きの custom variable なので setq ではなく setopt を使う
;; grammar の導入は Emacs の自動導入に任せる (nix では供給しない)
(require 'treesit)
(setopt treesit-enabled-modes
        '(yaml-ts-mode json-ts-mode python-ts-mode bash-ts-mode))
;; 未導入 grammar の言語を開いたときに確認してからビルド導入する
(setopt treesit-auto-install-grammar 'ask)


(use-package moonbit-mode
  :vc (:url "https://github.com/podhmo/moonbit-mode" :rev "af3f66714d0d525055d5becfc827f9a53ab96d27")
  :ensure t
  :init
  ;; 組み込み recipe がない言語だけ自分で追加する (commit pin する)
  (add-to-list 'treesit-language-source-alist
               '(moonbit "https://github.com/moonbitlang/tree-sitter-moonbit"
                         :commit "6cf40c415f7627c118c5f3735175d00aa2fb59aa"))

  :hook (moonbit-mode . my:moonbit-setup)
  :bind (:map moonbit-mode-map
              ("C-x C-s" . moonbit-format-buffer))
  :config
  (defun my:moonbit-setup ()
    (flymake-mode t)
    (eldoc-mode t)
    )
  )


(use-package yaml-ts-mode
  :mode (("\\.ya?ml$" . yaml-ts-mode))
)

;; ===============================================
;; 現代的なミニバッファ補完環境（Vertico + Consult + Marginalia + Orderless）
;; ===============================================

(use-package vertico
  :ensure t
  :demand t                          ; 即時ロード（必須）
  :custom
  (vertico-count 15)                 ; 表示する候補数
  (vertico-cycle t)                  ; 最後の候補から最初に戻る（循環）
  (vertico-resize nil)               ; ミニバッファの高さを自動調整しない
  :init
  (vertico-mode 1)

  :bind (:map vertico-map
              ("C-f" . vertico-exit)           ; 確定して退出
              ("RET" . vertico-exit)
              ("TAB" . vertico-insert)))       ; 部分挿入（便利）

;; 補完履歴を保存・ソート（Verticoが履歴順で並べ替えるようになる）
(use-package savehist
  :ensure t
  :init
  (savehist-mode 1))

;; Marginalia：候補の横に便利な注釈（ファイル種別、ドキュメント、キーなど）を表示
(use-package marginalia
  :ensure t
  :after vertico
  :custom
  (marginalia-align 'right)          ; 注釈を右寄せ（見やすい）
  :init
  (marginalia-mode 1)

  :bind (:map minibuffer-local-map
              ("M-A" . marginalia-cycle)))   ; 注釈の種類を切り替え

;; Orderless：スペース区切りで「どの順番でも」マッチする強力な補完スタイル
(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic))          ; orderlessを最優先
  (completion-category-defaults nil)
  (completion-category-overrides
   '((file (styles partial-completion))           ; ファイル補完は部分一致も併用
     (buffer (styles orderless))))
  ;; 必要に応じて追加（Consult Wiki推奨）
  ;; (orderless-style-dispatchers '(+orderless-consult-dispatch orderless-affix-dispatch))
  ;; (orderless-component-separator #'orderless-escapable-split-on-space)
  )

;; Consult：超高機能な補完コマンド群（find-file、grep、ripgrep、imenu、buffer切り替えなど）
;; TODO: まだ真面目に調整をしていない。
(use-package consult
  :ensure t
  :after (vertico orderless)
  :bind (
         ("C-x b"   . consult-buffer)          ; バッファ切り替え（最近使った順＋プレビュー）
         ("C-x 4 b" . consult-buffer-other-window)
         ("C-x 5 b" . consult-buffer-other-frame)
         ("C-x p b" . consult-project-buffer)  ; プロジェクト内バッファ

         ("M-g g"   . consult-goto-line)       ; 行ジャンプ（プレビュー付き）
         ("M-g M-g" . consult-goto-line)
         ("M-g o"   . consult-outline)         ; アウトライン
         ("M-g i"   . consult-imenu)           ; imenu（関数/変数一覧）
         ("M-g I"   . consult-imenu-multi)
         ("M-g f" . my:consult-git-ls-files)
         ("M-g l" . my:consult-ghq-list)

         ("M-s d"   . consult-find)            ; ファイル検索（fd/find）
         ("M-s D"   . consult-locate)
         ("M-s g"   . consult-grep)            ; rg/grep（プロジェクト全体）
         ("M-s G"   . consult-git-grep)
         ("M-s r"   . consult-ripgrep)         ; ripgrep（超高速・おすすめ）
         ("M-s l"   . consult-line)            ; 現在のバッファ内検索（ライブプレビュー）
         ("M-s L"   . consult-line-multi)

         ("M-y"     . consult-yank-pop)        ; kill-ringをプレビュー付きで貼り付け
         ("C-x C-r" . consult-recent-file)     ; 最近開いたファイル

         :map isearch-mode-map
         ("M-s l" . consult-line))             ; isearch中にもconsult-line

  :custom
  (consult-preview-key '(:debounce 0.2 any))  ; プレビューを少し遅延（軽くする）
  (consult-narrow-key "<")                    ; 候補をタイプで絞り込み（例: <b でbufferのみ）
  :config
  ;; 必要に応じて追加設定
  (setq consult-project-root-function #'consult--default-project--root) ; project.el連携

  (defun my:consult-git-ls-files ()
    "プロジェクト内のファイルを `git ls-files` で一覧表示（project-current対応）。
Gitリポジトリでなければメッセージを表示。"
    (interactive)
    (let* ((proj (project-current t))  ; t = プロジェクトがなければプロンプトで選択
           (root (and proj (project-root proj)))
           (default-directory (or root default-directory)))

      (if (not (vc-git-root default-directory))
          (message "Not inside a Git repository. (project root: %s)"
                   (or root default-directory))
        ;; Gitリポジトリ内なら git ls-files を実行
        (let* ((cmd "git ls-files -z --full-name --")
               (cands (split-string (shell-command-to-string cmd) "\0" t)))
          (find-file
           (consult--read cands
                          :prompt "Git Files: "
                          :sort nil               ; git ls-files の順序を維持
                          :require-match t
                          :category 'file
                          :state (consult--file-preview)
                          :history 'file-name-history
                          :add-history (thing-at-point 'filename)))))))

  (defun my:consult-ghq-list ()
    "ghq で管理しているリポジトリ一覧を表示してディレクトリを選択。
選択したら `dired` で開く。"
    (interactive)
    (let* ((cmd "ghq list -p")
           (cands (split-string (shell-command-to-string cmd) "\n" t))
           (default-directory (or (car cands) default-directory)))  ; 念のため

      (if (null cands)
          (message "ghq リポジトリが見つかりませんでした。")
        (let ((selected (consult--read cands
                                       :prompt "ghq Repos: "
                                       :sort nil          ; ghqの出力順を維持
                                       :require-match t
                                       :category 'file
                                       :state (consult--file-preview)
                                       :history 'file-name-history
                                       :add-history (thing-at-point 'filename))))
          (when selected
            (dired selected))))))
  )
