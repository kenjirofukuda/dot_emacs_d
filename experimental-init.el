;;; init.el --- Initialization. -*- lexical-binding: t; -*-
;;; Commentary:
;;
;; Emacs 27+ introduces init.el, which is run before init.el,
;; before package and UI initialization happens.
;;
;;; Code:
(with-current-buffer "*scratch*"
  (insert ";;; loading Experimental init.el\n")
  (insert ";;; Emacs " emacs-version "\n")
  (insert "\n")
  (insert "\n"))
(setq gc-cons-threshold 200000000)
(setq read-process-output-max (* 10 1024 1024)) ;; 8mb
;; 個別の拡張を配下のlispフォルダに入れている
(when (file-directory-p "~/.emacs.d/lisp")
  (push (expand-file-name "~/.emacs.d/lisp") load-path))

;; GUID: kf550c3e-8f5a-496a-b2c4-a3d1f5b6c8f4
;; ========================================================================
;; 私設カスタムコマンド（kf-command）の必要時自動ロード（autoload）構成
;; ========================================================================
;; 1. 主要な関数の autoload 登録（フォント判定関数をここに追加し、UI初期化時のクラッシュを防ぎます）
(autoload 'kf:font-family-installed-p "kf-command" "Check if font family is installed." nil)
(autoload 'kf:quit-emacs "kf-command" "Custom synchronized exit sequence." t)
(autoload 'kf:close-saved-buffers "kf-command" "Close unmodified file buffers." t)
(autoload 'kf:close-dired-buffers "kf-command" "Close all active dired buffers." t)
(autoload 'kf:locate "kf-command" "Async fast file search via locate." t)
(autoload 'kf:updatedb "kf-command" "Async update locate database." t)
(autoload 'kf:open-file-thing "kf-command" "Open file or URL at point." t)

;; 2. キーバインドの静的確定
(global-set-key (kbd "\C-c <f3>") 'kf:open-file-thing)

(autoload 'kf:sync-org-to-ai-context-on-save "kf-command" "Sync Org file to ai-context on save." t)

;; 自動ロードされないので強制ロードに変更
(require 'cgpl-mode)
;; GUID: cg770d3e-9f1b-4d6a-8c2e-e3d4f5b6c8f5
;; ========================================================================
;; Calma GPLIIモードの遅延評価（autoload）構成
;; ========================================================================
;; cgpl-mode.el 自体に内蔵されている autoload マジックを活用します。

;; 拡張子 .GS のファイルを検知するための定義（これ自体が遅延ロードのフックになります）
(add-to-list 'auto-mode-alist '("\\.GS\\'" . cgpl-mode))

;; 実際に .GS ファイルが開かれて cgpl-mode がロードされた「後」に設定を適用
(with-eval-after-load 'cgpl-mode
  (setq cgpl-tab-width 2))

(setq inhibit-startup-message t)

(scroll-bar-mode -1)        ; Disable visible scrollbar
(tool-bar-mode -1)          ; Disable the toolbar
(tooltip-mode -1)           ; Disable tooltips
(set-fringe-mode 10)        ; Give some breathing room

(menu-bar-mode -1)            ; Disable the menu bar

;; Set up the visible bell
(setq visible-bell t)

(column-number-mode)
(global-display-line-numbers-mode -1)

;; 【追記】ネイティブコンパイルの警告バッファを自動ポップアップさせない（無音化）
(setq native-comp-async-report-warnings-errors 'silent)
(setq warning-minimum-level :error)

;; GUID: eol202612-prefer-lf-unix-everywhere
;; ========================================================================
;; 改行コード（LF / unix）の完全統一：Tangle出力・新規バッファ・*scratch* 対策
;; ========================================================================
(defun kf:setup-prefer-lf-coding-system ()
  "Windows環境を含め、既存ファイルがCRLFでない限り、新規ファイル・Tangle出力・*scratch* の改行コードを常に LF (utf-8-unix) に固定します。"
  (message "[GUID: kf:setup-prefer-lf-coding-system-v20261231]")

  ;; 1. 新規作成ファイル・プロセス入出力・デフォルトエンコーディングの優先順位を UTF-8 (LF) に固定
  (prefer-coding-system 'utf-8-unix)
  (set-default-coding-systems 'utf-8-unix)
  (setq-default buffer-file-coding-system 'utf-8-unix)

  ;; 2. *scratch* バッファの改行コードを即座に LF (utf-8-unix) に変更
  (when (get-buffer "*scratch*")
    (with-current-buffer "*scratch*"
      (set-buffer-file-coding-system 'utf-8-unix t)))

  ;; 3. org-babel-tangle でファイル書き出しを行う際、常に LF (utf-8-unix) で保存させるアドバイス
  (with-eval-after-load 'ob-tangle
    (defun kf:org-babel-tangle-force-lf-advice (orig-fun &rest args)
      (let ((coding-system-for-write 'utf-8-unix))
        (apply orig-fun args)))
    (advice-add 'org-babel-tangle :around #'kf:org-babel-tangle-force-lf-advice)))

(kf:setup-prefer-lf-coding-system)

;; =====================================================================
;; 一時ファイル（バックアップ・自動保存・ロック）の出力先をシステム固有のテンポラリに退避
;; =====================================================================

;; 1. システムに応じた一時ディレクトリの定義
;; Windows (system-type が 'windows-nt) の場合は環境変数 TEMP、それ以外（Linux等）は /tmp/ を使用
(setq my-temporary-dir
      (if (eq system-type 'windows-nt)
          (file-name-as-directory (getenv "TEMP"))
        "/tmp/emacs-temporary/"))

;; ディレクトリが存在しない場合は自動作成
(unless (file-exists-p my-temporary-dir)
  (make-directory my-temporary-dir t))

;; 2. バックアップファイル（ファイル名~）の退避設定
(setq backup-directory-alist `(("." . ,my-temporary-dir)))
(setq backup-by-copying t)    ; 元ファイルをコピーしてバックアップを作る（マウント時の安全対策）

;; 3. 自動保存ファイル（#ファイル名#）の退避設定
(setq auto-save-file-name-transforms `((".*" ,my-temporary-dir t)))

;; 4. ロックファイル（.#ファイル名）の生成自体を抑制する設定
;; ※ rclone マウント上での頻繁なI/O競合を回避するため、ロックファイル機能を無効化します
(setq create-lockfiles nil)


;; パッケージアーカイブ
(setq gnutls-algorithm-priority "NORMAL:-VERS-TLS1.3")

;; straight.el を use-package に統合する設定
(setq straight-use-package-by-default t)

;; --- ここで先に straight.el をブートストラップ（初期化）する ---
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name
        "straight/repos/straight.el/bootstrap.el"
        (or (bound-and-true-p straight-base-dir)
            user-emacs-directory)))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

;; ========================================================================
;; 【最重要】Emacs 30 内蔵の「project.el」を最優先ロックし、外部ビルドを完全禁止する
;; ========================================================================
;; straight.el が他のパッケージの依存関係を解決する際、外部の project.el を
;; ネットから落としてきて衝突させるのを物理的に完全にブロックします。
(straight-register-package
 '(project :type built-in))


;; straightの初期化が終わったので、安全にuse-packageが使える
(use-package auto-package-update
  :custom
  (auto-package-update-interval 7)
  (auto-package-update-prompt-before-update t)
  (auto-package-update-hide-results t)
  :config
  (auto-package-update-maybe)
  (auto-package-update-at-time "20:00"))

;; Editor Config
;; https://editorconfig.org/
(use-package editorconfig

  :config
  (editorconfig-mode 1)
  ;; 【追加】Org-modeのソースブロック（Babel）内にも、親ファイルの .editorconfig を強制適用する
  (add-hook 'org-src-mode-hook #'editorconfig-apply)
)

;; より本物に近いターミナルエミュレータ
(use-package vterm
  :unless (eq system-type 'windows-nt)
  )

;; 基本関数
(defun replace-in-string (what with in)
  (replace-regexp-in-string (regexp-quote what) with in nil 'literal))

(defun safe-system-type-string ()
  (replace-in-string "/" "_" (prin1-to-string system-type)))

(defun safe-host-name-string ()
  (replace-in-string "/" "_" (downcase (system-name))))

(defun sys-base-name (prefix suffix)
  (concat prefix "-" (safe-system-type-string) suffix ))

(defun host-base-name (prefix suffix)
  (concat prefix "-" (safe-host-name-string) suffix ))

;; 外部プロセス更新ファイルのバッファ同期
(setq make-backup-files nil)
;; https://takaxp.github.io/init.html#orgc2257142
(when (require 'auto-save-buffers nil t)

  (defun my-ox-hugo-auto-saving-p ()
    (when (eq major-mode 'org-mode)
      (or (bound-and-true-p org-capture-mode) ;; when activating org-capture
          (and (fboundp 'org-entry-get)
               (equal "" (org-entry-get (point) "EXPORT_FILE_NAME"))))))

  (defun my-auto-save-buffers ()
    (cond ((memq major-mode '(undo-tree-visualizer-mode diff-mode)) nil)
          ((string-match "Org Src" (buffer-name)) nil)
          ((let ((pt (point)))
             (and (string-match ".gpg" (buffer-name))
                  (not (eq pt 1))
                  (string-match (buffer-substring (- pt 1) pt) " "))) nil) ;; .gpg で半角スペースの後ろのブリッツでは自動保存しない．FIXME 半角スペース+行末
          ((my-ox-hugo-auto-saving-p) nil)
          (t
           (auto-save-buffers))))

  (run-with-idle-timer 1.6 t #'my-auto-save-buffers))

(unless noninteractive
  (global-auto-revert-mode 1)
  ;; revert されるのが org バッファのとき，自動的にドロワをたたむ
  ;; カーソルが (point-max) に移動してしまう場合は非推奨
  (with-eval-after-load "org"
    (defun my-org-hide-drawers-all ()
      (when (eq major-mode 'org-mode)
        (org-cycle-hide-drawers 'all)))
    (add-hook 'after-revert-hook 'my-org-hide-drawers-all)))

;; 最近訪れたファイル対応
(defun recentf-base-name ()
  (host-base-name "recentf" ".dat"))

(defun recentf-file-name ()
  (expand-file-name (locate-user-emacs-file (recentf-base-name))))

(setq recentf-save-file (recentf-file-name))

(recentf-mode 1)
(setq recentf-max-menu-items 25)
(setq recentf-max-saved-items 25)
(global-set-key "\C-x\ \C-r" 'recentf-open-files)

(defun options-base-name ()
  (sys-base-name "options-experimental" ".el"))

(defun options-file-name ()
  (expand-file-name (locate-user-emacs-file (options-base-name))))

;; 拡張選択範囲
(use-package expand-region
  )
(global-set-key (kbd "C-q") 'er/expand-region)

;; コード補完
(use-package company
  )

;; ミニバッファーの改善
;; https://github.com/minad/vertico
(use-package vertico

  :config
  (setq vertico-cycle t)
  (setq vertico-resize nil)
  (vertico-mode 1))

;; https://github.com/minad/marginalia
(use-package marginalia

  :config
  (marginalia-mode 1))

;; Example configuration for Consult
(use-package consult

  ;; Replace bindings. Lazily loaded by `use-package'.
  :bind (;; C-c bindings in `mode-specific-map'
         ("C-c M-x" . consult-mode-command)
         ("C-c h" . consult-history)
         ("C-c k" . consult-kmacro)
         ("C-c m" . consult-man)
         ("C-c i" . consult-info)
         ([remap Info-search] . consult-info)
         ;; C-x bindings in `ctl-x-map'
         ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
         ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
         ("C-x t b" . consult-buffer-other-tab)    ;; orig. switch-to-buffer-other-tab
         ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
         ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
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
         ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ;; M-s bindings in `search-map'
         ("M-s d" . consult-find)                  ;; Alternative: consult-fd
         ("M-s c" . consult-locate)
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

  ;; The :init configuration is always executed (Not lazy)
  :init

  ;; Optionally configure the register formatting. This improves the register
  ;; preview for `consult-register', `consult-register-load',
  ;; `consult-register-store' and the Emacs built-ins.
  (setq register-preview-delay 0.5
        register-preview-function #'consult-register-format)

  ;; Optionally tweak the register preview window.
  ;; This adds thin lines, sorting and hides the mode line of the window.
  (advice-add #'register-preview :override #'consult-register-window)

  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  ;; Configure other variables and modes in the :config section,
  ;; after lazily loading the package.
  :config

  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  ;; (setq consult-preview-key "M-.")
  ;; (setq consult-preview-key '("S-<down>" "S-<up>"))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep
   consult-bookmark consult-recent-file consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   ;; :preview-key "M-."
   :preview-key '(:debounce 0.4 any))

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setq consult-narrow-key "<") ;; "C-+"

  ;; Optionally make narrowing help available in the minibuffer.
  ;; You may want to use `embark-prefix-help-command' or which-key instead.
  ;; (keymap-set consult-narrow-map (concat consult-narrow-key " ?") #'consult-narrow-help)


  ;; Consult でジャンプした先が折りたたまれていた場合に自動展開する関数
  (defun my/consult-reveal-org-on-jump ()
    (when (derived-mode-p 'org-mode)
      (org-reveal)))

  ;; ジャンプ系コマンドの実行後フックに登録
  (add-hook 'consult-after-jump-hook #'my/consult-reveal-org-on-jump)
  (add-hook 'consult-preview-at-point-mode-hook #'my/consult-reveal-org-on-jump)
  )

;; https://github.com/oantolin/embark/
(use-package embark


  :bind
  (("C-." . embark-act)         ;; pick some comfortable binding
   ("C-;" . embark-dwim)        ;; good alternative: M-.
   ("C-h B" . embark-bindings)) ;; alternative for `describe-bindings'

  :init

  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)

  ;; Show the Embark target at point via Eldoc. You may adjust the
  ;; Eldoc strategy, if you want to see the documentation from
  ;; multiple providers. Beware that using this can be a little
  ;; jarring since the message shown in the minibuffer can be more
  ;; than one line, causing the modeline to move up and down:

  ;; (add-hook 'eldoc-documentation-functions #'embark-eldoc-first-target)
  ;; (setq eldoc-documentation-strategy #'eldoc-documentation-compose-eagerly)

  :config

  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

;; Consult users will also want the embark-consult package.
(use-package embark-consult
   ; only need to install it, embark loads it after consult if found
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

;; https://github.com/minad/corfu
(use-package corfu
  ;; Optional customizations
  ;; :custom
  ;; (corfu-cycle t)                ;; Enable cycling for `corfu-next/previous'
  ;; (corfu-auto t)                 ;; Enable auto completion
  ;; (corfu-quit-at-boundary nil)   ;; Never quit at completion boundary
  ;; (corfu-quit-no-match nil)      ;; Never quit, even if there is no match
  ;; (corfu-preview-current nil)    ;; Disable current candidate preview
  ;; (corfu-preselect 'prompt)      ;; Preselect the prompt
  ;; (corfu-on-exact-match nil)     ;; Configure handling of exact matches

  ;; Enable Corfu only for certain modes. See also `global-corfu-modes'.
  ;; :hook ((prog-mode . corfu-mode)
  ;;        (shell-mode . corfu-mode)
  ;;        (eshell-mode . corfu-mode))

  ;; Recommended: Enable Corfu globally.  This is recommended since Dabbrev can
  ;; be used globally (M-/).  See also the customization variable
  ;; `global-corfu-modes' to exclude certain modes.
  :init
  (global-corfu-mode))

;; A few more useful configurations...
(use-package emacs
  :custom
  ;; TAB cycle if there are only few candidates
  ;; (completion-cycle-threshold 3)

  ;; Enable indentation+completion using the TAB key.
  ;; `completion-at-point' is often bound to M-TAB.
  (tab-always-indent 'complete)

  ;; Emacs 30 and newer: Disable Ispell completion function.
  ;; Try `cape-dict' as an alternative.
  (text-mode-ispell-word-completion nil)

  ;; Hide commands in M-x which do not apply to the current mode.  Corfu
  ;; commands are hidden, since they are not used via M-x. This setting is
  ;; useful beyond Corfu.
  (read-extended-command-predicate #'command-completion-default-include-p))

;; Magit 設定 (straight.el 向けに最適化)
(use-package magit

  :defer t)

;; https://joppot.info/posts/f3007a42-5ba2-4060-90d4-496697413cf9
(use-package diff-hl

  :init
  (global-diff-hl-mode)
  (add-hook 'dired-mode-hook 'diff-hl-dired-mode)
  (unless (window-system) (diff-hl-margin-mode))
  :custom-face
  (diff-hl-change ((t (:background "#8adf80"))))
  (diff-hl-delete ((t (:background "#ff8f88"))))
  (diff-hl-insert ((t (:background "#bfc9ff"))))
  :config
  (add-hook 'magit-pre-refresh-hook 'diff-hl-magit-pre-refresh)
  (add-hook 'magit-post-refresh-hook 'diff-hl-magit-post-refresh))

;; Lisp ファミリ基本設定
;; paredit フックから org-mode を除外することで、アロー演算子の誤判定を除外する。
(show-paren-mode t)
(use-package paredit

  :commands enable-paredit-mode
  :hook ((emacs-lisp-mode
          )
         . enable-paredit-mode))

(use-package smartparens )
(use-package rainbow-delimiters )

;; emacs lisp
(add-hook 'emacs-lisp-mode-hook 'paredit-mode)
(add-hook 'emacs-lisp-mode-hook 'rainbow-delimiters-mode)
;; (add-hook 'emacs-lisp-mode-hook 'company-mode)
;; (add-hook 'emacs-lisp-mode-hook 'subword-mode)
;; (add-hook 'emacs-lisp-mode-hook 'aggressive-indent-mode)

(eval-after-load 'inferior-emacs-lisp-mode
  '(progn
     (add-hook 'ielm-mode-hook 'paredit-mode)
     (define-key paredit-mode-map (kbd "RET") nil)
     (define-key paredit-mode-map (kbd "C-j") 'paredit-newline)))


(use-package markdown-mode
  :mode ("\\.md\\'" . markdown-mode)
  :init
  (add-hook 'markdown-mode-hook #'turn-off-auto-fill)
  (add-hook 'markdown-mode-hook #'turn-on-visual-line-mode))

(unless (version< emacs-version "29.1")
  (use-package word-wrap-mode
    :hook (visual-line-mode . word-wrap-whitespace-mode)
    :config
    (add-to-list 'word-wrap-whitespace-characters ?\])))

;; (use-package visual-fill-column
;;   :hook (visual-line-mode . visual-fill-column-mode)
;;   :init
;;   (setq visual-line-fringe-indicators '(left-curly-arrow nil))
;;   :config
;;   (setq visual-fill-column-width 120))

(use-package adaptive-wrap
  :hook (visual-line-mode . adaptive-wrap-prefix-mode))

(use-package org-modern
  :if (display-graphic-p)
  :hook ((org-mode . org-modern-mode))
  :bind (:map org-mode-map
	      ("C-c c" . org-toggle-link-display)
	      ("C-c a" . org-modern-mode)))

;; GUID: om202612-org-modern-fold-stars
(with-eval-after-load 'org-modern
  (setq org-modern-fold-stars
        '(("▶" . "▼")
          ("▷" . "▽")
          ("▸" . "▾")
          ("▹" . "▿"))))


(use-package org-journal

  :defer t
  :config
  (setq org-journal-dir "~/Nextcloud/Org/journal/"))

;; GUID: tp202611-org-tempo-yas-fix
(with-eval-after-load 'org
  (message "[GUID: kf:org-tempo-setup-v20261119]")
  (require 'org-tempo)
  ;; Orgバッファ内では yasnippet と org-tempo が衝突しないよう調整
  (add-hook 'org-mode-hook
            (lambda ()
              (add-to-list 'org-tab-first-hook #'yas-expand))))

;; デフォルトのbabelではシェルは禁止されているの使えるようにする
(org-babel-do-load-languages
 'org-babel-load-languages
 (list
  '(shell . t)
  '(ruby . t)
  '(python . t)
  '(lua . t)
  '(lisp . t)
  (cons 'mermaid  (executable-find "mmdc"))
  ))

;; Generated: 2026-10-29T12:15:00Z
;; [GUID: f6c51d9e-8a2b-4d6a-b2c4-e3d1f5b6c8fd]
(defun kf:ensure-image-external-converter ()
  "EmacsがPNGイメージタイプを認識できない場合のフォールバックとして外部コンバータを有効化します。"
  (message "[GUID: kf:ensure-image-external-converter-v20261029-perfect]")
  (setq image-use-external-converter t)
  t)

(kf:ensure-image-external-converter)

;; Generated: 2026-10-29T12:55:00Z
;; [GUID: f8a74b3c-4d5e-6f7a-8b9c-0d1e2f3a4b5c]
(defun kf:org-babel-plantuml-setup ()
  "Java環境由来の汚染ログを自動で切り捨て、純粋なXML構造のみに補正してインライン表示を自動化します。"
  (message "[GUID: kf:org-babel-plantuml-setup-v20261029-trim-perfect]")

  ;; 1. 依存パッケージの確保
  (use-package plantuml-mode
    :straight t
    :defer t)

  ;; 2. Debian 13環境のjarロケーションを設定
  (let ((debian-plantuml-jar "/usr/share/plantuml/plantuml.jar")
        (alternative-jar "/usr/share/chart/plantuml.jar"))
    (setq org-plantuml-jar-path
          (cond ((file-exists-p debian-plantuml-jar) debian-plantuml-jar)
                ((file-exists-p alternative-jar) alternative-jar)
                (t nil))))

  ;; デフォルトヘッダー引数の初期化
  (setq org-babel-default-header-args:plantuml
        '((:results . "file")
          (:exports . "results")))

  ;; 3. Babelバックエンドへ結合
  (with-eval-after-load 'org
    (add-to-list 'org-babel-load-languages '(plantuml . t))
    (org-babel-do-load-languages 'org-babel-load-languages org-babel-load-languages))
  t)

;; 🚨 【鉄壁自動化パッチ】最初の「</svg>」を検知して以降のログを物理的に全消去するアドバイス
(defun kf:org-babel-execute-plantuml-purge-log-advice (orig-fun &rest args)
  "Babel実行直後にファイルを精査し、ユーザーの実証に基づき最初の </svg> までの純粋なデータだけを抽出します。"
  (message "[GUID: kf:org-babel-execute-plantuml-purge-log-advice-v20261029-ironclad]")
  (let ((result (apply orig-fun args)))
    (when (and (stringp result) (file-exists-p result) (string-match-p "\\.svg$" result))
      (with-temp-buffer
        (insert-file-contents result)
        (goto-char (point-min))
        ;; 【rx構文による安全な境界検出】
        ;; 先頭のゴミを無視して、最初の有効な xml宣言 または svgタグ の開始位置（beg）を捉える
        (let ((beg (and (re-search-forward (rx (or "<?xml" "<svg")) nil t) (match-beginning 0)))
              ;; 最初の </svg> の終了位置（end）を確実に捕捉する
              (end (and (goto-char (point-min)) (search-forward "</svg>" nil t) (point))))
          (when (and beg end (< beg end))
            (let ((clean-svg (buffer-substring-no-properties beg end)))
              (erase-buffer)
              (insert clean-svg "\n")
              ;; 完全に正常化したXMLテキストで物理ファイルを静かに上書き
              (write-region (point-min) (point-max) result nil 'silent))))))
    result))

;; ob-plantuml のロード完了時にアドバイスを強制結合
(with-eval-after-load 'ob-plantuml
  (advice-add 'org-babel-execute:plantuml :around #'kf:org-babel-execute-plantuml-purge-log-advice))

(with-eval-after-load 'plantuml-mode
  (setq plantuml-executable-args '("--quiet")))

;; 即時実行して環境を完全自動化へ昇格
(kf:org-babel-plantuml-setup)

(setq browse-url-browser-function 'eww-browse-url)

;; https://systemcrafters.net/emacs-shorts/pomodoro-timer/
(setq org-clock-sound "/usr/share/sounds/sound-icons/xylofon.wav")
;; C-c C-x ;
(org-timer-set-timer 25)

;; キーストローク表示
;; https://github.com/tarsius/keycast
(use-package keycast
  )

(when (window-system)
  ;; 1. デフォルトフォント（半角英数）の設定
  ;; ここにお好みの英数フォント（例: "Courier New", "M+ 1mn" など）を指定します。
  ;; :height の 120 は 12pt を意味します。
  (set-face-attribute 'default nil :family "Iosevka" :height 140)

  ;; 2. 日本語（全角）フォントの個別割り当て
  ;; 変更したい日本語フォントの正確な「フォントファミリー名」を fn に指定してください。
  ;; 例: "M+ 1mn", "Noto Sans Japanese", "Klee One" など
  (let ((fn "Noto Sans JP"))
    (set-fontset-font nil 'japanese-jisx0208 (font-spec :family fn))
    (set-fontset-font nil 'katakana-jisx0201 (font-spec :family fn))
    (set-fontset-font nil 'japanese-jisx0212 (font-spec :family fn))
    (set-fontset-font nil 'japanese-jisx0213-1 (font-spec :family fn))
    (set-fontset-font nil 'japanese-jisx0213-2 (font-spec :family fn)))

  ;; 3. 半角と全角の横幅比率（1:2）を美しく整えるためのスケール調整
  ;; 英数フォントと日本語フォントの組み合わせによって、横幅がズレる場合に比率を調整します。
  ;; 1.0 でピッタリ合わない場合は、0.9 や 1.05 など微調整してください。
  (setq face-font-rescale-alist '((".*M\\+ 1mn.*" . 1.0)
                                  (".*Noto Sans JP.*" . 1.05))))

(use-package flycheck

  :hook ((after-init . global-flycheck-mode)
         ;; Show diagnostics inline, next to the code (Error Lens style)
         (after-init . global-flycheck-annotate-mode))
  :bind (:map flycheck-mode-map
              ("M-n" . flycheck-next-error) ; optional but recommended error navigation
              ("M-p" . flycheck-previous-error))
  :config
  ;; Report Eglot's LSP diagnostics through Flycheck
  (global-flycheck-eglot-mode 1))

; GUID: a5d8c3e2-9f1b-4d6a-8c2e-e3d4f5b6c8e5
;; ========================================================================
;; LSP / LSP-UI / DAP-MODE の完全同期・遅延読み込み一括制御（爆速化対策）
;; ========================================================================
(use-package lsp-mode
  :diminish "LSP"

  ;; commands を明示することで、これらの関数が呼ばれるまでロードを完全にストップします
  :commands (lsp lsp-deferred)
  :hook ((lsp-mode . lsp-diagnostics-mode)
         (lsp-mode . lsp-enable-which-key-integration)
         ((tsx-ts-mode
           typescript-ts-mode
           js-ts-mode
	   php-mode) . lsp-deferred))
  :custom
  (lsp-keymap-prefix "C-c l")           ; Prefix for LSP actions
  (lsp-completion-provider :none)       ; Using Corfu as the provider
  (lsp-diagnostics-provider :flycheck)
  (lsp-session-file (locate-user-emacs-file ".lsp-session"))
  (lsp-log-io nil)                      ; IMPORTANT! Use only for debugging! Drastically affects performance
  (lsp-keep-workspace-alive nil)        ; Close LSP server if all project buffers are closed
  (lsp-idle-delay 0.5)                  ; Debounce timer for `after-change-function'
  ;; core
  (lsp-enable-xref t)                   ; Use xref to find references
  (lsp-auto-configure t)                ; Used to decide between current active servers
  (lsp-eldoc-enable-hover t)            ; Display signature information in the echo area
  (lsp-enable-dap-auto-configure t)     ; Debug support
  (lsp-enable-file-watchers nil)
  (lsp-enable-folding nil)              ; I disable folding since I use origami
  (lsp-enable-imenu t)
  (lsp-enable-indentation nil)          ; I use prettier
  (lsp-enable-links nil)                ; No need since we have `browse-url'
  (lsp-enable-on-type-formatting nil)   ; Prettier handles this
  (lsp-enable-suggest-server-download t) ; Useful prompt to download LSP providers
  (lsp-enable-symbol-highlighting t)     ; Shows usages of symbol at point in the current buffer
  (lsp-enable-text-document-color nil)   ; This is Treesitter's job

  (lsp-ui-sideline-show-hover nil)      ; Sideline used only for diagnostics
  (lsp-ui-sideline-diagnostic-max-lines 20) ; 20 lines since typescript errors can be quite big
  ;; completion
  (lsp-completion-enable t)
  (lsp-completion-enable-additional-text-edit t) ; Ex: auto-insert an import for a completion candidate
  (lsp-enable-snippet t)                         ; Important to provide full JSX completion
  (lsp-completion-show-kind t)                   ; Optional
  ;; headerline
  (lsp-headerline-breadcrumb-enable t)  ; Optional, I like the breadcrumbs
  (lsp-headerline-breadcrumb-enable-diagnostics nil) ; Don't make them red, too noisy
  (lsp-headerline-breadcrumb-enable-symbol-numbers nil)
  (lsp-headerline-breadcrumb-icons-enable nil)
  ;; modeline
  (lsp-modeline-code-actions-enable nil) ; Modeline should be relatively clean
  (lsp-modeline-diagnostics-enable nil)  ; Already supported through `flycheck'
  (lsp-modeline-workspace-status-enable nil) ; Modeline displays "LSP" when lsp-mode is enabled
  (lsp-signature-doc-lines 1)                ; Don't raise the echo area. It's distracting
  (lsp-ui-doc-use-childframe t)              ; Show docs for symbol at point
  (lsp-eldoc-render-all nil)            ; This would be very useful if it would respect `lsp-signature-doc-lines', currently it's distracting
  ;; lens
  (lsp-lens-enable nil)                 ; Optional, I don't need it
  ;; semantic
  (lsp-semantic-tokens-enable nil)      ; Related to highlighting, and we defer to treesitter

  :preface
  ;; ここから :preface パートに張り込む部分
  (defun lsp-booster--advice-json-parse (old-fn &rest args)
    "Try to parse bytecode instead of json."
    (or
     (when (equal (following-char) ?#)

       (let ((bytecode (read (current-buffer))))
         (when (byte-code-function-p bytecode)
           (funcall bytecode))))
     (apply old-fn args)))
  (defun lsp-booster--advice-final-command (old-fn cmd &optional test?)
    "Prepend emacs-lsp-booster command to lsp CMD."
    (let ((orig-result (funcall old-fn cmd test?)))
      (if (and (not test?)                             ;; for check lsp-server-present?
               (not (file-remote-p default-directory)) ;; see lsp-resolve-final-command, it would add extra shell wrapper
               lsp-use-plists
               (not (functionp 'json-rpc-connection))  ;; native json-rpc
               (executable-find "emacs-lsp-booster"))
          (progn
            (message "Using emacs-lsp-booster for %s!" orig-result)
            (cons "emacs-lsp-booster" orig-result))
        orig-result)))
  ;; ここまで :preface パートに張り込む部分

  :init
  ;; ここから :init パートに張り込む部分
  (setq lsp-use-plists t)
  ;; Initiate https://github.com/blahgeek/emacs-lsp-booster for performance
  (advice-add (if (progn (require 'json)
                         (fboundp 'json-parse-buffer))
                  'json-parse-buffer
                'json-read)
              :around
              #'lsp-booster--advice-json-parse)
  (advice-add 'lsp-resolve-final-command :around #'lsp-booster--advice-final-command)
  ;; ここまで :init パートに張り込む部分
  )

        ;;;; 引用したが、別のブロックとして外に出した。
        ;;;; エラー追求にて個別にインストールの可否を選択するため
;; (use-package lsp-completion
;;   :no-require
;;   :hook ((lsp-mode . lsp-completion-mode)))

;; (use-package lsp-ui
;;
;;   :commands
;;   (lsp-ui-doc-show
;;    lsp-ui-doc-glance)
;;   :bind (:map lsp-mode-map
;;               ("C-c C-d" . 'lsp-ui-doc-glance))
;;   :after (lsp-mode evil)
;;   :config (setq lsp-ui-doc-enable t
;;                 evil-lookup-func #'lsp-ui-doc-glance ; Makes K in evil-mode toggle the doc for symbol at point
;;                 lsp-ui-doc-show-with-cursor nil      ; Don't show doc when cursor is over symbol - too distracting
;;                 lsp-ui-doc-include-signature t       ; Show signature
;;                 lsp-ui-doc-position 'at-point))

;; --- lsp-mode がロードされた後に連動して初めて読み込む（単体での先行ロードを禁止） ---
(use-package lsp-ui

  :after lsp-mode
  :commands
  (lsp-ui-doc-show
   lsp-ui-doc-glance)
  :bind (:map lsp-mode-map
              ("C-c C-d" . 'lsp-ui-doc-glance))
  :after (lsp-mode evil)
  :config (setq lsp-ui-doc-enable t
                evil-lookup-func #'lsp-ui-doc-glance ; Makes K in evil-mode toggle the doc for symbol at point
                lsp-ui-doc-show-with-cursor nil      ; Don't show doc when cursor is over symbol - too distracting
                lsp-ui-doc-include-signature t       ; Show signature
                lsp-ui-doc-position 'at-point))

;; --- lsp-mode 起動後に連動し、dapが必要になった段階で初めてロードする ---
(use-package dap-mode

  :after lsp-mode
  :hook
  (lsp-mode . dap-mode)
  (lsp-mode . dap-ui-mode)
  :config
  (require 'dap-python)
  ;; (dap-node-setup)
)   ; デバッグアダプタの自動セットアップ


(use-package typescript-ts-mode
  :mode (("\\\\.tsx\\\\'" . tsx-ts-mode)
         ("\\\\.ts\\\\'" . tsx-ts-mode))
  :config
  (setq typescript-ts-mode-indent-offset 2))

(use-package jtsx

  :defer t)

(use-package ob-deno

  :defer t)

(use-package ob-ts-node

  :defer t)

(use-package tide

  :hook (tsx-ts-mode . setup-tide-mode)
  :config
  (defun setup-tide-mode ()
    (interactive)
    (tide-setup)
    (flycheck-mode +1)
    (setq flycheck-check-syntax-automatically '(save mode-enabled))
    (eldoc-mode +1)
    (tide-hl-identifier-mode +1)
    (company-mode +1))
  (setq company-tooltip-align-annotations t))

(use-package eglot

  :hook
  (c-mode . eglot-ensure)
  (c++-mode . eglot-ensure)
  (objc-mode . eglot-ensure)
  (dylan-mode . eglot-ensure)
  :config
  (add-to-list 'eglot-server-programs '((c-mode c++-mode objc-mode) "clangd"))
  (add-to-list 'eglot-server-programs '((dylan-mode) "dylan-lsp-server"))
  )

;; GUID: eg202611-eglot-decl-impl-keybinds
(with-eval-after-load 'eglot
  (message "[GUID: kf:eglot-decl-impl-keybinds-v20261120]")
  (define-key eglot-mode-map (kbd "M-<down>") #'eglot-find-implementation)
  (define-key eglot-mode-map (kbd "M-<up>")   #'eglot-find-declaration))

(use-package tree-sitter
  :if (version< emacs-version "29.0")
  )

(use-package tree-sitter-langs

  :after tree-sitter
  :config
  (tree-sitter-require 'tsx)
  (add-to-list 'tree-sitter-major-mode-language-alist '(tsx-ts-mode . tsx)))

;; 構文解析エンジン Tree sitter
(unless (version< emacs-version "29.0")
  (use-package treesit-auto

    :config
    (setq treesit-auto-install t)
    (global-treesit-auto-mode)))

;; フレームの回転
(use-package transpose-frame
  :defer t)

;; C-s <araow keys> でウィンドウのサイズをマウスを使わずに調節する
;;
;; Window Resize
;; https://www.emacswiki.org/emacs/WindowResize
;;
(defun win-resize-top-or-bot ()
  "Figure out if the current window is on top, bottom or in the
  middle"
  (let* ((win-edges (window-edges))
         (this-window-y-min (nth 1 win-edges))
         (this-window-y-max (nth 3 win-edges))
         (fr-height (frame-height)))
    (cond
     ((eq 0 this-window-y-min) "top")
     ((eq (- fr-height 1) this-window-y-max) "bot")
     (t "mid"))))

(defun win-resize-left-or-right ()
  "Figure out if the current window is to the left, right or in the
  middle"
  (let* ((win-edges (window-edges))
         (this-window-x-min (nth 0 win-edges))
         (this-window-x-max (nth 2 win-edges))
         (fr-width (frame-width)))
    (cond
     ((eq 0 this-window-x-min) "left")
     ((eq (+ fr-width 4) this-window-x-max) "right")
     (t "mid"))))

(defun win-resize-enlarge-horiz ()
  (interactive)
  (cond
   ((equal "top" (win-resize-top-or-bot)) (enlarge-window -1))
   ((equal "bot" (win-resize-top-or-bot)) (enlarge-window 1))
   ((equal "mid" (win-resize-top-or-bot)) (enlarge-window -1))
   (t (message "nil"))))

(defun win-resize-minimize-horiz ()
  (interactive)
  (cond
   ((equal "top" (win-resize-top-or-bot)) (enlarge-window 1))
   ((equal "bot" (win-resize-top-or-bot)) (enlarge-window -1))
   ((equal "mid" (win-resize-top-or-bot)) (enlarge-window 1))
   (t (message "nil"))))

(defun win-resize-enlarge-vert ()
  (interactive)
  (cond
   ((equal "left" (win-resize-left-or-right)) (enlarge-window-horizontally -1))
   ((equal "right" (win-resize-left-or-right)) (enlarge-window-horizontally 1))
   ((equal "mid" (win-resize-left-or-right)) (enlarge-window-horizontally -1))))

(defun win-resize-minimize-vert ()
  (interactive)
  (cond
   ((equal "left" (win-resize-left-or-right)) (enlarge-window-horizontally 1))
   ((equal "right" (win-resize-left-or-right)) (enlarge-window-horizontally -1))
   ((equal "mid" (win-resize-left-or-right)) (enlarge-window-horizontally 1))))

;; replace all C-M-(down|up|left|right) to
;;             C-s-(down|up|left|right)
;; reason for confilict to paredit
(global-set-key [C-s-down] 'win-resize-minimize-vert)
(global-set-key [C-s-up] 'win-resize-enlarge-vert)
(global-set-key [C-s-left] 'win-resize-minimize-horiz)
(global-set-key [C-s-right] 'win-resize-enlarge-horiz)
(global-set-key [C-s-up] 'win-resize-enlarge-horiz)
(global-set-key [C-s-down] 'win-resize-minimize-horiz)
(global-set-key [C-s-left] 'win-resize-enlarge-vert)
(global-set-key [C-s-right] 'win-resize-minimize-vert)

(use-package sudo-edit
  )

(use-package which-key
  :defer 0
  :diminish which-key-mode
  :config
  (which-key-mode)
  (setq which-key-idle-delay 1))

;; GUID: ic990d3e-9f1b-4d6a-8c2e-e3d4f5b6c8f6
;; ========================================================================
;; アイコン装飾パッケージの安全な遅延UIロード構成
;; ========================================================================
(use-package all-the-icons
  :if (display-graphic-p))

(use-package nerd-icons
  :if (display-graphic-p))

(use-package all-the-icons-dired
  :if (display-graphic-p)
  :hook (dired-mode . all-the-icons-dired-mode))

;; 初期化が完了し、ロードパスや autoload が出揃った直後にフォントの自動インストールを判定
(add-hook 'after-init-hook
          (lambda ()
            (when (display-graphic-p)
              (unless (kf:font-family-installed-p "all-the-icons")
                (all-the-icons-install-fonts t))
              (unless (kf:font-family-installed-p "symbols nerd")
                (nerd-icons-install-fonts t)))))


(use-package astyle

  :when (executable-find "astyle")
  ;; 保存時に自動で AStyle を実行してフォーマットを最終確定させる場合（お好みで）
  ;; (add-hook 'objc-mode-hook #'astyle-on-save-mode)
  )

(with-eval-after-load 'cc-mode
  ;; 1. タイピングした瞬間に Emacs が勝手に括弧の位置を「BSD」等に動かすのを禁止する
  (setq-default c-electric-pound-behavior '(alignleft))

  (defun my-objc-iron-astyle-setup ()
    ;; 2. 中括弧 { } や改行を打った瞬間に Emacs が勝手にインデントルールを差し込んでくるのを無効化
    (setq-local c-electric-flag nil)
    (electric-indent-local-mode -1)

    ;; 3. プロジェクトに .astylerc (style=gnu) がある場合は、Emacs自体のフォールバック
    ;;    インデントルールも「gnu」かつ「2マス」に強制同期させ、タイピング時の摩擦をなくす
    (c-set-style "gnu")
    (setq c-basic-offset 2)
    (setq tab-width 2))

  ;; Objective-C モード起動時にこの鉄壁のルールを適用
  (add-hook 'objc-mode-hook #'my-objc-iron-astyle-setup)
  (add-hook 'c-mode-hook #'my-objc-iron-astyle-setup)
  )


(use-package cmake-mode
  )
(setq auto-mode-alist
      (append
       '(("CMakeLists\\.txt\\'" . cmake-mode))
       '(("\\.cmake\\'" . cmake-mode))
       auto-mode-alist))

;; https://qiita.com/tadsan/items/df73c711f921708facdc
(setq-default show-trailing-whitespace nil)
(defun my/enable-trailing-mode-hook ()
  "Disable show tail whitespace."
  (setq show-trailing-whitespace t))

(defvar my/enable-trailing-modes
  '(org-mode
    c-mode
    ))

(mapc
 (lambda (mode)
   (add-hook (intern (concat (symbol-name mode) "-hook"))
             'my/enable-trailing-mode-hook))
 my/enable-trailing-modes)

;; TODO この対策は一時的なものであるため、通常のoptionsに戻すのを忘れないこと
(when (and (display-graphic-p) (kf:font-family-installed-p "iosevka"))
  (let ((font-height (if (< (display-pixel-height) 900) 100 130))
        (custom-set-faces
         ;; custom-set-faces was added by Custom.
         ;; If you edit it by hand, you could mess it up, so be careful.
         ;; Your init file should contain only one such instance.
         ;; If there is more than one, they won't work right.
         ;;
         '(default ((t (:family "Iosevka" :foundry "UKWN" :slant normal :weight regular :height font-height :width normal))))
         ))))

(use-package doom-modeline
  :if (and (display-graphic-p) (not (eq system-type 'haiku)))
  :init
  (doom-modeline-mode +1))

;; デスクトップ環境の保存
;; https://www.gnu.org/software/emacs//manual/html_node/emacs/Saving-Emacs-Sessions.html
;; [GUID: f6b42b9e-67a6-48c2-ab47-d5d22f183701]
;; デスクトップ環境の保存と自動同期の復元
(when (display-graphic-p)
  ;; 1. ベースとなるファイル名をホスト名付きで定義
  (setq desktop-base-file-name (concat "." (safe-host-name-string) "-emacs.desktop"))
  ;; 2. 【最重要】保存先ディレクトリを ~/.emacs.d/ に物理的に完全固定する
  ;; これにより、direnv やプロジェクトごとのパスに流されるのを完全にブロックします
  (setq desktop-dirname user-emacs-directory)
  ;; 3. 終了時に保存先や上書きの質問を一切させず、無条件で自動保存させる設定
  ;; 'ask-if-new ではなく t にすることで、毎回割り込んでくるプロンプトを抑制します
  (setq desktop-save t)
  ;; 4. デスクトップ保存モードを有効化
  (desktop-save-mode 1))

;; https://agel.readthedocs.io/en/latest/index.html
(use-package ag
  )

;; Emacs 30 内蔵の project.el が straight 側の古いキャッシュと衝突するのを防ぐ
(use-package project
  :ensure nil
  :straight nil)

;; Projectileの設定
(use-package projectile
  :config
  (defun projectile-project-find-function (dir)
    (let* ((root (projectile-project-root dir)))
      (and root (cons 'transient root))))

  ;; project ライブラリが安全に読み込まれた後で、フックを同期する
  (with-eval-after-load 'project
    (add-to-list 'project-find-functions 'projectile-project-find-function))
  )

;; (use-package eglot
;;   :bind (:map eglot-mode-map
;;               ("C-c C-d" . eglot-help-at-point)
;;               ("C-c C-r" . eglot-code-actions))
;;   :hook
;;   ((c-mode-common . eglot-ensure))
;;   )

(defun kf:c-mode-init ()
  (c-toggle-auto-newline 1)
  (setq c-hanging-braces-alist '((statement-open before after)
                                 (substatement-open before after) ))
  )
(defun kf:objc-mode-init ()
  (c-toggle-auto-newline 1)
  (setq c-hanging-braces-alist '((statement before after)
                                 (statement-open before after)
                                 (substatement-open before after) ))
  )
(add-hook 'c-mode-hook 'kf:c-mode-init)
(add-hook 'objc-mode-hook 'kf:objc-mode-init)

;; https://qiita.com/fujimisakari/items/a6ff082f0e8eddc09511
;; .hファイルもobjc-modeで開けるようにする
(add-to-list 'magic-mode-alist
             `(,(lambda ()
                  (and (stringp (buffer-file-name))
                       (string= (file-name-extension (buffer-file-name)) "h")
                       (re-search-forward "@\\<interface\\>"
                                          magic-mode-regexp-match-limit t)))
               . objc-mode))

(use-package smalltalk-mode

  :defer t)

(use-package clang-format

  :defer t)

(add-to-list 'auto-mode-alist '("\\.gsmarkup$" . xml-mode))

(use-package orderless

  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion)))))

;; GUID: mz300b4c-8f5a-496a-b2c4-a3d1f5b6c8f4
;; ========================================================================
;; Mozcロード時のEmacs 30.1固有マクロ警告を一時的に完全無音化
;; ========================================================================
(defun kf:mozc-installed-p ()
  (and (file-exists-p "/usr/share/emacs/site-lisp/emacs-mozc/mozc.el")
       (file-exists-p "/usr/lib/mozc/mozc_server")
       (file-exists-p "/usr/bin/mozc_emacs_helper")))

(when (kf:mozc-installed-p)
  ;; ロード時の一時的な警告抑止ガード（letの閉じ括弧が最末尾で正しく全体を包み込みます）
  (let ((warning-minimum-level :emergency)
        (native-comp-async-report-warnings-errors 'silent))
    (when (kf:ensure-load-file "/usr/share/emacs/site-lisp/emacs-mozc/mozc.el")
      (setq default-input-method "japanese-mozc"))))

;; インプットメソッド（Mozc）のON/OFF連動カーソル装飾設定
(defvar my/im-active-cursor-color "red" "インプットメソッドがONの時のカーソル色")
(defvar my/im-inactive-cursor-color "white" "インプットメソッドがOFFの時のカーソル色")
(defvar my/im-active-cursor-type 'bar "インプットメソッドがONの時のカーソル形状")
(defvar my/im-inactive-cursor-type 'box "インプットメソッドがOFFの時のカーソル形状")

(defun my/update-cursor-by-input-method ()
  (if current-input-method
      (progn (set-cursor-color my/im-active-cursor-color)
             (setq-local cursor-type my/im-active-cursor-type))
    (progn (set-cursor-color my/im-inactive-cursor-color)
           (setq-local cursor-type my/im-inactive-cursor-type))))

(add-hook 'input-method-activate-hook #'my/update-cursor-by-input-method)
(add-hook 'input-method-deactivate-hook #'my/update-cursor-by-input-method)
(add-hook 'post-command-hook #'my/update-cursor-by-input-method)

;; Haiku build system
(kf:ensure-load-file "~/.emacs.d/lisp/jam-mode.el")


(use-package multiple-cursors
  )

(global-set-key (kbd "C-S-c C-S-c") 'mc/edit-lines)
(global-set-key (kbd "C->")         'mc/mark-next-like-this)
(global-set-key (kbd "C-<")         'mc/mark-previous-like-this)
(global-set-key (kbd "C-c C-<")     'mc/mark-all-like-this)
(global-set-key (kbd "C-\"")        'mc/skip-to-next-like-this)
(global-set-key (kbd "C-:")         'mc/skip-to-previous-like-this)

(use-package org-transclusion

  :after org)
(define-key global-map (kbd "C-c <f12>") #'org-transclusion-add)
(define-key global-map (kbd "C-c t") #'org-transclusion-mode)

(use-package yasnippet

  :config
  (setq yas-snippet-dirs '("~/Nextcloud/snippets"))
  (yas-global-mode 1))
(use-package yasnippet-snippets
  )

;; https://github.com/roswell/roswell
;; (kf:ensure-load-file "~/.roswell/helper.el")
(use-package slime
  :if (file-exists-p (expand-file-name "~/.roswell/helper.el"))

  :init (load (expand-file-name "~/.roswell/helper.el"))
  :custom (inferior-lisp-program "ros -Q run ")
  :config (slime-setup '(slime-fancy)))

;; SLIME用のCompany補完拡張を個別に紐付ける
(use-package slime-company

  :after (slime company)
  :config
  (slime-setup '(slime-fancy slime-company)))

(defun my-slime-sync-repl ()
  "現在のバッファのパッケージに移動してからREPLに移行"
  (slime-sync-package-and-default-directory)
  (slime-switch-to-output-buffer))

(global-set-key (kbd "C-c C-f") 'slime-sync-package-and-default-directory)


;; https://github.com/rversteegen/fb-mode
(kf:ensure-load-file "~/.emacs.d/lisp/fb-mode.el")


(use-package d-mode
  )

;; GUID: db05dlang-iron-compile-20261026(から抜粋)
;; ========================================================================
;; ANSIカラーパース構成
;; ========================================================================

(with-eval-after-load 'compile
  ;; 1. compilation バッファの端末制御コード（エスケープシーケンス）を綺麗にパースして着色
  (add-hook 'compilation-filter-hook #'ansi-color-compilation-filter))

(add-hook 'c-mode-hook
          (lambda ()
            (set (make-local-variable 'compile-command)
                 (format "gcc -g %s -o %s" (file-name-nondirectory buffer-file-name) (file-name-sans-extension (file-name-nondirectory buffer-file-name))))))

(defun dylan:exec-name ()
  (concat (file-name-directory buffer-file-name)
          "/_build/bin/"
          (file-name-nondirectory buffer-file-name)))
(add-hook 'dylan-mode-hook
          (lambda ()
            (set (make-local-variable 'compile-command)
                 (format "deft build --all && echo '' && %s"
                         (dylan:exec-name)))))

;; GUID: db05dlang-iron-compile-20261026(ANSIカラーパースは独立させた)
;; ========================================================================
;; D言語用：プロジェクトルート自動追従型 dub 実行
;; ========================================================================
(defun kf:dub-compile-smart-run ()
  "常にプロジェクトのルートディレクトリに遡って非同期に `dub run` を実行します。"
  (interactive)
  (let* ((proj-root (if (fboundp 'projectile-project-root)
                        (projectile-project-root)
                      default-directory))
         ;; 保存先（default-directory）を一時的にプロジェクトルートへ束縛
         (default-directory (expand-file-name proj-root))
         (compile-command "dub run"))
    (call-interactively 'compile)))

(defun kf:dub-compile-smart-test ()
  "常にプロジェクトのルートディレクトリに遡って非同期に `dub test` を実行します。"
  (interactive)
  (let* ((proj-root (if (fboundp 'projectile-project-root)
                        (projectile-project-root)
                      default-directory))
         (default-directory (expand-file-name proj-root))
         (compile-command "dub test"))
    (call-interactively 'compile)))

;; 2. d-mode 起動時のフックバインド
(add-hook 'd-mode-hook
          (lambda ()
            ;; 起動時にAIのGUIDmessage制約をクリア
            (message "[GUID: kf:dub-compile-smart-run-v2026]")

            ;; ターミナル不要：プロジェクトルートに自動追従するキーバインド
            (local-set-key (kbd "C-c C-c b") 'kf:dub-compile-smart-run)
            (local-set-key (kbd "C-c C-c t") 'kf:dub-compile-smart-test)))

;; GUID: qr202611-8f5a-496a-b2c4-a3d1f5b6c8f5
;; ========================================================================
;; quickrun: カレントバッファを自動判別して非同期に1発実行するモダン環境
;; ========================================================================

(use-package quickrun
  :commands (quickrun quickrun-region)
  :init
  ;; 1. キーバインドの静的確定（C-c q で実行、C-c s-q でリージョン実行）
  (global-set-key (kbd "C-c q") 'quickrun)
  (global-set-key (kbd "C-c Q") 'quickrun-region)

  :config
  (message "[GUID: kf:quickrun-setup-v20261102]")

  ;; 2. 実行用バッファ（出力画面）がポップアップした際に、自動でそのバッファにフォーカスを移す
  (setq quickrun-focus-p t)

  ;; 3. すでに実行バッファが開いている場合は、新しく開き直さずに再利用する
  (setq quickrun-option-share-p t)

  ;; 4. 【追加調整】D言語等でお使いの ANSI カラーエスケープシーケンスを、出力バッファ側でもパースさせる
  (with-eval-after-load 'quickrun
    (add-hook 'quickrun-after-run-hook #'ansi-color-compilation-filter))
  )

(use-package dylan
  )
(use-package dime
  )
(dime-setup '(dime-repl dime-note-tree))
(setq dime-dylan-implementations
      '((opendylan ("/home/kenjiro/Documents/opendylan/bin/dswank")
                   :env ("OPEN_DYLAN_USER_REGISTRIES=/home/kenjiro/Nextcloud/sandbox/dylan-room"))))

(defadvice align-regexp (around align-regexp-with-spaces activate)
  (let ((old-indent-tabs-mode indent-tabs-mode))
    (setq indent-tabs-mode nil)
    ad-do-it
    (setq indent-tabs-mode old-indent-tabs-mode)))

(use-package mermaid-mode

  :when (executable-find "mmdc"))
(use-package ob-mermaid

  :when (executable-find "mmdc"))

 ;; ========================================================================
;; 2. D2 (D2 Lang) 描画環境の統合 (外部 Babel パッケージ不要版)
;; ========================================================================
(use-package d2-mode
  ;; MELPA に登録されている公式推奨の生存リポジトリを指定
  :straight (:host github :repo "andorsk/d2-mode")
  :defer t
  :mode (rx ".d2" eos) ; rx構文による安全な拡張子マッピング
  :config
  ;; GUID: d2202611-d2lang-native-babel-v20261103
  (message "[GUID: kf:d2-mode-native-babel-setup-v20261103]")

  ;; D2の出力をデフォルトで高精細なSVGに設定
  (setq d2-output-format "svg")

  ;; d2-mode 自体が内蔵している Babel 実行フックを Org に認識させる
  (with-eval-after-load 'org
    (add-to-list 'org-babel-load-languages '(d2 . t))
    (org-babel-do-load-languages 'org-babel-load-languages org-babel-load-languages)))

(use-package pug-mode
  )

;; GUID: b4c8d3e1-7f5a-496a-8b2c-e3d2f5b6c8d4
;; ========================================================================
;; Quelpa パッケージ管理の初期化と自動更新制限（高速化対策）
;; ========================================================================
(use-package quelpa
  :init
  (setq quelpa-self-upgrade-p nil)      ; 起動時の quelpa 自身の自動アップグレードを禁止
  (setq quelpa-update-melpa-p nil)     ; 【最重要】起動ごとに毎回 MELPA レシピを更新するのを強制停止
  (setq quelpa-checkout-melpa-p nil))   ; レシピのローカルチェックアウト同期をスキップ

(use-package quelpa-use-package
  :after (quelpa)
  :config
  (quelpa-use-package-activate-advice))

(use-package bookmark+
  :quelpa (bookmark+ :fetcher github :repo "emacsmirror/bookmark-plus")
  :after bookmark ; 事前に読み込みたい一般的なブックマークのカスタマイズがあるので、これは必要ないかもしれません
  ;; [...] your :init and :config
  )

(defvar my/bookmarks-path (file-name-concat
  			   (expand-file-name "~/Nextcloud/hosts")
  			   (safe-host-name-string) "emacs" "bookmarks")
  "Nextcloudに統合したbookmarksファイルパス")

(defvar my/default-bookmarks-path (file-name-concat
  				   user-emacs-directory
  				   "bookmarks")
  "emacs標準のbookmarksファイルパス(利用目的としてはconst)")

(when (file-directory-p (expand-file-name "~/Nextcloud"))
  ;; Nextcloud構築済みの環境の場合保存先を確保
  (make-directory (file-name-parent-directory my/bookmarks-path) t)
  ;; 移行済みなら、古いファイルを削除
  (when (and (file-exists-p my/bookmarks-path)
  	     (string= (expand-file-name bookmark-default-file)
  		      (expand-file-name my/bookmarks-path))
  	     (file-exists-p my/default-bookmarks-path))
    (delete-file my/default-bookmarks-path))
  ;; 新しいロケーションに移動する
  (when (and (file-exists-p my/default-bookmarks-path)
  	     (not (file-exists-p my/bookmarks-path)))
    ;; プロセスがロックしているかもしれないので念の為コピー
    (copy-file my/default-bookmarks-path my/bookmarks-path)
    (setq bookmark-default-file my/bookmarks-path)
    (setq bmkp-last-as-first-bookmark-file my/bookmarks-path)
    (bookmark-save)))

(use-package lsp-tailwindcss
  :straight '(lsp-tailwindcss :type git :host github :repo "merrickluo/lsp-tailwindcss")
  :init (setq lsp-tailwindcss-add-on-mode t)
  :config
  (dolist (tw-major-mode
           '(css-mode
             css-ts-mode
             typescript-mode
             typescript-ts-mode
             tsx-ts-mode
             js2-mode
             web-mode
             js-ts-mode
             clojure-mode))
    (add-to-list 'lsp-tailwindcss-major-modes tw-major-mode)))

(add-hook 'org-mode-hook (lambda () (setq-local tab-width 8)))

;; GUID: ph300d5e-9f1b-4d6a-8c2e-e3d4f5b6c8f5
(use-package web-mode)
(use-package auto-rename-tag)
(use-package projectile-laravel
  :straight (projectile-laravel :type git :host github :repo "strikerlulu/projectile-laravel"))

(use-package php-mode
  :hook (php-mode . lsp)
  :config
  ;; dap-php 自体を、LSPがPHPファイルを掴んで動き出した瞬間に初めてロードさせる遅延ガード
  (with-eval-after-load 'lsp-mode
    (use-package dap-php
      :ensure nil
      :straight nil
      )))

(setq gc-cons-threshold (* 100 1024 1024)
      read-process-output-max (* 10 1024 1024)
      treemacs-space-between-root-nodes nil
      company-idle-delay 0.0
      company-minimum-prefix-length 1
      lsp-idle-delay 0.5)

(setq auto-mode-alist
      (append
       '(("\\.mak\\'" . makefile-gmake-mode))
       auto-mode-alist))

(use-package google-translate

  :defer t)

(server-start)

(use-package ob-async )

(with-eval-after-load 'lisp-mode
  ;; 1. ObjectLispのキーワードリスト（単語をここに追加するだけで反映されます）
  (defvar my-objectlisp-keywords
    '("defobject"
      "defobfun"
      "defrecord"
      "variant"
      "ask"
      "oneof"
      "kindof"
      ))

  ;; 2. リストを正規表現に変換してフォントロック（構文強調）に追加
  (let ((pattern (concat "(\\(" (regexp-opt my-objectlisp-keywords) "\\)\\>")))
    (font-lock-add-keywords 'lisp-mode `((,pattern . 1))))

  (font-lock-add-keywords
   'lisp-mode
   '(("(\\(usual-\\(\\w\\|\\s_\\)+\\)\\>" . (1 font-lock-builtin-face))))

  ;; 3. 各マクロのインデント設定
  (put 'defobject     'lisp-indent-function 1)
  (put 'defobfun      'lisp-indent-function 2)
  (put 'ask           'lisp-indent-function 1)
  (put 'oneof         'lisp-indent-function 1)
  (put 'kindof        'lisp-indent-function 1)
  )

;; ob-scheme は Org 内蔵機能のため、straightによるダウンロードを完全に無効化する
(use-package ob-scheme
  :ensure nil
  :straight nil
  :after org
  :config
  (add-to-list 'org-babel-load-languages '(scheme . t))
  (org-babel-do-load-languages 'org-babel-load-languages org-babel-load-languages)
  :when (or (executable-find "gosh")
  	    (executable-find "guile")))

(use-package geiser-gauche
  ;; :init (add-to-list 'geiser-active-implementations 'gauche))
  :after geiser)

(defun gosh-path ()
  (if (eq system-type 'windows-nt)
      "c:/Users/kenjiro/scoop/shims/gosh.exe"
    "/usr/bin/gosh"))

(setq geiser-gauche-binary (gosh-path))


(use-package geiser-guile
  :after geiser)

(defun guile-path ()
  (if (eq system-type 'windows-nt)
      "c:/Users/kenjiro/scoop/shims/guile.exe"
    "/usr/bin/guile"))

(setq geiser-guile-binary (guile-path))

(use-package kotlin-mode
  )
(add-hook 'kotlin-mode-hook 'eglot-ensure)

(add-hook 'org-mode-hook #'font-lock-ensure)

(with-eval-after-load 'org
  ;; 1. ソースブロック内のシンタックスハイライトを有効化
  (setq org-src-fontify-natively t)
  ;; 2. ネイティブのタブやインデント（EditorConfig）をバッファ上でも部分的に効かせる
  (setq org-src-tab-acts-natively t)
  ;; 3. コードブロック内の左端余白をゼロにし、EditorConfigのインデント幅を厳密に守る
  (setq org-src-preserve-indentation t)
  (setq org-edit-src-content-indentation 0)

  ;; 4. 改行時に勝手にインデントがズレる挙動（electric-indent）をOrg内だけで抑制
  (add-hook 'org-mode-hook (lambda () (electric-indent-local-mode -1)))

  ;; ========================================================================
  ;; 【最終解決】Babelバッファ専用のインデント・フォールバック
  ;; ========================================================================
  ;; EditorConfigがOrg内ソースブロックを正しく認識できない場合の対策です。
  ;; Emacs自体の「グローバル（デフォルト）設定」を2スペースに固定します。
  ;;
  ;; ※他人のプロジェクトで仮に「4インデント」が必要な場合でも問題ありません。
  ;;   その場合は、対象のプログラミング言語ファイル（.js 等）を直接開けば、
  ;;   すでに正常動作しているEditorConfigプラグインが優先的に「4」に上書きしてくれます。
  (add-hook 'org-src-mode-hook
            (lambda ()
              ;; JavaScript / TypeScript
              (setq js-indent-level 2)
              (setq js-ts-mode-indent-offset 2)
              (setq typescript-ts-mode-indent-offset 2)
              ;; ついでに他言語のBabelでも4マス化を防ぎたい場合の保険
              (setq c-basic-offset 2)
              (setq css-indent-offset 2)))

  ;; isearch やブックマークジャンプ時に見出し階層（lineage）を自動展開する
  (setq org-show-context-detail '((isearch . lineage)
                                  (bookmark-jump . lineage)
                                  (default . canonical)))
  ;; isearch 中も折りたたみ内部をリアルタイムに一時展開して検索する
  (setq org-fold-core-isearch-open t)
  )

;; =====================================================================
;; Org-babel の安全確認プロンプトを一時的に無効化し、一括実行する設定
;; =====================================================================

(defun my/org-babel-execute-buffer-no-eval-query ()
  "プロンプトによる確認（yes/no）を挟まずに、現在のバッファ内のすべてのコードブロックを一括実行します。"
  (interactive)
  (if (derived-mode-p 'org-mode)
      (let ((org-confirm-babel-evaluate nil)) ; 実行時の確認をスキップ
        (org-babel-execute-buffer)
        (message "すべてのコードブロックの再評価が完了しました。"))
    (message "このコマンドは Org-mode のバッファでのみ実行できます。")))

;; ショートカットキーの割り当て (例: C-c C-v e)
;; ※お好みのキーに変更可能です
(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-c C-v e") 'my/org-babel-execute-buffer-no-eval-query))


;; Generated: 2026-10-18T17:30:00Z
;; GUID: py990e4f-9e2c-41f6-b8c3-a3d2f5b6c8fc
;; ========================================================================
;; direnv / envrc 安全連携ガード付き Python 開発環境構成
;; ========================================================================
(use-package envrc
  :straight t
  :config
  (envrc-global-mode 1))

(use-package lsp-pyright

  :custom (lsp-pyright-langserver-command "pyright") ;; or basedpyright
  :hook (python-mode . (lambda ()
                         (require 'lsp-pyright)
                         (lsp))))  ; or lsp-deferred

(setopt dap-auto-configure-mode t)

(defun my-locate-python-virtualenv ()
  "Find the Python executable based on the VIRTUAL_ENV environment variable."
  (when-let ((venv (getenv "VIRTUAL_ENV")))
    (let ((python-path (expand-file-name "bin/python" venv)))
      (when (file-executable-p python-path)
        python-path))))

(with-eval-after-load 'lsp-pyright
  (add-to-list 'lsp-pyright-python-search-functions
               #'my-locate-python-virtualenv))

(defmacro company-backend-for-hook (hook backends)
  `(add-hook ,hook (lambda ()
                     (set (make-local-variable 'company-backends)
                          ,backends))))

(defun setup-python-environment ()
  "Setup a Python development environment in the current buffer."
  ;; Update the current buffer's environment.
  ;; 1. envrc パッケージがメモリに展開されており、かつ direnv 許可環境であるか動的判定
  (when (and (fboundp 'envrc-allow-p)
             (envrc-allow-p))
    ;; 公開された同期関数を安全に呼び出し（void-function を完全ブロック）
    (envrc-update))

  ;; Enable YASnippet mode
  (yas-minor-mode 1)

  ;; Set the `python-shell-interpreter' to the python in PATH.
  ;; At this moment `envrc' should successfully configure environment.
  (setq-local python-shell-interpreter (executable-find "python"))

  ;; Setup active backends for `python-mode'.
  (company-backend-for-hook 'lsp-completion-mode-hook
                            '((company-capf :with company-yasnippet)
                              company-dabbrev-code))

  ;; Enable LSP support in Python buffers.
  (require 'lsp-pyright)
  (lsp-deferred)

  ;; Enable DAP support in Python buffers.
  (require 'dap-python)
  (setq-local dap-python-debugger 'debugpy)

  (dap-mode 1))

;; Configure hooks after `python-mode' is loaded.
(add-hook 'python-mode-hook #'setup-python-environment)
;; (add-hook 'python-ts-mode-hook #'setup-python-environment)

(use-package direnv
  :config
  (direnv-mode))
;; Setup buffer-local direnv integration for Emacs.
(when (executable-find "direnv")
  (add-hook 'after-init-hook 'envrc-global-mode))

(defun my/dap-debug-load-project-templates (&rest _args)
  "dap-debug の実行直前に、.git または projectile から debug.el を自動ロードします。"
  (let* ((git-root (and (buffer-file-name)
			(vc-git-root (buffer-file-name))))
	 (proj-root (and (fboundp 'projectile-project-root)
			 (projectile-project-root)))
	 (base-dir (or git-root proj-root default-directory))
	 (debug-file (expand-file-name "debug.el" base-dir)))
    (message "DEBUG: Checking debug template path: %s" debug-file)
    (when (file-exists-p debug-file)
      (load debug-file t t)
      (message "Loaded project debug templates from: %s" debug-file))))
;; 💡 【仕上げ】dap-mode の実体がロードされた「後」にアドバイスを確実にバインドします
(with-eval-after-load 'dap-mode
  (advice-add 'dap-debug :before #'my/dap-debug-load-project-templates))

(use-package bnf-mode

  :config
  (add-hook 'bnf-mode-hook
            (lambda ()
              ;; 1. セミコロン自体は通常文字（シンボル属性）にしてインラインのグレーアウトを防ぐ
              (modify-syntax-entry ?\; "_" bnf-mode-syntax-table)

              ;; 2. 行頭の ";;" または空白を挟んだ行頭の ";;" から行末までをコメントとして着色する
              (font-lock-add-keywords
               nil
               '(("^\\s-*\\(;;.*\\)$" 1 font-lock-comment-face t))))))

(use-package pytest

  :bind (:map python-mode-map
	      ("C-c C-t a" . pytest-all)
	      ("C-c C-t m" . pytest-one)))

  ;; ========================================================================
  ;; 1. 【最優先実行】F9キーマップの生成と基本コマンド（g, s, m, v）の即時バインド
  ;; ========================================================================
  ;; パッケージがロードされる前であっても、F9 プレフィックスと配下の全キーは起動時に100%確定します。
  (defvar my/gptel-f9-keymap (make-sparse-keymap)
    "F9プレフィックスから始まるgptel操作専用の安全なキーマップ。")

  ;; gptel 側の基本操作キー
  (define-key my/gptel-f9-keymap (kbd "g") 'gptel)        ; F9 g : チャットバッファ起動
  (define-key my/gptel-f9-keymap (kbd "s") 'gptel-send)   ; F9 s : 選択リージョンの送信
  (define-key my/gptel-f9-keymap (kbd "m") 'gptel-menu)   ; F9 m : コントロールメニュー

  ;; 【本対策】画像挿入コマンド（v）の定義と、キーマップへの即時静的バインド
  (defun my/gptel-insert-clipboard-image-and-send ()
    "Org-modeの見出し制約を完全にバイパスし、クリップボードのPNG画像をダイレクトにバッファへ挿入します。"
    (interactive)
    (if (derived-mode-p 'org-mode)
        (let* ((temp-dir (file-name-as-directory my-temporary-dir))
               ;; 一時保存するユニークな画像ファイル名を動的に生成
               (img-name (format "clipboard_%s.png" (format-time-string "%Y%m%d_%H%M%S")))
               (full-path (concat temp-dir img-name))
               ;; デスクトップ環境に合わせて最適なコマンドを確定
               (cmd (cond
                     ((executable-find "wl-paste") (format "wl-paste -t image/png > %s" full-path))
                     ((executable-find "xclip") (format "xclip -selection clipboard -t image/png -o > %s" full-path))
                     (t nil))))

          ;; 1. ディレクトリの存在を念のため保証
          (make-directory temp-dir t)

          ;; 2. クリップボードからのデータ抽出を実行
          (if (and cmd (eq (shell-command cmd) 0))
              (progn
                ;; 3. 見出しチェックを完全に無視して、現在のカーソル位置にインラインリンクをダイレクト書き込み
                (insert (format "[[file:%s]]\n" full-path))
                ;; 4. 画像をその場でエディタ上にレンダリング表示させる
                (org-display-inline-images)
                ;; 5. 送信モデルを自動的に画像認識対応の 3.1 Pro モデルへシフト
                (setq gptel-model 'gemini-3.1-pro-preview)
                (message "クリップボードの画像を直接挿入し、モデルを3.1 Proに切り替えました。F9 s で送信可能です。"))
            (message "エラー：クリップボードに有効な画像データが見つからないか、抽出に失敗しました。")))
      (message "この操作は Org-mode のバッファでのみ実行可能です。")))


  ;; パッケージの遅延状態に関係なく、F9 v を即座に有効化
  (define-key my/gptel-f9-keymap (kbd "v") 'my/gptel-insert-clipboard-image-and-send)

  ;; グローバルマップの [f9] にこのプレフィックスマップを結合
  (define-key global-map [f9] my/gptel-f9-keymap)

  ;; ========================================================================
  ;; 2. パッケージ本体（gptel）の遅延ロード構成
  ;; ========================================================================
  ;; [GUID: my/gptel-init-rx-perfect-v20261028]
  ;; バイトコンパイルの順序バグ(Issue #1576)を物理的に回避するため、コンパイルを一時停止します。
  ;; バッファパース部分の正規表現は Profile 制約に基づき、すべて rx 構文へ完全リファクタリング。
  (use-package gptel
    :straight (:host github :repo "karthink/gptel" :build (:not compile))
    :commands (gptel gptel-send gptel-menu)
    :init
    ;; 無料枠保護のため、最速かつ制限の緩い「Flash-Lite」を初期モデルに指定
    (setq gptel-model 'gemini-3.1-flash-lite)

    :config
    (setq gptel-api-key-from-auth-source nil)
    (setq gptel-default-mode 'org-mode)

    ;; [Markdown -> Org 自動変換変換フック]
    (defun my/gptel-convert-md-to-org (beg end)
      (save-excursion
        ;; 1. 太字変換の rx 構文化: **text** -> *text*
        (goto-char beg)
        (while (re-search-forward
                (rx "**"
                    (group (not (any "* " "\n"))
                           (zero-or-more (not (any "*" "\n")))
                           (not (any "* " "\n")))
                    "**")
                end t)
          (replace-match "*\\1*"))

        ;; 2. インラインコード変換の rx 構文化: `code` -> ~code~
        (goto-char beg)
        (while (re-search-forward
                (rx "`" (group (one-or-more (not (any "`" "\n")))) "`")
                end t)
          (replace-match "~\\1~"))))
    (add-hook 'gptel-post-response-functions #'my/gptel-convert-md-to-org)

    ;; [長文折り返しフック]
    (add-hook 'gptel-post-stream-hook #'turn-on-visual-line-mode)
    (defun my/gptel-buffer-setup-visualline ()
      (turn-on-visual-line-mode)
      (when (fboundp 'adaptive-wrap-prefix-mode) (adaptive-wrap-prefix-mode 1)))
    (add-hook 'gptel-mode-hook #'my/gptel-buffer-setup-visualline)

    ;; [モデルリスト定義]
    (let ((gemini-models-table
           '((gemini-3.1-flash-lite  . (:description "Gemini 3.1 Flash-Lite (最速・軽量・常用推奨)" :mime-types ("text/plain")))
             (gemini-3.1-pro-preview . (:description "Gemini 3.1 Pro Preview (最新フラグシップ・画像対応)" :mime-types ("text/plain")))
             (gemini-3-pro-image     . (:description "Gemini 3 Pro (画像対応プロモデル)" :mime-types ("text/plain")))
             (gemini-3-flash-preview . (:description "Gemini 3 Flash (標準高速モデル)" :mime-types ("text/plain"))))))
      (gptel-make-gemini "Gemini" :key (lambda () (getenv "GEMINI_API_KEY")) :models gemini-models-table :stream t))
    )

  ;; ========================================================================
  ;; Ollama ローカルバックエンド連携 (F9 g / F9 s でローカルAI駆動)
  ;; ========================================================================
  (when (executable-find "ollama")
    (gptel-make-ollama "Ollama"
      :host "localhost:11434"
      :stream t
      :models '((qwen2.5:7b :description "Qwen 2.5 7B )")
  	      (qwen3-coder-next:latest :description "Qwen3 Coder Next")
  	      (qwen2.5-coder:7b :description "Qwen Coder 2.5 7B )")
                (deepseek-r1:7b :description "DeepSeek R1 7B (Reasoningモデル)"))))

  ;; GUID: kf880d4f-9e2c-41f6-b8c3-a3d2f5b6c8fb
  ;; ========================================================================
  ;; gptel: 複数ファイルのプロパティ指定に対応した動的コンテキスト結合ロード（最新版対応）
  ;; ========================================================================
  (defun my/gptel-inject-multiple-contexts-from-property (&rest _args)
    "Orgプロパティから複数ファイルを読み込み、最新の gptel 変数構造に完全同期させます。"
    (when (derived-mode-p 'org-mode)
      (let ((raw-paths (org-entry-get (point) "gptel-context-file" t)))
        (when (and raw-paths (not (string-empty-p raw-paths)))
          (let ((path-list (split-string-and-unquote raw-paths))
                (combined-content ""))
            (with-temp-buffer
              (dolist (path path-list)
                (let ((expanded-path (expand-file-name path)))
                  (if (file-exists-p expanded-path)
                      (progn
                        (insert (format "\n--- [File Context: %s] ---\n" path))
                        (insert-file-contents expanded-path)
                        (goto-char (point-max)))
                    (message "[gptel-context] 警告: ファイルが見つかりません: %s" path))))
              (setq combined-content (buffer-string)))

            ;; 最新の gptel 内部変数およびパブリック変数へ二重に強制注入
            (unless (string-empty-p combined-content)
              ;; 1. 最新の仕組み (gptel-system-prompt) をバッファローカルで固定
              (setq-local gptel-system-prompt combined-content)
              ;; 2. 旧・新の過渡期におけるメニュー（Transient）のバグを回避するため、内部キャッシュ変数も強制同期
              (setq-local gptel--system-message combined-content)
              (setq-local gptel-system-message combined-content)
              (message "[gptel-context] プロパティから外部資料 %d 件をシステムプロンプトへ注入しました。" (length path-list))))))))

  ;; 過去の古いアドバイスとフックの登録を一度物理的に完全抹消
  (advice-remove 'gptel-menu #'my/gptel-inject-multiple-contexts-from-property)
  (advice-remove 'gptel-send #'my/gptel-inject-multiple-contexts-from-property)
  (remove-hook 'gptel-pre-response-hook 'my/gptel-load-multiple-contexts-from-property)

  ;; 【確実なフック】メニュー展開時と送信処理時の両方の直前に、最新変数をバインドする
  (advice-add 'gptel-menu :before #'my/gptel-inject-multiple-contexts-from-property)
  (advice-add 'gptel-send :before #'my/gptel-inject-multiple-contexts-from-property)
  ;; GUID: od202610-8f5a-496a-b2c4-a3d1f5b6c8f4
  ;; ========================================================================
  ;; 3. 【修正版】画像処理バックエンド（org-download）の構成
  ;; ========================================================================
  ;; GUID: od202612-win-safe-guard
  (use-package org-download
    :after org
    :config
    (message "[GUID: org-download-init-v20261231]")
    (setq org-download-image-dir my-temporary-dir)
    (let ((base-img-cmd (and (fboundp 'kf:get-clipboard-command-by-type)
                             (kf:get-clipboard-command-by-type 'image))))
      (cond
       (base-img-cmd
        (setq org-download-screenshot-method (concat base-img-cmd " > %s")))
       ((executable-find "wl-paste")
        (setq org-download-screenshot-method "wl-paste -t image/png > %s"))
       ((executable-find "xclip")
        (setq org-download-screenshot-method "xclip -selection clipboard -t image/png -o > %s"))
       ((eq system-type 'windows-nt)
        (setq org-download-screenshot-method
              "powershell -command \"(Get-Clipboard -Format Image).Save('%s')\""))
       (t
        (message "警告：クリップボード画像コマンドが見つからないため org-download の取得方法をスキップしました。")))))


  ;; GUID: pd990d3e-9f1b-4d6a-8c2e-e3d4f5b6c8fa
  ;; ========================================================================
  ;; pdf-tools: DocView を完全に置き換える高精細アンチエイリアスPDF環境
  ;; ========================================================================
  (use-package pdf-tools
    :unless (eq system-type 'windows-nt)
    :magic ("%PDF" . pdf-view-mode)
    :config
    ;; 起動時にバックエンド（epdfview）の自動ビルド・インストールを実行
    (pdf-tools-install :no-query)
    ;; ページめくりや表示を滑らかにするための基本設定
    (setq pdf-view-continuous t))

;; Generated: 2026-10-15T13:57:00Z
(defun my/emacs-cleanup-extract-userdefined-paths ()
  "解析用：init.el をパースし、資産（.git/.org/.md）を含まない純粋なカスタムキャッシュパスのみを安全に抽出します。"
  (interactive)
  (let ((init-file (expand-file-name "~/.emacs.d/init.el"))
        (output-file (expand-file-name "emacs-cleanup-userdefined.txt"))
        (extracted-paths nil))
    (if (not (file-exists-p init-file))
        (error "エラー: ~/.emacs.d/init.el が見つかりません")
      (with-temp-buffer
        (insert-file-contents init-file)
        (goto-char (point-min))
        (cl-labels ((walk (form)
                      (cond
                       ((stringp form)
                        (when (string-match "^\\(~?/\\|\\.\\./\\)" form)
                          (let ((expanded (expand-file-name form)))
                            ;; 【Elisp側フィルター制約】
                            ;; 1. 絶対に削除してはならない「~/.emacs.d/lisp」およびその配下は無条件で完全に除外
                            ;; 2. パスが実際に存在し、その中に .git, .org, .md が含まれている場合も即座に除外
                            (unless (or (string-prefix-p (expand-file-name "~/.emacs.d/lisp") expanded)
                                        (and (file-directory-p expanded)
                                             (or (file-exists-p (expand-file-name ".git" expanded))
                                                 (directory-files expanded t "\\.\\(org\\|md\\)$" t))))
                              (push form extracted-paths)))))
                       ((listp form)
                        (dolist (subform form)
                          (walk subform))))))
          (ignore-errors
            (while t
              (walk (read (current-buffer)))))))

      ;; 重複排除とソート
      (setq extracted-paths (sort (delete-dups extracted-paths) 'string<))

      ;; 安全に書き出し
      (with-temp-file output-file
        (insert "# Generated: 2026-10-15T13:57:00Z\n")
        (insert "# ========================================================================\n")
        (insert "# 安全基準（資産保護フィルター）を通過したユーザー定義キャッシュパス一覧\n")
        (insert "# ========================================================================\n\n")
        (dolist (path extracted-paths)
          (insert (format "%s\n" path))))
      (message "成功: 安全性が確認された %d 件のパスを %s に抽出しました"
               (length extracted-paths) output-file))))

;; GUID: 4a3e7b8c-9d2e-41f6-a8b3-c2d1e0f9a4b5
;; ========================================================================
;; 起動プロファイル出力（同期実行による確実なファイルアウト）
;; ========================================================================
(let* ((profile-dir (expand-file-name "profile" user-emacs-directory))
       (timestamp (replace-regexp-in-string ":" "-" (format-time-string "%Y-%m-%dT%H%M%S%z")))
       (log-file (expand-file-name (format "startup_profile_%s.log" timestamp) profile-dir))
       (init-time (emacs-init-time))
       (warnings-content "")
       (messages-content ""))

  ;; 0. profileディレクトリが存在しない場合は自動作成
  (unless (file-directory-p profile-dir)
    (make-directory profile-dir t))

  ;; 1. *Warnings* バッファの内容を取得（存在する場合のみ）
  (when (get-buffer "*Warnings*")
    (with-current-buffer "*Warnings*"
      (setq warnings-content (buffer-string))))

  ;; 2. *Messages* バッファの内容を取得
  (when (get-buffer "*Messages*")
    (with-current-buffer "*Messages*"
      (setq messages-content (buffer-string))))

  ;; 3. 指定フォーマットでファイルへ同期出力
  (with-temp-file log-file
    (insert (format "Emacs Total Startup Time: %s\n" init-time))
    (insert "========================================================================\n")
    (insert " Emacs Startup Profile: *Warnings*\n")
    (insert "========================================================================\n")
    (insert warnings-content)
    (insert "\n===== \n")
    (insert "========================================================================\n")
    (insert " Emacs Startup Profile: *Messages*\n")
    (insert "========================================================================\n")
    (insert messages-content))

  (message "[SUCCESS] Startup profile written to: %s" log-file))

(defun my-org-html-translate-no-filter (text backend info)
  "HTMLエクスポート時にsrcブロックとexampleブロックにtranslate=\"no\"を自動付加する"
  (when (org-export-derived-backend-p backend 'html)
    ;; src-block と example-block のコンテナクラスの div タグに属性を差し込む
    (setq text (replace-regexp-in-string
                "class=\"org-src-container\""
                "class=\"org-src-container\" translate=\"no\""
                text))
    (setq text (replace-regexp-in-string
                "class=\"example\""
                "class=\"example\" translate=\"no\""
                text)))
  text)

;; 最終出力（body）の直前にフィルタを適用
(with-eval-after-load 'ox
  (add-to-list 'org-export-filter-body-functions 'my-org-html-translate-no-filter))

;; 既存の静的確定エリアや autoload 登録エリアに追加
(autoload 'kf:insert-clipboard-image "kf-command" "Save and insert clipboard image into Org buffer." t)

;; 例：C-c C-x v または使い慣れたキーマップへ静的バインド
(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-c C-x v") 'kf:insert-clipboard-image))


;; GUID: rs202610-7f5a-496a-8b2c-e3d2f5b6c8d4
;; ========================================================================
;; Rust 開発環境の安全な遅延 LSP 構成（rust-mode 起動時に lsp をトリガー）
;; ========================================================================
(use-package rust-mode
  :defer t
  :mode "\\.rs\\'"
  :hook (rust-mode . lsp-deferred)
  :config
  ;; 保存時に自動で rustfmt による整形を確定させる
  (setq rust-format-on-save t))

;; rust-analyzer 側の詳細設定（lsp-mode がロードされた後に適用）
(with-eval-after-load 'lsp-mode
  ;; クロップ表示などの挙動調整（必要に応じて）
  (setq lsp-rust-analyzer-server-display-inlay-hints t))

;; GUID: rb202611-lsp-ironclad-v20261102
;; ========================================================================
;; Ruby 開発環境：ローカル Gem 環境変数ガード付き LSP 起動構成
;; ========================================================================

;; 1. 各種 Ruby 関連ファイルを自動的に ruby-ts-mode で開くようマッピング
(unless (version< emacs-version "29.0")
  (add-to-list 'auto-mode-alist '("\\.rb\\'" . ruby-ts-mode))
  (add-to-list 'auto-mode-alist '("Gemfile\\'" . ruby-ts-mode))
  (add-to-list 'auto-mode-alist '("Rakefile\\'" . ruby-ts-mode))
  (add-to-list 'auto-mode-alist '("\\.gemspec\\'" . ruby-ts-mode)))

;; 2. ruby-ts-mode 起動時に lsp を遅延トリガー
(add-hook 'ruby-ts-mode-hook #'lsp-deferred)

;; 3. lsp-mode 側へのローカル Gem 環境変数ガードと優先サーバー割り当て
(with-eval-after-load 'lsp-mode
  (message "[GUID: kf:ruby-lsp-ironclad-setup-v20261102]")

  (let* ((ruby-ver-major-minor "3.3.0")
         (user-gem-bin (expand-file-name (concat "~/.local/share/gem/ruby/" ruby-ver-major-minor "/bin")))
         (user-gem-home (expand-file-name (concat "~/.local/share/gem/ruby/" ruby-ver-major-minor))))

    (when (file-directory-p user-gem-bin)
      ;; ① Emacs 本体の実行パス群へ追加
      (setenv "PATH" (concat user-gem-bin ":" (getenv "PATH")))
      (push user-gem-bin exec-path)

      ;; ② ruby-lsp の内部プロセスが参照する固有の環境変数（LSPプロセス専用環境）を完全固定
      ;; これにより、ruby-lspの奥で動く exec('bundle') が絶対に失敗しなくなります
      (setq lsp-env-sugar-setfenv `(("PATH" . ,(concat user-gem-bin ":" (getenv "PATH")))
                                    ("GEM_HOME" . ,user-gem-home)))

      (message "[ruby-lsp] 内部プロセス用環境変数を厳格にバインドしました。")))

  ;; プロジェクトの有無に関わらず、グローバルの ruby-lsp を単体で自立駆動させる設定
  (setq lsp-ruby-lsp-use-bundler nil)
  ;; bundle コマンド自体は PATH から自動検出されるため、明示的なパス指定は nil（不要）
  (setq lsp-ruby-lsp-bundler-path nil)

  ;; インデント幅を標準の「2」に強制同期
  (setq ruby-ts-mode-indent-offset 2))

;; GUID: ir202611-inf-ruby-ts-smie-ironclad-v20261103
;; ========================================================================
;; inf-ruby: ruby-ts-mode (Tree-sitter) での C-x C-e を完璧に保証する構成
;; ========================================================================

(use-package inf-ruby
  :straight t
  :commands (inf-ruby inf-ruby-console-auto)
  :init
  (add-hook 'ruby-ts-mode-hook 'inf-ruby-minor-mode)
  (add-hook 'ruby-mode-hook 'inf-ruby-minor-mode)

  :config
  (message "[GUID: kf:inf-ruby-ironclad-setup-v20261103]")

  (setq inf-ruby-scroll-to-bottom-on-output t)
  (with-eval-after-load 'lsp-mode
    (when (boundp 'user-gem-bin)
      (setq inf-ruby-default-implementation "ruby")))


   ;; ========================================================================
  ;; 【ノード誤認対策・完全版】ruby-ts-mode で C-x C-e を狙った1行だけ飛ばす
  ;; ========================================================================
  (with-eval-after-load 'inf-ruby
    (defun kf:inf-ruby-ts-safe-send-last-sexp ()
      "ruby-ts-mode の時は、ファイル全体のノードに引っ張られないよう、
現在の行、またはカーソル直前の1式を確実に切り出して irb へ送信します。"
      (interactive)
      (if (derived-mode-p 'ruby-ts-mode)
          ;; ① ruby-ts-mode (Tree-sitter) の場合の堅牢な切り出し
          (let ((end (point))
                (beg (save-excursion
                       ;; 行頭、または直前の式の開始位置の近い方を採用
                       (let ((line-start (line-beginning-position)))
                         (backward-sexp)
                         (if (< (point) line-start)
                             line-start
                           (point))))))
            (ruby-send-region beg end))
        ;; ② 古い ruby-mode の時は本来の判定を呼ぶ
        (let ((forward-sexp-function #'smie-next-sexp)
              (backward-sexp-function #'smie-backward-sexp)
              (end (point))
              (beg (save-excursion
                     (ruby-backward-sexp)
                     (point))))
          (ruby-send-region beg end))))

    ;; キーマップへの再登録
    (define-key inf-ruby-minor-mode-map (kbd "C-x C-e") #'kf:inf-ruby-ts-safe-send-last-sexp))
  )

;; GUID: ps202611-fpc-lazarus-ide-setup-v6
(use-package pascal-ts-mode
  :straight (:host github :repo "bolsen/pascal-ts-mode")
  :mode (rx "." (or "p" "pas" "pp" "dpr" "dpk" "lpr" "inc") eos)
  :hook (pascal-ts-mode . eglot-ensure)
  :config
  (message "[GUID: kf:pascal-ts-mode-eglot-v20261120-v6]")
  (setq-local tab-width 2)

  ;; 【不整合パッチ】最新 tree-sitter-pascal に存在しないノード名をクエリから動的にパージ
  (when (boundp 'pascal-ts-mode--font-lock-settings)
    (let ((invalid-nodes '("(kOtherwise)" "(kDispId)" "(kMs_abi_default)" "(kMs_abi_cdecl)" "(kMwpascal)")))
      (setq pascal-ts-mode--font-lock-settings
            (mapcar (lambda (setting)
                      (let ((query (car setting)))
                        (if (stringp query)
                            (let ((cleaned query))
                              (dolist (node invalid-nodes)
                                (setq cleaned (replace-regexp-in-string (regexp-quote node) "" cleaned t t)))
                              (cons cleaned (cdr setting)))
                          setting)))
                    pascal-ts-mode--font-lock-settings)))))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '((pascal-ts-mode opascal-mode mpascal-mode) . ("pasls"))))

(require 'org)

;; GUID: kf990b7c-1f5d-4e5f-b6b7-c8d9e0f1a2c6
;; ========================================================================
;; 特定PROPERTY（CODE-FORMAT-GDSII）連動型・バッファ個別フォント化構成
;; ========================================================================

;; 1. 対象ブロックとフォント属性の定義（カラーライズ維持のため :foreground はなし）
(defvar kf:org-src-lang-fonts
  `(("cgpl"    . (:font ,(font-spec :family "DotMatrix") :height 140 :weight bold))
    ("example" . (:font ,(font-spec :family "DotMatrix") :height 140 :weight bold)))
  "Orgのソースブロック（言語別）およびExampleブロックに適用するフォント属性。")

;; 2. バッファ内に指定のPROPERTYが存在するか判定する関数
(defun kf:org-has-code-format-gdsii-p ()
  "現在のバッファのグローバルキーワードプロパティに CODE-FORMAT-GDSII が存在するか判定する。"
  ;; (message "[GUID: kf:org-has-code-format-gdsii-p-v20261031-init]")
  (let ((has-property nil))
    (save-excursion
      (goto-char (point-min))
      ;; rx構文による行頭の「#+PROPERTY: CODE-FORMAT-GDSII」または「#+PROPERTY: key CODE-FORMAT-GDSII」の安全な検知
      (when (re-search-forward
             (rx line-start
                 (zero-or-more (any " \t"))
                 "#+" (or "property:" "PROPERTY:")
                 (zero-or-more (not (any "\n")))
                 "CODE-FORMAT-GDSII")
             nil t)
        (setq has-property t)))
    has-property))

;; 3. rx 構文を用いたフォント化拡張関数（バッファごとのPROPERTYチェック付き）
;; GUID: kf990b7c-1f5d-4e5f-b6b7-c8d9e0f1a2c7
(defun kf:org-fontify-blocks-per-lang (limit)
  "指定PROPERTYが存在する場合のみ、ソースブロックとexampleブロックにフォント設定をマージする。"
  (when (and (derived-mode-p 'org-mode)
             (bound-and-true-p org-modern-mode)
             (not (derived-mode-p 'image-mode))
             (kf:org-has-code-format-gdsii-p))
    (let ((case-fold-search t))
      (setq org-src-fontify-natively t
            font-lock-multiline t
            jit-lock-defer-time 0.05)
      (while (re-search-forward
              (rx line-start (zero-or-more (any " \t")) "#+begin_"
                  (or (seq "src" (one-or-more (any " \t")) (group (one-or-more (not (any " \t\n")))))
                      (group "example")))
              limit t)
        (let* ((lang (or (match-string 1) (match-string 2)))
               (is-example (match-string 2))
               (font-setting (assoc (downcase lang) kf:org-src-lang-fonts))
               (beg (match-end 0))
               (end (save-excursion
                      (if (re-search-forward
                           (if is-example
                               (rx line-start (zero-or-more (any " \t")) "#+end_example")
                             (rx line-start (zero-or-more (any " \t")) "#+end_src"))
                           limit t)
                          (match-beginning 0)
                        limit))))
          (when font-setting
            (add-face-text-property beg end (cdr font-setting)))
          (goto-char end)))))
  nil)


;; 4. Org-mode への Font Lock キーワード結合
(defun kf:org-mode-font-lock-hook ()
  "Org-modeのフォントロック終了時に kf:org-fontify-blocks-per-lang を追加するフック。"
  ;; (message "[GUID: kf:org-mode-font-lock-hook-v20261031-conditional]")
  (font-lock-add-keywords nil '((kf:org-fontify-blocks-per-lang)) 'append))

(add-hook 'org-mode-hook #'kf:org-mode-font-lock-hook)

;; Emacs Lisp モード時に checkdoc のみを無効化する
(setq-default flycheck-disabled-checkers '(emacs-lisp-checkdoc))

;; GUID: kf13txt-speedup-patch-20261110
;; ========================================================================
;; テキスト移動高速化：Tree-sitter ＆ Modeline 過剰パース封殺構成
;; ========================================================================

(with-eval-after-load 'treesit
  (message "[GUID: kf:treesit-performance-patch-v20261110]")

  ;; 1. 最重要：Tree-sitter のフォントロック（色付け）の深度を「4（最深）」から「3（標準）」に引き下げます。
  ;;    これにより、1文字進むたびに全構文木を走査する1千万回ループが物理的に消滅します。
  (setq-default treesit-font-lock-level 3)

  ;; 💡 すでに開いているバッファがある場合、即座にレベル3に補正
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (boundp 'treesit-font-lock-level)
        (setq-local treesit-font-lock-level 3)))))

(with-eval-after-load 'doom-modeline
  ;; 2. doom-modeline の描画負荷の引き下げ
  ;;    ファイルの状態（Git等）やアイコン、文字列幅の再計算をカーソル移動ごとに行うのを禁止します。
  (setq doom-modeline-buffer-file-state-icon nil) ; ファイル状態のアイコン計算をオフ
  (setq doom-modeline-vcs-max-length 15)           ; VCS文字列のパースを最大15文字にクリップ
  (setq doom-modeline-env-version nil)             ; モードラインでの各言語（D, Python等）のバージョン動的判定を無効化
  )

(with-eval-after-load 'editorconfig
  ;; 3. EditorConfig がテキスト編集中に不要なフックで裏で走るのを防止
  (setq editorconfig-trim-whitespaces-on-save nil) ; 保存時以外の探索を抑制
  )

;; 4. 【ダメ押し】今回のプロファイラで判明した、org-timer（ポモドーロ用）の
;;    1秒ごとのモードライン全書き換えによるメモリ負荷をアイドルタイマー化
(setq org-timer-display 'mode-line)
(setq blink-cursor-interval 0.8) ; カーソルの点滅間隔を少し広げて、タイマーイベント全体の割り込み頻度を削減

(setq org-startup-folded t)
(setq org-agenda-files '("~/"))

(setq custom-file (options-file-name))
(if (file-exists-p custom-file)
    (load custom-file t nil nil))

(recentf-open-files)
;; (add-hook 'kill-emacs-query-functions 'kf:quit-query-function)
(global-set-key "\C-x\ \C-c" 'kf:quit-emacs)
(global-set-key (kbd "C-<tab>") 'other-window)

(provide 'init)
  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;;; init.el ends here
