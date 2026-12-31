;; -*- lexical-binding: t; -*-
(defun kf:dired-buffers ()
  (loop for buf in (buffer-list)
        for m = (with-current-buffer buf major-mode)
        when (eq m 'dired-mode)
        collect (buffer-name buf)))

(defun kf:close-dired-buffers ()
  (interactive)
  (dolist (buff (kf:dired-buffers))
    (kill-buffer buff)))

(defun kf:saved-file-buffers ()
  (seq-filter (lambda (b)
  		(and (buffer-file-name b)
  		     (not (buffer-modified-p b))))
  	      (buffer-list)))

(defun kf:close-saved-buffers ()
  (interactive)
  (dolist (buff (kf:saved-file-buffers))
    (kill-buffer buff)))

(defun kf:font-family-installed-p (fontname)
  ;; フォントがインストールされているかを調べる
  (seq-some (lambda (elt)
              (string-prefix-p fontname (downcase elt)))
            (font-family-list)))

;; シェルコマンドの結果を挿入
(defun kf:insert-shell-command (start end command)
  "シェルコマンドの結果を挿入"
  (interactive (let (string)
		 (setq string (read-shell-command "Shell command on region(and insert): "))
		 (list (point) (point) string)))
  (let ((output-buffer t)
	(replace t))
    (shell-command-on-region start end command output-buffer replace)))


;; Generated: 2026-10-11T09:35:00Z
;; [GUID: fcb72a8c-9c71-4683-af2d-862d51b32d01]
(defun kf:vterm-opend ()
  (seq-find (lambda (b) (string= "*vterm*" (buffer-name b)))
    	    (buffer-list)))

(defun kf:vterm-cd (dir)
  (interactive)
  (with-current-buffer "*vterm*"
    (vterm-send-string (concat "cd " dir))
    (vterm-send-return)))

(defun kf:vterm-visit (dir)
  (interactive)
  (kf:vterm-cd dir)
  (switch-to-buffer-other-window "*vterm*"))

(defun kf:vterm-quit-wait ()
  "vterm に C-d を送信し、履歴が書き込まれてプロセスが終了するまで同期的に待機します。"
  (interactive)
  (let ((buf (kf:vterm-opend)))
    (when buf
      (let ((proc (get-buffer-process buf)))
        (when (and proc (process-live-p proc))
          ;; 1. vterm バッファを通じて bash に明確に C-d を送り、正規の終了（履歴書き込み）を促す
          (with-current-buffer buf
            (vterm-send-C-d))
          ;; 2. bash が終了処理（.bash_history への書き込み）を完遂して
          ;;    プロセスが完全に消滅するまで、最大2秒間（0.05秒刻みで）同期的に待機する
          (let ((counter 0))
            (while (and (process-live-p proc) (< counter 40))
              (sit-for 0.05)
              (setq counter (1+ counter))))
          ;; 3. プロセスが安全に消滅したことを確認してからバッファをクリーンアップする
          (unless (process-live-p proc)
            (kill-buffer buf)))))))

(defun kf:quit-emacs ()
  (interactive)
  (kf:close-saved-buffers)
  (kf:close-dired-buffers)
  ;; 履歴を保存させるための同期的終了シーケンスを最初に呼ぶ
  (kf:vterm-quit-wait)
  (save-buffers-kill-terminal)
  t)

(defun kf:open-file-thing ()
  "カーソル行のファイルを開く"
  (interactive)
  (let* ((url-part (kf:get-org-url-part-in-caption))
  	 (filename (or (thing-at-point 'filename t)
  		       (and url-part
  			    (string-match-p "^file:///" url-part))))
  	 (url (or (thing-at-point 'url t)
  		  url-part)))
    (when url
      (cond ((string-match-p "^file:///" url)
             (eww-browse-url url)
             (message "eww: %s" url))
            (t (message "chrome: %s" url)
               (browse-url-chrome url))))
    (when (and filename (file-exists-p filename))
      (cond ((string-match-p "\\.wav$" filename)
             (play-sound-file filename))
            (t
             (find-file-other-window filename))))))
(global-set-key (kbd "\C-c <f3>") 'kf:open-file-thing)


(defun kf:ensure-load-file (file)
  "ファイルが存在すればロードする"
  (let ((full-path (expand-file-name file)))
    (when (file-exists-p full-path)
      (load-file full-path))))


;; ウィンドウのバッファを固定する
;; Similar to: http://stackoverflow.com/questions/43765/pin-emacs-buffers-to-windows-for-cscope/65992#65992

(defun kf:pin-buffer ()
  "Pin buffer to current window."
  (interactive)
  (message
   (if (let (window (get-buffer-window (current-buffer)))
         (set-window-dedicated-p window (not (window-dedicated-p window))))
       "pinned buffer" "un-pinned buffer")))

;; ファイルが適切なソースコードか?
(defun kf:valid-project-file (path)
  "ファイルが適切なソースコードか?"
  (not (or (string-match-p ".*/\\.ccls-cache/.*" path)
	   (string-match-p ".*/\\.git/.*" path))))

(defun kf:duplicate-line ()
  (interactive)
  (duplicate-line)
  (forward-line))

;; Bind C-c j to duplicate-line
(global-set-key (kbd "C-c j") 'kf:duplicate-line)

(defun kf:get-org-url-part-in-caption ()
    ;;; (interactive)
  (defun point-in-range-p (range)
    (and (>= (current-column) (car range)) (< (current-column) (cdr range))))
  (let* ((thing (thing-at-point 'line))
  	 (matched (string-match  "\\[\\[\\(.+\\)\\]\\[\\(.+\\)\\]\\]" thing)))
    (if matched
  	(let ((url-range (cons (match-beginning 1) (match-end 1)) )
  	      (caption-range (cons (match-beginning 2) (match-end 2))))
  	  (if (point-in-range-p caption-range)
  	      ;;(list url-range caption-range)
  	      (substring thing (car url-range) (cdr url-range)))))))

;; GUID: kf770b2c-4d3e-5f6a-8b9c-0d1e2f3a4b5c
;; ========================================================================
;; 外部変数による柔軟な除外パターン管理と、自動ノイズフィルター付き高速ファイル検索
;; ========================================================================

(defcustom kf:locate-ignore-patterns
  '("/\\.git/"
    "/\\.cache/"
    "/node_modules/"
    "~\$"                  ; バックアップファイル（末尾にチルダ）
    "^/tmp/"              ; テンポラリ領域
    )
  "`kf:locate' でファイル検索を行う際、検索結果から完全に除外（パージ）する正規表現のリスト。"
  :type '(repeat string)
  :group 'kf-commands)

(defun kf:locate (search-regexp)
  "locate コマンドをバックエンドに使い、ベースネームに対して正規表現検索を行います。
結果から `kf:locate-ignore-patterns' にマッチするパス、および『ディレクトリ自体』を完全に除外します。
入力例： kf-command\\.org\$"
  (interactive "sLocate (Regexp for Basename): ")
  (if (string-empty-p search-regexp)
      (user-error "検索クエリが空です")
    (let ((default-directory "/")
          (output-buffer (generate-new-buffer " kf-locate-output"))
          (filtered-lines nil)
          (exit-code nil))
      (unwind-protect
          (progn
            ;; -b (basename) と -r (regexp) を指定して locate を実行
            (setq exit-code (call-process "locate" nil output-buffer nil "-b" "-r" search-regexp))
            (if (not (eq exit-code 0))
                (message "locateコマンドがエラーを返しました（終了コード: %s）" exit-code)
              (with-current-buffer output-buffer
                (goto-char (point-min))
                (while (not (eobp))
                  (let ((line (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
                    (unless (string-empty-p line)
                      ;; 【洗練されたリスト駆動フィルター】
                      ;; 外部変数に登録されたパターンのいずれか一つでもマッチするか、
                      ;; または対象がディレクトリである場合は即座にスキップします
                      (unless (or (seq-some (lambda (pattern) (string-match-p pattern line))
                                            kf:locate-ignore-patterns)
                                  (file-directory-p line))
                        (push line filtered-lines))))
                  (forward-line 1)))

              ;; フィルタリングされたクリーンな結果をユーザーに提示
              (if (null filtered-lines)
                  (message "マッチする有効なファイルは見つかりませんでした: %s" search-regexp)
                (let ((chosen-file (completing-read "Select file: " (nreverse filtered-lines) nil t)))
                  (when (and chosen-file (file-exists-p chosen-file))
                    (find-file-other-window chosen-file))))))

        ;; 一時バッファを確実にクリーンアップ
        (when (buffer-live-p output-buffer)
          (kill-buffer output-buffer))))))


(defun kf:updatedb ()
  "仮想コンソールを開くことなく、locateコマンドのデータベース(updatedb)を非同期プロセスで更新します。
一般ユーザー環境での実行を想定し、必要に応じてpkexecまたはsudo経由で実行します。
Debian環境でpolkitが設定されている場合は、グラフィカル、またはミニバッファでのパスワード要求が発生します。"
  (interactive)
  (message "locate データベース(updatedb)を非同期で更新中...")
  (let* ((process-name "kf-updatedb-process")
	 (buffer-name " kf-updatedb-log")
	 ;; Debian 13環境で特権昇格を伴うupdatedbを非同期実行するためのコマンド配列
	 ;; パスワード要求を処理するため、環境に応じて適切なラッパーを選択してください
	 (proc (start-process process-name buffer-name "pkexec" "updatedb")))
    (set-process-sentinel proc
			  (lambda (process event)
			    (when (string-match-p "finished" event)
			      (message "locate データベース(updatedb)の更新が正常に完了しました。")
			      (when (get-buffer " kf-updatedb-log")
				(kill-buffer " kf-updatedb-log")))))))


;; GUID: kf660d5e-6a7b-8c9d-0e1f-2a3b4c5d6e7f
;; ========================================================================
;; 自動外枠パージ機能を搭載したマークアップ用インサート・置換コマンド
;; ========================================================================
(defvar kf:last-begin nil "最後に使用した開始マークアップ文字列")
(defvar kf:last-end nil "最後に使用した終了マークアップ文字列")

(defun kf:insert-begin-end (begin end)
  "選択リージョンの前後に BEGIN と END を挿入します。
もしリージョンの直前・直後が既に別のブロック（#+begin_... 等）で囲まれている場合は、
古いマークアップを自動的にパージ（除去）して上書き置換を行います。"
  (interactive
   (list (read-string "Begin: " kf:last-begin)
         (read-string "End: " kf:last-end)))
  (setq kf:last-begin begin
        kf:last-end end)

  (if (not (use-region-p))
      (user-error "リージョンが選択されていません")
    (let* ((start (region-beginning))
           (e (region-end))
           (has-outer-block nil)
           (outer-beg-pos nil)
           (outer-end-pos nil))

      ;; --- 鉄壁の既存マークアップ（外枠）事前検知ロジック ---
      (save-excursion
        ;; 1. リージョンの直前に "#+begin_" で始まる行があるかチェック
        (goto-char start)
        (forward-line -1)
        (let ((prev-line (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
          (when (string-match-p "^\\s-*#\\+begin_" prev-line)
            (setq outer-beg-pos (cons (line-beginning-position) (1+ (line-end-position))))))

        ;; 2. リージョンの直後に "#+end_" で始まる行があるかチェック
        (goto-char e)
        ;; リージョン末尾が改行コード自体を掴んでいる場合の補正
        (when (and (= (char-before) ?\n) (< start (point))) (forward-char -1))
        (forward-line 1)
        (let ((next-line (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
          (when (string-match-p "^\\s-*#\\+end_" next-line)
            (setq outer-end-pos (cons (line-beginning-position) (if (eobp) (line-end-position) (1+ (line-end-position))))))))

      ;; 上下の両方にマーカーが存在していれば、パージ（置換）モードを確定
      (setq has-outer-block (and outer-beg-pos outer-end-pos))

      ;; --- 本番のテキスト変形処理 ---
      (save-excursion
        (if has-outer-block
            ;; 【パターンA】上下の古いマークアップを消し去って、ダイレクトに上書き（添付3の挙動）
            (let ((content (buffer-substring-no-properties start e)))
              ;; 終了タグ行を削除
              (delete-region (car outer-end-pos) (cdr outer-end-pos))
              ;; 開始タグ行からコンテンツ末尾までを一旦すべて削除して綺麗にする
              (delete-region (car outer-beg-pos) e)
              ;; 新しい定義で再配置
              (goto-char (car outer-beg-pos))
              (insert begin "\n" content)
              ;; コンテンツ末尾が改行で終わっていない場合の安全な改行補正
              (if (= (char-before) ?\n) (insert end "\n") (insert "\n" end "\n"))
              (message "既存のブロック構造を %s に昇格・置換しました。" begin))

          ;; 【パターンB】周囲に何もないため、通常の新規挿入を行う（添付1から2への安全な移行）
          (goto-char e)
          (if (= (char-before) ?\n)
              (insert end "\n")
            (insert "\n" end "\n"))
          (goto-char start)
          (insert begin "\n")
          (message "新しく %s ブロックを適用しました。" begin))))))

(defun kf:extract-uppercase-words ()
  "現在開いているバッファから、2文字以上のすべて大文字の単語を重複なく抽出し、
別バッファにソートして出力します。"
  (interactive) ; これがあることで M-x からコマンドとして呼び出せるようになります
  (let ((words '())
        (case-fold-search nil) ; 大文字小文字を厳密に区別する
        (current-buf-name (buffer-name)))
    (save-excursion
      (goto-char (point-min))
      ;; 2文字以上の大文字（およびアンダースコア）のみを検索
      (while (re-search-forward "\\_<[A-Z_]\\{2,\\}\\_>" nil t)
        (add-to-list 'words (match-string-no-properties 0))))

    ;; 抽出結果を入れるバッファの作成と出力
    (if words
        (let ((output-buf (get-buffer-create "*Extracted Words*")))
          (with-current-buffer output-buf
            (erase-buffer)
            ;; 読みやすさのためにヘッダー（コメント）を挿入
            (insert (format ";; Extracted from %s\n" current-buf-name))
            (insert (mapconcat 'identity (sort words 'string<) "\n"))
            (insert "\n"))
          (pop-to-buffer output-buf)
          (message "すべて大文字の単語を %d 件抽出しました。" (length words)))
      (message "すべて大文字の単語は見つかりませんでした。"))))


;; GUID: kf00clip-env-perfect-direct-20261028
;; ========================================================================
;; クロスプラットフォーム対応：ウィンドウシステム直結型クリップボード判定・取得コア
;; ========================================================================

(defun kf:get-clipboard-command-by-type (data-type)
  "現在の `window-system' に基づき、最適なクリップボードコマンド文字列を返します。
DATA-TYPE には 'text / \"text\" または 'image / \"image\" を指定します。"
  ;; 起動時に確実に最新のGUIDをメッセージ出力
  (message "[GUID: kf:get-clipboard-command-by-type-v20261028-fixed]")

  (let ((ws (frame-parameter nil 'window-system))
        ;; 引数が文字列（"text"）で来てもシンボル（'text）で来ても一意にシンボル化してガード
        (type-sym (if (stringp data-type) (intern data-type) data-type)))

    (cond
     ;; 1. Windows環境
     ((eq system-type 'windows-nt)
      (if (eq type-sym 'text)
          "powershell.exe -NoProfile -Command \"Get-Clipboard\""
        nil))

     ;; 2. macOS (Darwin) 環境
     ((eq system-type 'darwin)
      (if (eq type-sym 'text) "pbpaste" "pbpaste -Prefer png"))

     ;; 3. Linux / BSD (Wayland環境)
     ((or (eq ws 'pgtk)
          (string= (getenv "XDG_SESSION_TYPE") "wayland"))
      (if (executable-find "wl-paste")
          (if (eq type-sym 'text) "wl-paste -t text/plain" "wl-paste -t image/png")
        nil))

     ;; 4. Linux / BSD (X11環境)
     ((or (eq ws 'x)
          (string= (getenv "XDG_SESSION_TYPE") "x11"))
      (if (executable-find "xclip")
          (if (eq type-sym 'text)
              "xclip -selection clipboard -o -t UTF8_STRING"
            "xclip -selection clipboard -t image/png -o")
        nil))

     ;; 5. ターミナル環境 (フォールバック)
     t (if (eq type-sym 'text)
           (cond ((executable-find "wl-paste") "wl-paste -t text/plain")
                 ((executable-find "xclip") "xclip -selection clipboard -o -t UTF8_STRING")
                 (t nil))
         nil))))

;; GUID: kf990e5f-9e2c-41f6-b8c3-a3d2f5b6c8fd
;; ========================================================================
;; ラインパーサー方式による文字化け・エラー皆無のMarkdown→Org変換ペースト（判定集約版）
;; ========================================================================

(defun kf:paste-markdown-as-org ()
  "共通判定関数を介してクリップボードのMarkdownを安全に取得し、Org文法に変換して挿入します。"
  (interactive)
  (message "[GUID: kf:paste-markdown-as-org-v20261028-perfect]")
  (let ((cmd (kf:get-clipboard-command-by-type 'text)))
    (if (not cmd)
        (message "エラー：現在の環境で利用可能なテキストクリップボードコマンドがありません。")
      (let ((text (let ((coding-system-for-read 'utf-8))
                    (shell-command-to-string cmd))))
        (if (and text (not (string-empty-p text)))
            (with-temp-buffer
              (set-buffer-multibyte t)
              (insert text)

              ;; 1. 【見出し変換】
              (goto-char (point-min))
              (while (re-search-forward (rx "^" (group (one-or-more "#")) (one-or-more " ") (group (zero-or-more (not "\n"))) "$") nil t)
                (let* ((hashes (match-string 1))
                       (title (match-string 2))
                       (stars (make-string (length hashes) ?*)))
                  (replace-match (concat stars " " title) t t)))

              ;; 2. 【コードブロック変換】
              (goto-char (point-min))
              (while (re-search-forward (rx "^```" (group (one-or-more (any alnum "_-"))) "\$") nil t)
                (replace-match "#+begin_src \\1" t))
              (goto-char (point-min))
              (while (re-search-forward (rx "^```$") nil t)
                (replace-match "#+end_src" t))

              ;; 3. 【インラインコード変換】
              (goto-char (point-min))
              (while (re-search-forward (rx "`" (group (one-or-more (not (any "`" "\n")))) "`") nil t)
                (replace-match "~\\1~"))

              ;; 4. 【太字変換】
              (goto-char (point-min))
              (while (re-search-forward (rx "**" (group (not (any "* " "\n")) (zero-or-more (not (any "*" "\n"))) (not (any "* " "\n"))) "**") nil t)
                (replace-match "*\\1*"))

              ;; 5. 【リンク変換】
              (goto-char (point-min))
              (while (re-search-forward (rx "[" (group (one-or-more (not "]"))) "]" "(" (group (one-or-more (not ")"))) ")") nil t)
                (replace-match "[[\\2][\\1]]" t t))

              (let ((converted (buffer-string)))
                (with-current-buffer (car (buffer-list))
                  (insert converted)
                  (message "MarkdownからOrg文法への確実な変換ペーストが完了しました。"))))
          (message "エラー：クリップボードからテキストデータを取得できませんでした。"))))))

;; GUID: kf0a1b2c-3d4e-5f6a-7b8c-9d0e1f2a3b4c
;; ========================================================================
;; クリップボードの画像を永続保存し、Org-modeへダイレクト挿入する汎用コマンド（判定集約版）
;; ========================================================================

(defun kf:insert-clipboard-image ()
  "共通判定関数を介してクリップボードのPNG画像データを永続保存し、
現在のOrgバッファのカーソル位置にインラインリンクとして挿入・表示します。"
  (interactive)
  (message "[GUID: kf:insert-clipboard-image-v20261028-perfect]")
  (if (derived-mode-p 'org-mode)
      (let ((base-cmd (kf:get-clipboard-command-by-type 'image)))
        (if (not base-cmd)
            (message "エラー：現在の環境（またはOS）はクリップボード画像抽出に対応していないか、コマンドがありません。")
          (let* ((target-dir (expand-file-name "~/Pictures/Screenshots/"))
                 (img-name (format-time-string "Screenshot from %Y-%m-%d %H-%M-%S.png"))
                 (full-path (concat target-dir img-name))
                 (final-cmd (format "%s > %S" base-cmd full-path)))

            (unless (file-directory-p target-dir)
              (make-directory target-dir t))

            (if (eq (shell-command final-cmd) 0)
                (progn
                  (insert (format "[[file:%s]]\n" full-path))
                  (org-display-inline-images)
                  (message "画像を保存・挿入しました: %s" img-name))
              (message "エラー：クリップボードから画像データの抽出に失敗しました。")))))
    (message "この操作は Org-mode のバッファでのみ実行可能です。")))

;; GUID: kf550c4e-5d6a-7b8c-9d0e-1f2a3b4c5d6f
;; ========================================================================
;; パース状態に依存せずブロックの内側を100%確実にリージョン選択するコマンド（修正版）
;; ========================================================================
(defun kf:select-org-block-content ()
  "現在のカーソルが属する Org ブロックの内側のコンテンツ範囲を、パース状態に関わらず確実に選択します。"
  (interactive)
  (if (not (derived-mode-p 'org-mode))
      (user-error "このコマンドは Org-mode でのみ利用可能です")
    (let* ((element (org-element-at-point))
           (type (org-element-type element)))
      ;; 対象が各種ブロック要素である場合のみ実行
      (if (memq type '(src-block example-block quote-block special-block center-block comment-block verse-block))
          (let ((element-beg (org-element-property :begin element))
                (element-end (org-element-property :end element))
                (beg nil)
                (end nil))
            (save-excursion
              ;; 1. ブロックの開始位置から、最初の #+begin_ 行の「次の行の先頭」をコンテンツ開始位置とする
              (goto-char element-beg)
              (while (and (< (point) element-end)
                          (not (looking-at "^\\s-*#\\+begin_")))
                (forward-line 1))
              (forward-line 1)
              (setq beg (point))

              ;; 2. ブロックの終了位置から、直前の #+end_ 行の「行頭（＝中身の改行終端）」をコンテンツ終了位置とする
              (goto-char element-end)
              ;; ブロック末尾の空白や改行を安全にスキップして #+end_ を探す
              (while (and (> (point) beg)
                          (not (looking-at "^\\s-*#\\+end_")))
                (forward-line -1))
              (setq end (point)))

            ;; 3. 計算された確定ポイントで確実にリージョンを選択
            (if (and beg end (< beg end))
                (progn
                  (goto-char beg)
                  (push-mark end t t)
                  (activate-mark)
                  (message "ブロック内のコンテンツ（%d〜%d）を確実に選択しました。" beg end))
              (user-error "ブロックの中身が空、または範囲を特定できませんでした")))
        (user-error "カーソルが Org ブロックの内部にありません")))))

;; GUID: kf0b2c3d-4e5f-6a7b-8c9d-0e1f2a3b4c5d
;; ========================================================================
;; 【文字単位完全固定】1文字もコードを失わない定型コード自動Srcブロック化コマンド
;; ========================================================================
(defun kf:convert-plain-code-to-src-block ()
  "カーソル位置のブロックを全自動で解析し、コードの末尾のカッコを完全に維持して #+begin_src に構造化します。"
  (interactive)
  (if (not (derived-mode-p 'org-mode))
      (user-error "このコマンドは Org-mode のバッファでのみ実行可能です")
    (let ((case-fold-search nil)
          (end-marker "^コードは注意してご使用ください。")
          (beg-pos nil)
          (end-pos nil)
          (lang-name nil)
          (content ""))

      (save-excursion
        (beginning-of-line)
        ;; 1. カーソル位置から「下方向」へ、一番近い定型文（終了マーカー）を探す
        (if (re-search-forward end-marker nil t)
            (progn
              ;; 終了マーカーの「行末（改行含む全体）」を削除対象の終端（end-pos）とする
              (setq end-pos (match-end 0))

              ;; 🚨 【バグ対策】コードの本当の末尾（注意文の直前の行の末尾）の位置を厳密に保持
              (goto-char (match-beginning 0))
              (let ((code-end-point (point)))

                ;; 2. そこから「上方向」へ1行ずつ遡り、本物の言語名（アルファベット単独行）を探す
                (let ((searching t))
                  (while (and searching (not (bobp)))
                    (forward-line -1)
                    (let ((cur-line (string-trim (buffer-substring-no-properties (line-beginning-position) (line-end-position)))))
                      ;; コメントや記号を含まない、完全にアルファベット・数字・ハイフン等の「1単語のみの行」
                      (when (and (not (string-empty-p cur-line))
                                 (string-match-p "^[a-zA-Z0-9_-]+$" cur-line))
                        (setq lang-name cur-line)
                        ;; 言語名行の「行頭」を削除対象の先頭（beg-pos）とする
                        (setq beg-pos (line-beginning-position))

                        ;; 🚨 【バグ対策】言語名の「次の行の行頭」から、注意文の「直前の行の末尾」までを
                        ;; 文字数ベースで完璧に安全退避（content）。行移動による誤差を完全に根絶。
                        (save-excursion
                          (goto-char (line-end-position))
                          (forward-char 1)
                          (setq content (buffer-substring-no-properties (point) code-end-point)))
                        (setq searching nil)))))))
          (user-error "下方に終了マーカー『コードは注意してご使用ください。』が見つかりませんでした")))

      ;; --- 文字ポイントが完全に一致した場合のみ一括置換を実行 ---
      (if (and beg-pos end-pos lang-name)
          (save-excursion
            ;; 検出した範囲（言語名から定型文全体まで）を一括パージ
            (delete-region beg-pos end-pos)
            (goto-char beg-pos)
            ;; 退避させておいた純粋なコンテンツを一切損なわずにソースブロックとして再配置
            (insert (format "#+begin_src %s\n" (downcase lang-name)))
            (insert content)
            ;; コンテンツ末尾に必ず改行を維持して美しく閉じる
            (unless (= (char-before) ?\n)
              (insert "\n"))
            (insert "#+end_src\n")
            (message "コード末尾のカッコを完全に維持し、#+begin_src %s へ構造化しました！" lang-name))
        (user-error "上方の言語名（開始行）の自動検知に失敗しました。ファイル構造保護のため中断します")))))

;; GUID: kfc50f88-7a8b-9c0d-1e2f-3a4b5c6d7e8f
;; ========================================================================
;; 【完全固定版】タブ区切りテキストの自動Orgテーブル変換コマンド（バグ完全根絶版）
;; ========================================================================
(defun kf:convert-plain-table-to-org-table ()
  "現在のカーソル位置から上下に連続するタブ（TAB）を含んだ行の塊を自動で検知し、
Org-modeのテーブルに変換して、確実に『1行目（ヘッダー）の直下』に仕切り線を挿入します。"
  (interactive)
  (if (not (derived-mode-p 'org-mode))
      (user-error "このコマンドは Org-mode のバッファでのみ利用可能です")
    (let ((beg nil)
          (end nil)
          (current-guid "kfc50f88-7a8b-9c0d-1e2f-3a4b5c6d7e8f"))

      ;; 1. 変換前のプレーンテキストの境界を特定する（ここは位置を戻したいのでsave-excursionを使用）
      (save-excursion
        (beginning-of-line)
        (if (not (string-match-p "\t" (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
            (user-error "現在の行にタブ（TAB）が見つかりません")

          (let ((searching t))
            (while (and searching (not (bobp)))
              (let ((cur-line (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
                (if (and (not (string-empty-p cur-line))
                         (string-match-p "\t" cur-line))
                    (forward-line -1)
                  (forward-line 1)
                  (setq searching nil))))
            (setq beg (line-beginning-position)))

          (goto-char beg)
          (let ((searching t))
            (while (and searching (not (eobp)))
              (let ((cur-line (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
                (if (and (not (string-empty-p cur-line))
                         (string-match-p "\t" cur-line))
                    (forward-line 1)
                  (setq searching nil))))
            (setq end (line-beginning-position)))))

      ;; --- 2. テーブル変換と線引き処理（ここからはsave-excursionを完全排除） ---
      (when (and beg end (< beg end))
        ;; 領域を指定して Org-mode 標準のテーブル変換を実行
        (org-table-convert-region beg end '(16))

        ;; 🚨【バグの根本原因のパージ】
        ;; 変換後のバッファの先頭（1行目）の位置へと、何の制約（save-excursion）もなく完全に移動
        (goto-char beg)
        (forward-line 0)

        (if (org-at-table-p)
            (progn
              ;; 確実にテーブルの最上部（1行目 A B C の行頭）にカーソルを固定
              (goto-char (org-table-begin))
              ;; そこから物理的に「1行だけ」下に進めて、正真正銘の2行目（D E F の行頭）にカチッと着地
              (forward-line 1)

              ;; 2行目の行頭で実行することで、その「直上（＝1行目のすぐ下）」に確実に水平仕切り線が挿入されます
              (org-table-insert-hline)
              ;; 最後にテーブル全体をきれいに再整列
              (org-table-align)

              ;; 新しい固有GUIDを含んだ完了メッセージを出力
              (message "Executed: kf:convert-plain-table-to-org-table [GUID: %s] -> ヘッダー仕切りを完璧に挿入しました！" current-guid))
          (message "警告: テーブル変換は行われましたが、Orgテーブル構造として認識されませんでした。"))))))

;; GUID: kf06dlang-dap-perfect-direct-20261026
;; ========================================================================
;; D言語用：DAPプロンプト完全バイパス・生plistダイレクト起動コマンド（最終版）
;; ========================================================================

(defun kf:dap-dlang-ensure-project-template ()
  "現在開いているバッファのdubプロジェクト名を解析し、プロンプトを完全バイパスしてデバッガを直接起動します。"
  (interactive)
  ;; 成功の有無に関わらず、最終確定版のGUIDを即座にmessage出力
  (message "[GUID: kf:dap-dlang-ensure-project-template-v20261026-perfect]")

  (let* ((proj-root (if (fboundp 'projectile-project-root)
                        (projectile-project-root)
                      default-directory))
         (dub-json-path (expand-file-name "dub.json" proj-root))
         (dub-sdl-path (expand-file-name "dub.sdl" proj-root))
         (project-name nil))

    ;; 1. マニフェストファイルからプロジェクト名の抽出
    (cond
     ((file-exists-p dub-json-path)
      (with-temp-buffer
        (insert-file-contents dub-json-path)
        (goto-char (point-min))
        (when (re-search-forward "\"name\"\\s-*:\\s-*\"\\([^\"]+\\)\"" nil t)
          (setq project-name (match-string 1)))))
     ((file-exists-p dub-sdl-path)
      (with-temp-buffer
        (insert-file-contents dub-sdl-path)
        (goto-char (point-min))
        (when (re-search-forward "^\\s-*name\\s-+\"\\([^\"]+\\)\"" nil t)
          (setq project-name (match-string 1))))))

    ;; 2. ファイルから取れなかった場合はディレクトリ名でフォールバック
    (unless project-name
      (setq project-name (file-name-nondirectory (directory-file-name proj-root))))

    ;; 3. 生の構成 plist をダイレクトに流し込んで強制起動（型エラーを100%回避）
    (if project-name
        (let* ((binary-path (expand-file-name project-name proj-root))
               (template-name (format "Dlang :: Run debug (%s)" project-name)))

          (message "[SUCCESS] プロジェクト '%s' の直通DAPデバッグセッションを開始します..." project-name)

          ;; 💡【最終解決】名前での参照ではなく、:typeや:targetを含んだplistそのものを
          ;; 直接 dap-debug に叩き込むことで、内部の制約バグを完全に破砕・回避します。
          (dap-debug
           (list :type "gdb"
                 :request "launch"
                 :name template-name
                 :target binary-path
                 :cwd proj-root
                 :dap-compilation "dub build --build=debug")))

      (error "エラー: プロジェクトルートまたはマニフェストファイルを特定できませんでした"))))

;; 💡 静的確定エリアへのキーバインド登録例（例として C-c l d A にバインド）
(with-eval-after-load 'd-mode
  (define-key d-mode-map (kbd "C-c l d A") 'kf:dap-dlang-ensure-project-template))

(defun kf:replace-formfeed-with-hr ()
  "バッファ内のすべての FORM FEED (^L) 文字を、Org-mode の水平線 '-----' に置換します。"
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (let ((count 0))
      ;; \C-l 文字を検索（非表示テキストも対象にしたい場合は search-invisible を t に）
      (while (search-forward "\C-l" nil t)
        (replace-match "\n-----\n" t t)
        (setq count (1+ count)))
      (message "置換が完了しました。%d 個の ^L を水平線に変換しました。" count))))

(defun kf:insert-cgpl ()
  "CALMA GPLIIソースコードブロックの挿入と変換."
  (interactive)
  (kf:insert-begin-end "#+begin_src cgpl -n" "#+end_src"))

(defun kf:insert-exmaple ()
  "CALMA GPLIIソースコードブロックの挿入と変換."
  (interactive)
  (kf:insert-begin-end "#+begin_example" "#+end_example"))

(defun kf:delete-empty-lines-region (start end)
  "選択したリージョン内の空行（スペース/タブのみの行を含む）を削除します。"
  (interactive "r")
  (save-excursion
    (save-restriction
      (narrow-to-region start end)
      (goto-char (point-min))
      (flush-lines "^[[:space:]]*$"))))

;; 好きなキーバインド（例: C-c d）に割り当てる場合
(global-set-key (kbd "C-c d") 'kf:delete-empty-lines-region)

(defun kf:replace-buffer-with-clipboard ()
  "バッファの全内容を削除し、クリップボードの内容で完全に置き換えます。"
  (interactive)
  (widen)
  (delete-region (point-min) (point-max))
  (clipboard-yank))

;; 例: C-c v にショートカットキーを割り当てる場合
(global-set-key (kbd "C-c v") 'kf:replace-buffer-with-clipboard)

;; GUID: kf12img-around-ironclad-20261110
;; ========================================================================
;; 画像モード：内部フック誤爆・型エラーを完全封殺する `around` アドバイス構成
;; ========================================================================

(defun kf:image-visit-ocr-safe-engine ()
  "カレントバッファがJPEGの場合に、型エラーの余地を残さず安全に右画面へ同期します。"
  (when (and buffer-file-name
             (derived-mode-p 'image-mode)
             (string-match-p (rx "." (or "jpeg" "jpg") eos) (downcase buffer-file-name)))
    (let* ((original-window (selected-window))
           (base-name (file-name-base buffer-file-name))
           (dir (file-name-directory buffer-file-name))
           (txt-file (file-name-concat dir "ocr_texts" (concat base-name ".txt")))
           (right-window (window-in-direction 'right)))

      (if (file-exists-p txt-file)
          ;; 【パターン1】対応テキストが存在する場合
          (progn
            (if right-window
                (select-window right-window)
              (split-window-right)
              (other-window 1))
            (find-file txt-file)
            (select-window original-window))

        ;; 【パターン2】存在しない場合：右側の古い画面を完全にパージして安全を確保
        (when right-window
          (delete-window right-window)
          (select-window original-window))))))

(defun kf:image-file-move-around-advisor (orig-fun &rest args)
  "画像移動コマンド（n / p）の実行中、不純な redisplay や内部フックの干渉を
一時的に完全に隔離し、型エラー（Wrong type argument）を物理的に根絶します。"
  ;; 実行された瞬間に、最新のGUIDを静かにエコー
  (message "[GUID: kf:image-file-move-around-advisor-v20261110-perfect]")

  ;; 内部の位置計算フック（post-command-hook 等）の悪影響を、実行中だけ完全にシャットアウト
  (let ((inhibit-redisplay t)
        (inhibit-modification-hooks t)
        (post-command-hook nil)) ; post-command-hook の画像バッファでの暴走をリセット
    (apply orig-fun args))

  ;; 画像切り替えが完全に「着地」したあと、安全な隔離空間から同期関数をトリガー
  (save-window-excursion
    (run-with-idle-timer 0.01 nil #'kf:image-visit-ocr-safe-engine))
  nil)

;; --- アドバイススタックの完全クリーンアップと再結合 ---
(with-eval-after-load 'image-mode
  ;; 旧アドバイスの完全抹消
  (advice-remove 'image-next-file #'kf:image-visit-ocr)
  (advice-remove 'image-previous-file #'kf:image-visit-ocr)
  ;; 新しい「包囲（around）ガード」の強制アタッチ
  (advice-add 'image-next-file :around #'kf:image-file-move-around-advisor)
  (advice-add 'image-previous-file :around #'kf:image-file-move-around-advisor))

;; GUID: kf202611-ai-context-sync-hook-v20261114-manifest-guard
;; ========================================================================
;; AI-CONTEXT 自動エクスポート（マニフェスト記録による完全衝突回避版）
;; ========================================================================

(defcustom kf:ai-context-dir "~/ai-context/"
  "AI-CONTEXT プロパティを持つ Org ファイルのコピー先ディレクトリ。"
  :type 'directory
  :group 'kf-commands)

(defun kf:org-has-ai-context-property-p ()
  "現在のバッファに `#+PROPERTY: AI-CONTEXT'（大文字・小文字不問）が記述されているか判定します。"
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search t))
      (re-search-forward
       (rx line-start
           (zero-or-more (any " \t"))
           "#+property:"
           (zero-or-more (not (any "\n")))
           "AI-CONTEXT"
           (or whitespace line-end))
       nil t))))

(defun kf:sync-org-to-ai-context-on-save ()
  "Org-mode 保存後、#+PROPERTY: AI-CONTEXT があれば指定ディレクトリへコピーします。
通常は『ファイル名.txt』とし、別フォルダの同名ファイルと衝突した場合のみ『親フォルダ名_ファイル名.txt』にします。"
  (when (and (featurep 'org)
             (derived-mode-p 'org-mode)
             buffer-file-name
             (kf:org-has-ai-context-property-p))
    (let* ((target-dir (file-name-as-directory (expand-file-name kf:ai-context-dir)))
           (manifest-file (concat target-dir ".ai-context-manifest.el"))
           (src-path (expand-file-name buffer-file-name))
           (base-name (file-name-base src-path))
           (default-name (concat base-name ".txt"))
           (file-dir (directory-file-name (file-name-directory src-path)))
           (parent-dir-name (file-name-nondirectory file-dir))
           (prefixed-name (if (string-empty-p parent-dir-name)
                              default-name
                            (concat parent-dir-name "_" default-name)))
           ;; マニフェスト（(出力ファイル名 . 元ファイルフルパス) の連想リスト）を読み込み
           (manifest (when (file-exists-p manifest-file)
                       (with-temp-buffer
                         (insert-file-contents manifest-file)
                         (read (current-buffer)))))
           (dest-name nil))

      (unless (file-directory-p target-dir)
        (make-directory target-dir t))

      ;; 1. すでにこの元ファイル（src-path）が登録済みなら、以前と同じ出力ファイル名を維持
      (let ((existing-entry (rassoc src-path manifest)))
        (if existing-entry
            (setq dest-name (car existing-entry))
          ;; 2. 新規ファイルの場合、default-name が未使用（または物理ファイルが存在しない）なら default-name を採用
          (let ((owner-of-default (cdr (assoc default-name manifest))))
            (if (or (null owner-of-default)
                    (string= owner-of-default src-path)
                    (not (file-exists-p (concat target-dir default-name))))
                (setq dest-name default-name)
              ;; 3. すでに別ファイルが default-name を占有している場合のみ、親フォルダ名を付与
              (setq dest-name prefixed-name)))))

      ;; マニフェストを更新して保存
      (setf (alist-get dest-name manifest nil nil #'string=) src-path)
      (with-temp-file manifest-file
        (prin1 manifest (current-buffer)))

      ;; 物理ファイルをコピー
      (copy-file src-path (concat target-dir dest-name) t)
      (message "[AI-CONTEXT] %s として同期コピーしました。" dest-name))))

(with-eval-after-load 'org
  (add-hook 'after-save-hook #'kf:sync-org-to-ai-context-on-save))

;; GUID: kf202611-lazarus-lazbuild-compile
(defun kf:lazarus-build-project ()
  "カレントディレクトリから上位へ .lpi ファイルを探し、lazbuild で非同期ビルドします。"
  (interactive)
  (message "[GUID: kf:lazarus-build-project-v20261120]")
  (let* ((lpi-dir (locate-dominating-file
                   default-directory
                   (lambda (dir)
                     (directory-files dir nil (rx ".lpi" eos)))))
         (lpi-file (and lpi-dir
                        (car (directory-files lpi-dir t (rx ".lpi" eos))))))
    (if lpi-file
        (let ((default-directory lpi-dir)
              (compile-command (format "lazbuild %s" (shell-quote-argument lpi-file))))
          (call-interactively 'compile))
      (user-error "上位ディレクトリに .lpi プロジェクトファイルが見つかりません"))))

(with-eval-after-load 'pascal-ts-mode
  (define-key pascal-ts-mode-map (kbd "C-c C-c") #'kf:lazarus-build-project))

;; GUID: kf202611-consult-ripgrep-at-point
(defun kf:consult-ripgrep-at-point ()
  "選択範囲、またはカーソル配下の識別子（シンボル）を初期クエリとして consult-ripgrep を起動します。"
  (interactive)
  (message "[GUID: kf:consult-ripgrep-at-point-v20261120]")
  (let ((initial (if (use-region-p)
                     (buffer-substring-no-properties (region-beginning) (region-end))
                   (thing-at-point 'symbol t))))
    (consult-ripgrep nil initial)))

;; 既存の M-s r (consult-ripgrep) の隣、M-s R にバインド（お好みで変更可）
(global-set-key (kbd "M-s R") #'kf:consult-ripgrep-at-point)


;; GUID: kf202611-jedi-code-formatter-integration-v3
(defun kf:pascal-jcf-format-buffer ()
  "Lazarus の JEDI Code Formatter (jcf) を呼び出し、現在の Pascal バッファを整形します。"
  (interactive)
  (message "[GUID: kf:pascal-jcf-format-buffer-v20261120-v3]")
  (if (not (executable-find "jcf"))
      (user-error "jcf コマンドが見つかりません。~/.local/bin/jcf を確認してください")
    (let* ((target-buf (current-buffer))
           (orig-point (point))
           (orig-window-start (window-start))
           (tmp-file (make-temp-file "emacs-jcf-" nil ".pas"))
           (cfg-file (expand-file-name "~/.lazarus/jcfsettings.cfg"))
           (args (append
                  (when (file-exists-p cfg-file)
                    (list (concat "-config=" cfg-file)))
                  (list "-clarify" "-inplace" "-y" tmp-file))))
      (unwind-protect
          (progn
            (write-region (point-min) (point-max) tmp-file nil 'silent)
            (let ((out-str "")
                  (exit-code nil))
              (with-temp-buffer
                (setq exit-code (apply #'call-process "jcf" nil t nil args))
                (setq out-str (string-trim (buffer-string))))
              (if (eq exit-code 0)
                  (let ((fmt-buf (generate-new-buffer " *jcf-fmt*")))
                    (unwind-protect
                        (progn
                          (with-current-buffer fmt-buf
                            (insert-file-contents tmp-file))
                          (with-current-buffer target-buf
                            (if (string= (buffer-string)
                                         (with-current-buffer fmt-buf (buffer-string)))
                                (message "JCF: すでに整形済みです。")
                              (replace-buffer-contents fmt-buf)
                              (goto-char (min orig-point (point-max)))
                              (set-window-start (selected-window) orig-window-start)
                              (message "JEDI Code Formatter で整形しました。"))))
                      (when (buffer-live-p fmt-buf)
                        (kill-buffer fmt-buf))))
                (message "JCF 整形エラー (終了コード %s): %s" exit-code out-str))))
        (when (file-exists-p tmp-file)
          (delete-file tmp-file))))))
;; pascal-ts-mode に Emacs 流のフォーマットキーをバインド
(with-eval-after-load 'pascal-ts-mode
  (define-key pascal-ts-mode-map (kbd "C-c C-f") #'kf:pascal-jcf-format-buffer)
  (define-key pascal-ts-mode-map (kbd "C-M-\\")  #'kf:pascal-jcf-format-buffer))

;; GUID: kf202611-fpc-lazbuild-compilation-error-rx
(defun kf:setup-fpc-compilation-parser ()
  "Free Pascal / lazbuild の出力形式 (path(line,col) Error/Warning/Note:) を
`compilation-mode' および `consult-compile-error' に認識させます。"
  (message "[GUID: kf:setup-fpc-compilation-parser-v20261126]")
  (with-eval-after-load 'compile
    ;; 1. Free Pascal / lazbuild 用エラー正規表現（rx構文）
    ;; 形式例: /path/to/unit1.pas(42,15) Error: Identifier not found "Foo"
    (let ((fpc-error-rx
           (rx line-start
               ;; グループ1: ファイルパス（括弧の前まで。先頭の空白は除外）
               (group (not (any " \t\n("))
                      (zero-or-more (not (any "\n("))))
               "("
               ;; グループ2: 行番号
               (group (one-or-more digit))
               ","
               ;; グループ3: 列番号
               (group (one-or-more digit))
               ")"
               (one-or-more space)
               (or
                ;; グループ4: Fatal / Error（エラー扱い）
                (group (or "Fatal" "Error"))
                ;; グループ5: Warning（警告扱い）
                (group "Warning")
                ;; グループ6: Note / Hint（情報扱い）
                (group (or "Note" "Hint")))
               ":")))
      ;; 既存の同名エントリがあれば削除してから先頭へ登録（最優先マッチ）
      (setq compilation-error-regexp-alist-alist
            (assq-delete-all 'fpc-lazbuild compilation-error-regexp-alist-alist))
      (add-to-list 'compilation-error-regexp-alist-alist
                   `(fpc-lazbuild ,fpc-error-rx 1 2 3 (5 . 6)))
      (add-to-list 'compilation-error-regexp-alist 'fpc-lazbuild))

    ;; 2. M-n / M-p で Hint/Note/Warning を飛ばし、Error/Fatal のみを巡回する設定
    ;; (0 = すべて移動, 1 = Info/Hintをスキップ, 2 = WarningもスキップしErrorのみ)
    (setq compilation-skip-threshold 2)))

;; 起動時（または compile ロード時）に有効化
(kf:setup-fpc-compilation-parser)

;; GUID: kf202611-lazarus-register-unit-to-lpi
(defun kf:lazarus-extract-unit-name (pas-file)
  "PAS-FILE の先頭付近から `unit <UnitName>;' 宣言を抽出し、正確な大文字・小文字のユニット名を返します。
見つからない場合はファイル名（拡張子なし）を返します。"
  (let ((fallback (file-name-base pas-file)))
    (if (not (file-exists-p pas-file))
        fallback
      (with-temp-buffer
        (insert-file-contents pas-file nil 0 4096)
        (goto-char (point-min))
        (let ((case-fold-search t))
          (if (re-search-forward
               (rx line-start
                   (zero-or-more space)
                   "unit"
                   (one-or-more space)
                   (group (one-or-more (any alnum "_.")))
                   (zero-or-more space)
                   ";")
               nil t)
              (match-string-no-properties 1)
            fallback))))))

(defun kf:lazarus-register-unit-to-lpi ()
  "現在アクティブな Pascal ファイルをプロジェクトの .lpi ファイルに登録します。
すでに同じ相対パスが登録されている場合は何もせず通知します。"
  (interactive)
  (message "[GUID: kf:lazarus-register-unit-to-lpi-v20261126]")
  (let ((pas-file (buffer-file-name)))
    (unless pas-file
      (user-error "現在のバッファはファイルに関連付けられていません"))
    (unless (string-match-p (rx "." (or "pas" "pp" "p" "inc") eos) (downcase pas-file))
      (user-error "現在のバッファは登録対象の Pascal ユニットファイル (.pas/.pp/.inc) ではありません"))
    (let* ((lpi-dir (locate-dominating-file
                     default-directory
                     (lambda (dir)
                       (directory-files dir nil (rx ".lpi" eos)))))
           (lpi-file (and lpi-dir
                          (car (directory-files lpi-dir t (rx ".lpi" eos))))))
      (unless lpi-file
        (user-error "上位ディレクトリに .lpi プロジェクトファイルが見つかりません"))
      ;; .lpi からの相対パス（Windows互換の / 区切り）と unit 名を取得
      (let* ((rel-path (file-relative-name pas-file lpi-dir))
             (unit-name (kf:lazarus-extract-unit-name pas-file))
             (is-inc (string-match-p (rx ".inc" eos) (downcase pas-file)))
             (already-registered nil))
        (with-temp-buffer
          (insert-file-contents lpi-file)
          (goto-char (point-min))
          ;; 1. すでに登録済みかチェック（大文字・小文字を区別せず比較）
          (let ((case-fold-search t))
            (when (re-search-forward
                   (rx "<Filename"
                       (one-or-more space)
                       "Value=\""
                       (literal rel-path)
                       "\"")
                   nil t)
              (setq already-registered t)))
          (if already-registered
              (message "LPI確認: '%s' はすでに %s に登録されています。"
                       rel-path (file-name-nondirectory lpi-file))
            ;; 2. <Units> セクションを探して新規 <Unit> エントリを挿入
            (goto-char (point-min))
            (unless (search-forward "</Units>" nil t)
              (user-error "%s 内に </Units> タグが見つかりません"
                          (file-name-nondirectory lpi-file)))
            (let ((insert-pos (match-beginning 0)))
              ;; 直前の行のインデント幅を取得して合わせる
              (save-excursion
                (goto-char insert-pos)
                (beginning-of-line)
                (let* ((units-indent (if (looking-at (rx (group (zero-or-more (any " \t")))))
                                         (match-string 1)
                                       "    "))
                       (unit-indent (concat units-indent "  "))
                       (prop-indent (concat unit-indent "  ")))
                  (goto-char insert-pos)
                  (insert (format "%s<Unit>\n" unit-indent))
                  (insert (format "%s<Filename Value=\"%s\"/>\n" prop-indent rel-path))
                  (insert (format "%s<IsPartOfProject Value=\"True\"/>\n" prop-indent))
                  (unless is-inc
                    (insert (format "%s<UnitName Value=\"%s\"/>\n" prop-indent unit-name)))
                  (insert (format "%s</Unit>\n" unit-indent))))
              ;; 3. もし <Units> 直下に <Count Value="N"/> があれば N+1 に更新
              (save-excursion
                (goto-char (point-min))
                (when (re-search-forward
                       (rx "<Units>"
                           (zero-or-more (any " \t\n\r"))
                           "<Count"
                           (one-or-more space)
                           "Value=\""
                           (group (one-or-more digit))
                           "\"/>")
                       nil t)
                  (let ((new-count (1+ (string-to-number (match-string 1)))))
                    (replace-match (number-to-string new-count) t t nil 1))))
              ;; 4. .lpi ファイルを上書き保存（開いているバッファがあれば revert 連携）
              (write-region (point-min) (point-max) lpi-file nil 'silent)
              (let ((lpi-buf (find-buffer-visiting lpi-file)))
                (when (and lpi-buf (not (buffer-modified-p lpi-buf)))
                  (with-current-buffer lpi-buf
                    (revert-buffer t t t))))
              (message "LPI登録完了: '%s' (UnitName: %s) を %s に追加しました。"
                       rel-path unit-name (file-name-nondirectory lpi-file)))))))))

;; pascal-ts-mode にキーバインドを割り当て（例: C-c C-a でプロジェクトへ追加）
(with-eval-after-load 'pascal-ts-mode
  (define-key pascal-ts-mode-map (kbd "C-c C-a") #'kf:lazarus-register-unit-to-lpi))

;; GUID: kf202611-emacs-theme-to-lazarus-xml-v1
(defun kf:color-to-lazarus-bgr-int (color-spec)
  "Emacs の色名または #RRGGBB を Lazarus (TColor) の BGR 10進整数文字列に変換します。"
  (let ((rgb (and (stringp color-spec)
                  (not (string= color-spec "unspecified"))
                  (color-values color-spec))))
    (if (not rgb)
        "clNone"
      (let ((r (ash (nth 0 rgb) -8))
            (g (ash (nth 1 rgb) -8))
            (b (ash (nth 2 rgb) -8)))
        (number-to-string (+ (ash b 16) (ash g 8) r))))))

(defun kf:face-lazarus-attrs (face &optional fallback-fg fallback-bg)
  "FACE から Lazarus XML 用の Background / Foreground / Style 属性文字列を生成します。"
  (let* ((fg-raw (face-attribute face :foreground nil t))
         (bg-raw (face-attribute face :background nil t))
         (weight (face-attribute face :weight nil t))
         (slant  (face-attribute face :slant nil t))
         (fg (if (and (stringp fg-raw) (not (string= fg-raw "unspecified")))
                 (kf:color-to-lazarus-bgr-int fg-raw)
               fallback-fg))
         (bg (if (and (stringp bg-raw) (not (string= bg-raw "unspecified")))
                 (kf:color-to-lazarus-bgr-int bg-raw)
               fallback-bg))
         (bold-p (memq weight '(bold extra-bold ultra-bold semi-bold)))
         (italic-p (memq slant '(italic oblique)))
         (style (cond ((and bold-p italic-p) "fsBold,fsItalic")
                      (bold-p "fsBold")
                      (italic-p "fsItalic")
                      (t nil))))
    (concat
     (when (and bg (not (string= bg "clNone"))) (format " Background=\"%s\"" bg))
     (when (and fg (not (string= fg "clNone"))) (format " Foreground=\"%s\"" fg))
     (when style (format " Style=\"%s\"" style)))))

(defun kf:lazarus-build-scheme-xml (scheme-name)
  "現在の Emacs フェイス設定から Lazarus userschemes 用の XML 文字列を構築します。"
  (let* ((def-attrs (kf:face-lazarus-attrs 'default))
         (sel-attrs (kf:face-lazarus-attrs 'region))
         (cur-attrs (kf:face-lazarus-attrs 'hl-line))
         (ln-attrs  (kf:face-lazarus-attrs 'line-number))
         (kw-attrs  (kf:face-lazarus-attrs 'font-lock-keyword-face))
         (str-attrs (kf:face-lazarus-attrs 'font-lock-string-face))
         (cmt-attrs (kf:face-lazarus-attrs 'font-lock-comment-face))
         (num-attrs (kf:face-lazarus-attrs 'font-lock-constant-face))
         (tag       (format "Scheme%s" scheme-name)))
    (mapconcat
     #'identity
     (list
      "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
      "<CONFIG><Lazarus><ColorSchemes Version=\"11\">"
      (format "<Names Count=\"1\"><Item1 Value=\"%s\"/></Names>" scheme-name)
      (format "<Globals Version=\"11\"><%s>" tag)
      (format "  <ahaDefault%s/>" def-attrs)
      (format "  <ahaGutter%s/>" def-attrs)
      (format "  <ahaLineNumber%s/>" ln-attrs)
      (format "  <ahaTextBlock%s BackPriority=\"7000\" ForePriority=\"7000\"/>" sel-attrs)
      (format "  <ahaLineHighlight%s BackPriority=\"500\"/>" cur-attrs)
      (format "</%s></Globals>" tag)
      (format "<LangObjectPascal Version=\"11\"><%s>" tag)
      (format "  <Reserved_word%s/>" kw-attrs)
      (format "  <String%s/>" str-attrs)
      (format "  <Comment%s/>" cmt-attrs)
      (format "  <Directive%s/>" cmt-attrs)
      (format "  <IDE_Directive%s/>" cmt-attrs)
      (format "  <Number%s/>" num-attrs)
      (format "</%s></LangObjectPascal>" tag)
      "</ColorSchemes></Lazarus></CONFIG>\n")
     "\n")))

(defun kf:export-theme-to-lazarus (&optional name)
  "現在アクティブな Emacs カラーテーマを ~/.lazarus/userschemes/ に XML 出力します。"
  (interactive
   (list (read-string "Lazarus Scheme Name (英数字のみ): "
                      (if custom-enabled-themes
                          (replace-regexp-in-string
                           (rx (not alnum)) ""
                           (symbol-name (car custom-enabled-themes)))
                        "EmacsCurrent"))))
  (message "[GUID: kf:export-theme-to-lazarus-v20261130]")
  (let* ((clean-name (replace-regexp-in-string (rx (not alnum)) "" name))
         (scheme-name (if (string-empty-p clean-name) "EmacsCurrent" clean-name))
         (dir (expand-file-name "~/.lazarus/userschemes"))
         (out-file (expand-file-name (format "%s.xml" scheme-name) dir)))
    (unless (file-directory-p dir)
      (make-directory dir t))
    (with-temp-file out-file
      (insert (kf:lazarus-build-scheme-xml scheme-name)))
    (message "Lazarus カラースキームを出力しました: %s" out-file)))


;; GUID: kf202611-repomix-project-runner
(defun kf:repomix-project-root ()
  "現在のバッファからプロジェクトルートディレクトリを取得します。"
  (or (and (fboundp 'projectile-project-root)
           (projectile-project-root))
      (locate-dominating-file
       default-directory
       (lambda (dir)
         (or (file-exists-p (expand-file-name ".git" dir))
             (directory-files dir nil (rx ".lpi" eos)))))
      default-directory))

(defun kf:save-project-modified-buffers (proj-root)
  "PROJ-ROOT 配下に属する未保存のファイルバッファをすべて保存します。"
  (let ((root-expanded (file-name-as-directory (expand-file-name proj-root))))
    (dolist (buf (buffer-list))
      (let ((file (buffer-file-name buf)))
        (when (and file
                   (buffer-modified-p buf)
                   (string-prefix-p root-expanded (expand-file-name file)))
          (with-current-buffer buf
            (save-buffer)))))))

;; GUID: kf202611-repomix-project-runner-v2
(defcustom kf:repomix-default-style "json"
  "引数なしで `kf:repomix-project' を実行した際のデフォルト出力フォーマット。"
  :type '(choice (const "json")
                 (const "markdown")
                 (const "xml")
                 (const "plain"))
  :group 'kf-commands)

(defun kf:repomix-read-style ()
  "ミニバッファで repomix の出力フォーマットを選択して返します。"
  (completing-read
   "Repomix output style: "
   '("json" "markdown" "xml" "plain")
   nil t nil nil kf:repomix-default-style))

(defun kf:repomix-project (&optional style)
  "カレントプロジェクト内の未保存バッファを保存後、プロジェクトルートで repomix を実行します。
前置引数（C-u）付きで呼び出した場合はミニバッファからフォーマットを選択できます。"
  (interactive
   (list (when current-prefix-arg
           (kf:repomix-read-style))))
  (message "[GUID: kf:repomix-project-v20261126-v2]")
  (let* ((fmt (or style kf:repomix-default-style))
         (proj-root (kf:repomix-project-root))
         (default-directory (file-name-as-directory (expand-file-name proj-root)))
         (proj-name (file-name-nondirectory (directory-file-name default-directory)))
         (out-file (format "./repomix-%s.%s" proj-name fmt))
         (compile-command
          (format "npx repomix@latest --style %s --top-files-len 200 -o %s"
                  fmt (shell-quote-argument out-file))))
    (kf:save-project-modified-buffers default-directory)
    (compile compile-command)))

;; グローバルキーへの割り当て（例: C-c p r でプロジェクト全体の repomix を実行）
(global-set-key (kbd "C-c p r") #'kf:repomix-project)


(message "kf-command loaded...")
(provide 'kf-command)
