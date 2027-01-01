;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; ここに個人設定を記述してください！このファイルを変更した後に 'doom
;; sync' を実行する必要はありません！


;; 一部の機能では、GPG設定、メールクライアント、ファイルテンプレート、
;; スニペットなどで、ユーザーを識別するためにこれを使用します。オプションです。
;; (setq user-full-name "John Doe"
;;       user-mail-address "john@doe.com")

;; Doomでフォントを制御するための5つの（オプション）変数が用意されています：
;;
;; - `doom-font' -- 使用するメインフォント
;; - `doom-variable-pitch-font' -- 非等幅フォント（該当する場合）
;; - `doom-big-font' -- `doom-big-font-mode' で使用；プレゼンテーションや
;;   ストリーミングに使用
;; - `doom-symbol-font' -- シンボル用
;; - `doom-serif-font' -- `fixed-pitch-serif' フェイス用
;;
;; これらが受け入れる値のドキュメントと例については、'C-h v doom-font' を参照してください。
;; 例：
;;
;;(setq doom-font (font-spec :family "Fira Code" :size 12 :weight 'semi-light)
;;      doom-variable-pitch-font (font-spec :family "Fira Sans" :size 13))
;;
;; フォントが見つからない場合は、'M-x describe-font' で検索し、
;; `M-x eval-region' でelispコードを実行し、'M-x doom/reload-font' で
;; フォント設定を更新してください。それでもEmacsがフォントを見つけられない場合は、
;; 正しくインストールされていない可能性があります。フォントの問題はDoomの問題ではありません！

(setq doom-font (font-spec :family "UDEV Gothic NF" :size (if (featurep :system 'windows) 26 16)))

;; テーマを読み込む方法は2つあります。どちらもテーマがインストールされて
;; 利用可能であることを前提としています。`doom-theme' を設定するか、
;; `load-theme' 関数で手動でテーマを読み込むことができます。これがデフォルトです：
(setq doom-theme 'doom-nord)

;; これは行番号のスタイルを決定します。`nil' に設定すると、行番号は
;; 無効になります。相対行番号の場合は、これを `relative' に設定してください。
(setq display-line-numbers-type nil)

;; 環境差分フラグ（.personal）は org-directory より先に読む
(load! "lib/flags")

;; ノートリポジトリ。仕事環境は同じ構成の notes-work を使う（パスは仮）
(defvar my/notes-directory
  (file-name-as-directory
   (expand-file-name
    (if my/personal-environment
        "~/ghq/github.com/hushin/notes/"
      "~/ghq/github.com/hushin/notes-work/"))))

;; 家族用ノートリポジトリ（個人環境のみ。未 clone でもエラーにはしない）
(defvar my/family-notes-directory
  (when my/personal-environment
    (file-name-as-directory
     (expand-file-name "~/ghq/github.com/hushin/family-notes/"))))

;; `org' を使用していて、orgファイルを以下のデフォルトの場所に置きたくない場合は、
;; `org-directory' を変更してください。orgが読み込まれる前に設定する必要があります！
(setq org-directory my/notes-directory)
(setq org-roam-directory org-directory)
;; org-roam-directory からの相対パスと照合されるので、先頭の archives/ も拾う
(setq org-roam-file-exclude-regexp "\\(?:^\\|/\\)archives/")

;; パッケージを再設定する際は、設定を `after!' ブロックで囲むようにしてください。
;; そうしないと、Doomのデフォルト設定が上書きされる可能性があります。例：
;;
;;   (after! PACKAGE
;;     (setq x y))
;;
;; このルールの例外：
;;
;;   - ファイル/ディレクトリ変数の設定（`org-directory' など）
;;   - パッケージが読み込まれる前に設定することが明示的に指示されている変数の設定
;;     （ドキュメントを参照するには 'C-h v VARIABLE' を使用）
;;   - doom変数の設定（'doom-' または '+' で始まる変数）
;;
;; Doomの設定に役立つ追加の関数/マクロをご紹介します。
;;
;; - `load!' このファイルに相対的な外部の*.elファイルを読み込む
;; - `use-package!' パッケージを設定する
;; - `after!' パッケージが読み込まれた後にコードを実行する
;; - `add-load-path!' このファイルに相対的なディレクトリを `load-path' に追加する
;;   Emacsは `require' や `use-package' でパッケージを読み込む際に `load-path' を検索します
;; - `map!' 新しいキーをバインドする
;;
;; これらの関数/マクロの情報を取得するには、ハイライトされたシンボルにカーソルを
;; 移動して 'K' を押してください（non-evilユーザーは 'C-c c k' を押す）。
;; 使用方法のデモを含むドキュメントが開きます。
;; または、`C-h o' を使用してシンボル（関数、変数、フェイスなど）を検索することもできます。
;;
;; 'gd'（または 'C-c c d'）を試して定義にジャンプし、実装方法を確認することもできます。

;; Application key を Super キーとして認識させる（Windows用）
(when (featurep :system 'windows)
  ;; Application key（メニューキー）をSuperキーとしてマッピング
  (setq w32-apps-modifier 'super)

  ;; MacライクなSuper（Cmd）キーバインド
  (map!
   :g "s-c" #'kill-ring-save      ; Cmd-C (copy)
   :g "s-v" #'yank                ; Cmd-V (paste)
   :g "s-x" #'kill-region         ; Cmd-X (cut)
   :g "s-z" #'undo                ; Cmd-Z (undo)
   :g "s-Z" #'redo                ; Cmd-Shift-Z (redo)
   :g "s-s" #'save-buffer         ; Cmd-S (save)
   :g "s-a" #'mark-whole-buffer   ; Cmd-A (select all)
   :g "s-f" #'isearch-forward     ; Cmd-F (find)
   :g "s-n" #'+default/new-buffer ; Cmd-N (new)
   :g "s-o" #'find-file           ; Cmd-O (open)
   :g "s-w" #'kill-current-buffer ; Cmd-W (close)
   :g "s-q" #'save-buffers-kill-emacs ; Cmd-Q (quit)
   ))

;; Ctrl-h
;(map! "C-h" 'delete-backward-char)

;; delete character without yanking
(map! :n "x" 'delete-char)

;; leader key
(setq evil-snipe-override-evil-repeat-keys nil)
(setq doom-localleader-key ",")
(setq doom-localleader-alt-key "M-,")

;; Disable exit confirmation.
(setq confirm-kill-emacs nil)

;; org-mode の日付を英語にする
(setq system-time-locale "C")
;; UTF-8をデフォルトのエンコーディングとして設定
(prefer-coding-system 'utf-8)
(set-default-coding-systems 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)
(when (featurep :system 'windows)
  ;; Windows 用のクリップボード設定
  (set-selection-coding-system 'utf-16le-dos)
  ;; Windows search-project で 日本語で検索できるようにする
  (defun advice:with-japanese-coding-system (orig-fun &rest args)
    (let ((coding-system-for-write 'cp932))
      (apply orig-fun args)))
  (advice-add '+default/search-project :around 'advice:with-japanese-coding-system)
  ;; Windows の compile は stdin をパイプで開いたままにし、bin/doom は stdin が端末でないと EOF まで
  ;; 読むので doom/reload が止まる。起動直後に EOF を送る
  (defadvice! +doom-reload-close-stdin-a (fn &rest args)
    :around #'doom/reload
    (add-hook 'compilation-start-hook #'process-send-eof)
    (unwind-protect (apply fn args)
      (remove-hook 'compilation-start-hook #'process-send-eof))))

(setq calendar-week-start-day 1)
;; Displaying week numbers in calendar
(copy-face 'font-lock-constant-face 'calendar-iso-week-face)
(set-face-attribute 'calendar-iso-week-face nil
                    :height 1.0
                    :foreground "gray50")
(setq calendar-intermonth-text
  '(propertize
     (format "w%2d"
       (car
         (calendar-iso-from-absolute
           (calendar-absolute-from-gregorian
             (list month (- day (1- calendar-week-start-day)) year)))))
     'font-lock-face 'calendar-iso-week-face))

(setq markdown-fontify-code-blocks-natively t)

;; ファイル操作関数
(load! "lib/file-operations")

;; 家族用ノート (family-notes) の閲覧・作成・編集補助
(load! "lib/family-notes")

;; org-agenda 設定
(load! "lib/org-agenda-config")

;; notes リポジトリの Git 自動同期
(load! "lib/notes-git")

;; アーカイブを archives/ 配下の別ファイルへ逃がす（org を起動時に読ませない）
(after! org
  (load! "lib/notes-archive"))

;; after! の中で束縛すると、Doom が org / org-roam を遅延読み込みするまで
;; （起動後 20 秒以上）キーが無い。コマンドを autoload にして押したときに読む
(autoload 'org-roam-buffer-toggle "org-roam" nil t)
(autoload 'org-roam-dailies-map "org-roam-dailies" nil t 'keymap)
(autoload 'org-roam-dailies-goto-previous-note "org-roam-dailies" nil t)
(autoload 'org-roam-dailies-goto-next-note "org-roam-dailies" nil t)
;; lib/org-db は after! org-roam で読むので、org-roam を読めば定義される
(autoload 'my/db-open "org-roam" nil t)
(autoload 'my/db-open-rez "org-roam" nil t)

;; org-roam はファイル先頭の :ID: だけでなく、ID 付きの見出しもノードとして索引する。
;; そのため areas/ projects/ gtd/ の TODO タスク見出しが `C-c n f' の候補に混ざる。
;; ファイル自身のノード（level 0）だけを通す述語で除外する。
(defun my/org-roam--file-node-p (node)
  "NODE がファイル自身（level 0）のノードなら non-nil。
level 0 のノードはファイル先頭の :ID: を持つ org-roam 管理ファイルのみ。"
  (zerop (org-roam-node-level node)))

(defun my/org-roam-node-find (&optional other-window initial-input)
  "`org-roam-node-find' の候補を org-roam 管理ファイル（level 0）だけに絞る。
見出しノードまで含めた従来の一覧は `M-x org-roam-node-find' で出せる。"
  (interactive "P")
  (org-roam-node-find other-window initial-input #'my/org-roam--file-node-p))

(cl-defun my/org-roam-node-insert (&optional filter-fn &key templates info)
  "`org-roam-node-insert' の候補を org-roam 管理ファイル（level 0）だけに絞る。
見出しノードまで含めた従来の一覧は `M-x org-roam-node-insert' で出せる。"
  (interactive)
  (org-roam-node-insert (or filter-fn #'my/org-roam--file-node-p)
                        :templates templates
                        :info info))

(map!
  "C-c a" #'org-agenda
  "C-c c" #'org-capture
  "C-c n l" #'org-roam-buffer-toggle
  "C-c n f" #'my/org-roam-node-find
  "C-c l" #'org-roam-dailies-goto-today
  "C-c d" #'org-roam-dailies-map
  :n "[ D" #'org-roam-dailies-goto-previous-note
  :n "] D" #'org-roam-dailies-goto-next-note
  )
;; org-roam のファイル群を database として見る
(map! :leader
      :desc "Database view" "n D" #'my/db-open
      :desc "Resonance Calendar" "n R" #'my/db-open-rez)

(defvar my/org-auto-save--running nil
  "`my/org-auto-save-buffers-h' の多重実行を防ぐフラグ。")

(defun my/org-auto-save-buffers-h ()
  "auto-save のタイミングで、確認なしに保存できる org バッファだけを保存する。
`org-save-all-org-buffers' はディスク側が更新されたバッファで y-or-n-p を出し、
その入力待ちの間に auto-save が再び走って再帰し、max-lisp-eval-depth に達する。"
  (unless my/org-auto-save--running
    (let ((my/org-auto-save--running t))
      (dolist (buf (buffer-list))
        (with-current-buffer buf
          (when (and (derived-mode-p 'org-mode)
                     buffer-file-name
                     (buffer-modified-p))
            (if (and (verify-visited-file-modtime buf)
                     (file-writable-p buffer-file-name)
                     ;; 他の Emacs がロックしていると確認が出る
                     (memq (file-locked-p buffer-file-name) '(nil t)))
                (let ((inhibit-message t))
                  (with-demoted-errors "org auto-save: %S"
                    (save-buffer)))
              (message "org auto-save: %s はディスク側で変更されたため保存を見送りました"
                       (buffer-name)))))))))

(after! org
  (setq org-todo-keywords
    (quote ((sequence "TODO(t)" "NEXT(n)" "|" "DONE(d)")
             (sequence "WAITING(w/!)" "|" "CANCELED(c/!)"))))
  (setq org-log-done 'time)
  ; タグが子見出しに継承されるのを防ぐ( "@" 始まりのタグは例外)
  (setq org-use-tag-inheritance "^@")

  ; auto save: 3 秒手が止まったら org バッファを保存する
  (add-hook 'auto-save-hook #'my/org-auto-save-buffers-h)
  (defvar my/org-auto-save--idle-timer nil)
  (when (timerp my/org-auto-save--idle-timer)
    (cancel-timer my/org-auto-save--idle-timer))
  (setq my/org-auto-save--idle-timer
        (run-with-idle-timer 3 t #'my/org-auto-save-buffers-h))
  ; 見出し入れるときは空行を入れない
  (setq org-blank-before-new-entry '((heading . nil) (plain-list-item . nil)))
  ;; プロパティの許可値は lib/org-db-config.el の select 列から補完する

  (setq org-capture-templates
    '(
       ("t" "Task" entry (file+headline "gtd/inbox.org" "Inbox")
         "* TODO %? \nCREATED: %U\n %i")
       ("n" "Task NEXT" entry (file+headline "gtd/inbox.org" "Inbox")
         "* NEXT %? \nCREATED: %U\n %i ")
       ("T" "Task from protocol" entry (file+headline "gtd/inbox.org" "Inbox")
         "* TODO %? [[%:link][%:description]] \nCREATED: %U\n%i\n\n")
       ("L" "ReadItLater" entry (file+headline "gtd/read-it-later.org" "ReadItLater")
         "* TODO %? [[%:link][%:description]] \nCREATED: %U\n%i\n")
       ))
  (my/family-notes-register-capture-templates)


  ;; 深夜 3 時までを「今日」として扱う（org-agenda / org-roam-dailies 等）
  (setq org-extend-today-until 3)
  (setq org-startup-with-inline-images t)

  (setq org-M-RET-may-split-line '((item . t)))
  ;; export周りの設定
  (setq org-export-with-toc nil)
  (setq org-export-with-section-numbers nil)
  (setq org-export-with-creator nil)
  (setq org-use-sub-superscripts nil)
  (setq org-export-with-sub-superscripts nil)

  (load! "lib/task-collection")
  (load! "lib/org-bullet-functions")
  (load! "lib/org-prompt-path")
  (load! "lib/org-task-week")
  )

(map! :after evil-org
  :map evil-org-mode-map
  :ni "C-<return>" #'org-insert-heading-respect-content
  :ni "C-S-<return>" #'org-insert-todo-heading-respect-content
  :ni "M-<left>" #'org-metaleft
  :ni "M-<right>" #'org-metaright
  )

(after! evil-org
  (remove-hook 'org-tab-first-hook #'+org-cycle-only-current-subtree-h)
  )

(after! org-roam
  (map!
    :map org-mode-map
    "C-c n i" #'my/org-roam-node-insert
    "C-M-i" #'completion-at-point
    )
  (setq org-roam-completion-everywhere nil)

  ;; 元実装は file-truename を 1 ファイル 2 回呼ぶ。Windows では 1 回 1ms 超かかり、
  ;; 初回の org-roam-db-sync（agenda の Focus など）が org-roam-list-files で 8 秒止まる
  (defadvice! my/org-roam-descendant-of-p-a (a b)
    :override #'org-roam-descendant-of-p
    (when (and a b)
      (let ((a (replace-regexp-in-string "^\\([A-Za-z]\\):" 'downcase (expand-file-name a) t t))
            (b (file-name-as-directory
                (replace-regexp-in-string "^\\([A-Za-z]\\):" 'downcase (expand-file-name b) t t))))
        (and (not (string= (file-name-as-directory a) b))
             (string-prefix-p b a)))))

  (setq org-roam-node-display-template
    (format "%s ${doom-hierarchy:*} %s"
      (propertize "${doom-type:15}" 'face 'font-lock-keyword-face)
      (propertize "${doom-tags:10}" 'face '(:inherit org-tag :box nil))))
  ; アーカイブされた見出しを除外
  (setq org-roam-db-node-include-function
        (lambda ()
          (not (org-in-archived-heading-p))))

  (load! "lib/org-roam-templates")
  ;; org-roam の capture テンプレートに org-db の定義を登録する
  (load! "lib/org-db")
  (load! "lib/org-db-config")
  (load! "lib/weekly-review")
  (load! "lib/org-timestamp")
  (load! "lib/org-file-browser")
  )

(after! org-roam-protocol
  (defvar org-capture-link-is-already-stored)
  (defun org-roam-protocol-open-ref (info)
    "Process an org-protocol://roam-ref?ref= style url with INFO."
    (unless (plist-get info :ref)
      (user-error "No ref key provided"))
    (org-roam-plist-map! (lambda (k v)
                           (org-link-decode
                            (if (equal k :ref)
                                (org-protocol-sanitize-uri v)
                              v)))
                         info)
    (when org-roam-protocol-store-links
      (push (list (plist-get info :ref)
                  (plist-get info :title))
            org-stored-links))
    (org-link-store-props :type (and (string-match org-link-plain-re
                                                   (plist-get info :ref))
                                     (match-string 1 (plist-get info :ref)))
                          :link (plist-get info :ref)
                          :annotation (org-link-make-string (plist-get info :ref)
                                                            (or (plist-get info :title)
                                                                (plist-get info :ref)))
                          :initial (or (plist-get info :body) ""))
    (raise-frame)
    (let ((org-capture-link-is-already-stored t))
      (org-roam-capture-
        :keys (plist-get info :template)
        :node (org-roam-node-create :title (plist-get info :title))
        :info (list :ref (plist-get info :ref)
                :body (plist-get info :body)
                ;; 独自の変数を送れるように追加
                :type (plist-get info :type)
                :creator (plist-get info :creator)
                :releaseDate (plist-get info :releaseDate)
                )
        :templates org-roam-capture-ref-templates))
    nil)
  )
(after! server
  (unless (server-running-p)
    (server-start)))

(after! org-download
  (when (featurep :system 'windows)
    (setq org-download-screenshot-method "powershell -c Add-Type -AssemblyName System.Windows.Forms;$image = [Windows.Forms.Clipboard]::GetImage();$image.Save('%s', [System.Drawing.Imaging.ImageFormat]::Png)")
    ;; HACK: `org-download-clipboard' internally overrides
    ;; `org-download-screenshot-method' via a `let' binding, so the above
    ;; setting is ignored. Override the function itself to use PowerShell.
    (defadvice! +org-download-clipboard--powershell (&optional basename)
      :override #'org-download-clipboard
      (interactive)
      (let ((org-download-screenshot-method org-download-screenshot-method))
        (org-id-get-create)
        (org-download-screenshot basename)))))

;; Doom は editorconfig バイナリがあれば使う関数にするが、バイナリは入れておらず、
;; ファイルを開くたびに長い PATH を executable-find する（agenda の初回で約 1 秒）
(after! editorconfig
  (setq editorconfig-get-properties-function #'editorconfig-core-get-properties-hash))

;; r2-uploader (files.zatsuni.dev) に画像を上げて URL のリンクを挿入する。
;; lib/r2-uploader.el は起動時には読まず、コマンドを押したときに読む
(autoload 'r2-uploader-yank-image (file-name-concat doom-user-dir "lib/r2-uploader") nil t)
(autoload 'r2-uploader-insert-file (file-name-concat doom-user-dir "lib/r2-uploader") nil t)
(setq r2-uploader-base-url "https://files.zatsuni.dev")
(map! :after org
      :map org-mode-map
      :localleader
      (:prefix "a"
       :desc "Upload clipboard image (R2)" "y" #'r2-uploader-yank-image
       :desc "Upload file (R2)" "U" #'r2-uploader-insert-file))

;; Org 9.8 の org-link-preview は :preview を持つリンク型しか表示せず、Doom の http(s) 用
;; :image-data-fun はもう呼ばれない。画像 URL は doom-cache-dir に一度だけ落とし、file リンクと
;; 同じ表示処理に渡す
(defun +org-link-preview-url-image (ov path link)
  (when (string-match-p (image-file-name-regexp) path)
    (let* ((url (concat (org-element-property :type link) ":" path))
           (file (file-name-concat doom-cache-dir "org-url-images"
                                   (concat (md5 url) "." (file-name-extension path)))))
      (unless (file-exists-p file)
        (make-directory (file-name-directory file) t)
        (condition-case err
            (url-copy-file url file)
          (error (message "Org image preview: %s: %s" url (error-message-string err))))
        ;; 404 などで画像でない中身が保存されたら捨てる
        (when (and (file-exists-p file) (not (image-type-from-file-header file)))
          (delete-file file)))
      (when (file-exists-p file)
        (org-link-preview-file ov file link)))))
(after! ol
  (dolist (type '("http" "https"))
    (org-link-set-parameters type :preview #'+org-link-preview-url-image)))
;; Doom の RET などは旧 API の org-display-inline-images で画像を出すが、それは file / attachment
;; リンクしか見ないので、:preview を使う org-link-preview-region に回す
(defadvice! +org-display-inline-images-via-link-preview-a (&optional include-linked refresh beg end)
  :override #'org-display-inline-images
  (org-link-preview-region include-linked refresh beg end))

;; r2-uploader のトークンは 1Password の op://Personal/<host>/r2-uploader から読む。
;; ほかの auth-source の検索で op (と生体認証) が走らないよう、r2-uploader だけに絞る。
(use-package! auth-source-1password
  :when (executable-find "op")
  :after auth-source
  :config
  (setq auth-source-1password-vault "Personal"
        auth-source-1password-construct-secret-reference
        (lambda (_backend _type host user _port)
          (when (equal user "r2-uploader")
            (format "%s/%s/%s" auth-source-1password-vault host user))))
  (auth-source-1password-enable))

(use-package! org-super-agenda
  :after org-agenda
  :hook (org-agenda-mode . org-super-agenda-mode)
  :config
  ;; evil keymap https://github.com/alphapapa/org-super-agenda/issues/50
  (setq org-super-agenda-header-map (make-sparse-keymap))
  )
