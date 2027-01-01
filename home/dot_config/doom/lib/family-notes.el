;;; lib/family-notes.el -*- lexical-binding: t; -*-
;;; Commentary:
;; 家族用ノートリポジトリ (family-notes) の閲覧・作成・編集を補助する。
;; 規約は family-notes/AGENTS.md および orgnote の apps/family-web と揃える。
;;
;; 主なコマンド (SPC n F 配下 / C-c n F):
;;   C-c n F   : family-notes のファイルを選んで開く (SPC n F f と同じ)
;;   SPC n F f : family-notes のファイルを選んで開く
;;   SPC n F n : プリセット (meetings / finance / projects / areas / notes) で新規ノート作成
;;   SPC n F m : 家族会議の議事録 (meetings/YYYY/YYYY-MM-DD.org) を開く / 作成
;;   SPC n F k : 家計メモ (finance/YYYY/YYYY-MM.org) を開く / 作成
;;   SPC n F i : gtd/inbox-bot.org を開く
;;   SPC n F r : family-notes のみを候補にして org-refile する
;;   SPC n F d : family-notes のルートディレクトリを dired で開く
;;
;; org-mode では `, r F'・`, s R'、org-agenda-mode では `, R' からも実行できる。

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defvar org-refile-targets)
(defvar org-refile-use-outline-path)
(defvar org-refile-use-cache)
(defvar org-capture-mode)

(defvar my/family-notes-directory nil
  "家族用ノートリポジトリのディレクトリ（個人環境のみ設定）。")

(defvar my/family-notes-refile-maxlevel 3
  "family-notes への refile 対象に含める見出しの最大レベル。")

(defvar my/family-notes-assignee-tags nil
  "family-notes の担当タグ候補（`meta/config.org' の `#+family_tags:' から読み込む）。")

(defvar my/family-notes-skip-tags nil
  "通常アジェンダから除外する担当タグ一覧（`meta/config.org' の `#+family_skip_tags:' から読み込む）。")

(defconst my/family-notes-presets
  '(("meetings" :label "家族会議 (meetings/)" :naming day
     :default-body "* 議題\n- \n* 決めたこと\n- \n")
    ("finance"  :label "家計 (finance/)" :naming month)
    ("projects" :label "プロジェクト (projects/)" :naming slug :with-category t)
    ("areas"    :label "エリア (areas/)" :naming slug :with-category t)
    ("notes"    :label "ノート (notes/)" :naming slug))
  "新規ノート作成のプリセット。orgnote の FAMILY_NOTE_PRESETS と揃える。")

(defun my/family-notes--normalize-path (path)
  "PATH を絶対パス化し、Windows のドライブレターを小文字に揃える。"
  (replace-regexp-in-string
   "^\\([A-Za-z]\\):" #'downcase (expand-file-name path) t t))

(defun my/family-notes-dir ()
  "設定済みかつ存在する `my/family-notes-directory' を末尾スラッシュ付きで返す。無ければ nil。"
  (when (and my/family-notes-directory
             (file-directory-p my/family-notes-directory))
    (file-name-as-directory (expand-file-name my/family-notes-directory))))

(defun my/family-notes--ensure-dir ()
  "存在する `my/family-notes-directory' を返す。無ければ `user-error'。"
  (or (my/family-notes-dir)
      (user-error "family-notes ディレクトリが見つかりません: %s"
                  (or my/family-notes-directory "(未設定)"))))

(defun my/family-notes-file-p (&optional file)
  "FILE（省略時はカレントバッファのファイル）が family-notes 配下なら non-nil。"
  (when-let* ((dir (my/family-notes-dir))
              (target (or file buffer-file-name)))
    (string-prefix-p (file-name-as-directory (my/family-notes--normalize-path dir))
                     (my/family-notes--normalize-path target))))

(defun my/family-notes--file-title (file)
  "FILE の `#+title:' を返す。無ければファイル名。"
  (with-temp-buffer
    (insert-file-contents file nil 0 4096)
    (goto-char (point-min))
    (let ((case-fold-search t))
      (if (re-search-forward "^#\\+title:[ \t]*\\(.+\\)$" nil t)
          (string-trim (match-string-no-properties 1))
        (file-name-nondirectory file)))))

(defun my/family-notes--list-org-files (dir)
  "DIR 配下の *.org を列挙する（. 始まりと archives/ は除く）。"
  (let ((skip-archives (directory-file-name (expand-file-name "archives" dir))))
    (sort
     (directory-files-recursively
      dir "\\.org\\'" nil
      (lambda (subdir)
        (let ((d (directory-file-name subdir)))
          (and (not (string-prefix-p "." (file-name-nondirectory d)))
               (not (string= d skip-archives))))))
     #'string<)))

(defun my/family-notes--build-note-text (title &optional category body)
  "orgnote の `createNoteText' と同じ形式で新規ノートの本文を組み立てる。"
  (require 'org-id)
  (let* ((id (org-id-uuid))
         (trimmed-title (string-trim title))
         (trimmed-cat (string-trim (or category "")))
         (trimmed-body (string-trim-right (or body "")))
         (lines (list ":PROPERTIES:"
                      (format ":ID:       %s" id)
                      ":END:"
                      (format "#+title: %s" trimmed-title))))
    (unless (string-empty-p trimmed-cat)
      (setq lines (append lines (list (format "#+category: %s" trimmed-cat)))))
    (if (string-empty-p trimmed-body)
        (concat (mapconcat #'identity lines "\n") "\n")
      (concat (mapconcat #'identity lines "\n") "\n\n" trimmed-body "\n"))))

(defun my/family-notes--open-or-create (rel-path title &optional category body)
  "family-notes 配下の REL-PATH を開く。無ければ作成してから開く。"
  (let* ((dir (my/family-notes--ensure-dir))
         (abs-path (expand-file-name rel-path dir))
         (existed (file-exists-p abs-path)))
    (unless existed
      (make-directory (file-name-directory abs-path) t)
      (with-temp-file abs-path
        (set-buffer-file-coding-system 'utf-8-unix)
        (insert (my/family-notes--build-note-text title category body))))
    (find-file abs-path)
    (unless existed
      (when (fboundp 'my/org--set-agenda-files)
        (my/org--set-agenda-files))
      (goto-char (point-max))
      (message "family-notes: 作成しました: %s" rel-path))
    abs-path))

(defun my/family-notes--sanitize-slug (raw)
  "RAW をファイル名用の slug に整え、不正なら `user-error'。"
  (let ((s (string-trim (or raw ""))))
    (when (string-suffix-p ".org" s t)
      (setq s (substring s 0 (- (length s) 4))))
    (when (or (string-empty-p s)
              (string-match-p "[/\\\\:]" s)
              (string-prefix-p "." s))
      (user-error "不正なファイル名です: %s" raw))
    s))

;;;###autoload
(defun my/family-notes-find-file (&optional other-window)
  "family-notes 配下の org ファイルをタイトルとパスから選んで開く。
前置引数 OTHER-WINDOW 指定時は別ウィンドウで開く。"
  (interactive "P")
  (let* ((dir (my/family-notes--ensure-dir))
         (files (my/family-notes--list-org-files dir))
         (candidates
          (mapcar (lambda (file)
                    (let ((rel (file-relative-name file dir))
                          (title (my/family-notes--file-title file)))
                      (cons (format "%s  [%s]" title rel) file)))
                  files)))
    (unless candidates
      (user-error "family-notes に org ファイルが見つかりません"))
    (let* ((choice (completing-read "Family note: " candidates nil t))
           (file (cdr (assoc choice candidates))))
      (if other-window
          (find-file-other-window file)
        (find-file file)))))

;;;###autoload
(defun my/family-notes-open-meeting (&optional date)
  "家族会議の議事録 (meetings/YYYY/YYYY-MM-DD.org) を開く（無ければ作成）。
DATE 省略時は対話的に日付を入力する（既定は今日）。"
  (interactive
   (list (read-string "会議の日付 (YYYY-MM-DD): " (format-time-string "%Y-%m-%d"))))
  (let ((d (string-trim (or date (format-time-string "%Y-%m-%d")))))
    (unless (string-match "\\`\\([0-9]\\{4\\}\\)-[0-9]\\{2\\}-[0-9]\\{2\\}\\'" d)
      (user-error "日付は YYYY-MM-DD 形式で入力してください: %s" d))
    (let* ((year (match-string 1 d))
           (rel (format "meetings/%s/%s.org" year d))
           (preset (cdr (assoc "meetings" my/family-notes-presets))))
      (my/family-notes--open-or-create
       rel
       (format "家族会議 %s" d)
       nil
       (plist-get preset :default-body)))))

;;;###autoload
(defun my/family-notes-open-finance (&optional month)
  "家計の月次メモ (finance/YYYY/YYYY-MM.org) を開く（無ければ作成）。
MONTH 省略時は対話的に年月を入力する（既定は今月）。"
  (interactive
   (list (read-string "家計の年月 (YYYY-MM): " (format-time-string "%Y-%m"))))
  (let ((m (string-trim (or month (format-time-string "%Y-%m")))))
    (unless (string-match "\\`\\([0-9]\\{4\\}\\)-[0-9]\\{2\\}\\'" m)
      (user-error "年月は YYYY-MM 形式で入力してください: %s" m))
    (let* ((year (match-string 1 m))
           (rel (format "finance/%s/%s.org" year m)))
      (my/family-notes--open-or-create
       rel
       (format "家計 %s" m)))))

;;;###autoload
(defun my/family-notes-new-note ()
  "プリセットを選んで family-notes に新しいノートを作成する。"
  (interactive)
  (my/family-notes--ensure-dir)
  (let* ((choices (mapcar (lambda (entry)
                            (cons (plist-get (cdr entry) :label) (car entry)))
                          my/family-notes-presets))
         (picked-label (completing-read "作成先: " choices nil t))
         (dir-name (cdr (assoc picked-label choices)))
         (spec (cdr (assoc dir-name my/family-notes-presets)))
         (naming (plist-get spec :naming)))
    (pcase naming
      ('day (call-interactively #'my/family-notes-open-meeting))
      ('month (call-interactively #'my/family-notes-open-finance))
      ('slug
       (let* ((slug (my/family-notes--sanitize-slug
                     (read-string (format "ファイル名 (%s/<slug>.org): " dir-name))))
              (rel (format "%s/%s.org" dir-name slug))
              (title (string-trim (read-string "タイトル: ")))
              (category (when (plist-get spec :with-category)
                          (string-trim (read-string "カテゴリ (空で省略): ")))))
         (when (string-empty-p title)
           (user-error "タイトルを入力してください"))
         (my/family-notes--open-or-create rel title category))))))

;;;###autoload
(defun my/family-notes-open-inbox ()
  "family-notes の gtd/inbox-bot.org を開く。"
  (interactive)
  (let ((dir (my/family-notes--ensure-dir)))
    (find-file (expand-file-name "gtd/inbox-bot.org" dir))))

;;;###autoload
(defun my/family-notes-open-dired ()
  "family-notes のルートディレクトリを dired で開く。"
  (interactive)
  (dired (my/family-notes--ensure-dir)))

(defun my/family-notes--refile-files ()
  "family-notes 配下の refile 対象 org ファイル一覧を返す（meta/ と archives/ は除く）。"
  (let* ((dir (my/family-notes--ensure-dir))
         (meta-prefix (file-name-as-directory
                       (my/family-notes--normalize-path
                        (expand-file-name "meta" dir)))))
    (seq-remove (lambda (file)
                  (string-prefix-p meta-prefix
                                   (my/family-notes--normalize-path file)))
                (my/family-notes--list-org-files dir))))

;;;###autoload
(defun my/family-notes-refile ()
  "family-notes 配下のファイルのみを候補にして `org-refile' する。
`org-mode'、`org-agenda-mode'、`org-capture-mode' のいずれからも呼び出せる。
前置引数（C-u でジャンプなど）はそのまま `org-refile' / `org-agenda-refile' に渡す。"
  (interactive)
  (require 'org-refile)
  (let ((files (my/family-notes--refile-files)))
    (unless files
      (user-error "family-notes に refile 対象の org ファイルが見つかりません"))
    (let ((org-refile-targets `((,files :maxlevel . ,my/family-notes-refile-maxlevel)))
          (org-refile-use-outline-path (or org-refile-use-outline-path 'file))
          (org-refile-use-cache nil))
      (cond
       ((bound-and-true-p org-capture-mode)
        (call-interactively #'org-capture-refile))
       ((derived-mode-p 'org-agenda-mode)
        (call-interactively #'org-agenda-refile))
       ((or (derived-mode-p 'org-mode)
            (equal current-prefix-arg '(4)))
        (call-interactively #'org-refile))
       (t
        (user-error "org-mode または org-agenda-mode バッファで実行してください"))))))

;;;; meta/config.org からの設定読み込み・担当タグの入力補助

(defun my/family-notes--read-config-words (file key)
  "FILE の `#+KEY: ...' 行から空白区切りの単語リストを返す。"
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file nil 0 4096)
      (goto-char (point-min))
      (let ((case-fold-search t))
        (when (re-search-forward
               (format "^#\\+%s:[ \t]*\\(.*\\)$" (regexp-quote key)) nil t)
          (split-string (string-trim (match-string-no-properties 1)) nil t))))))

(defun my/family-notes--tags-to-alist (tags)
  "TAGS の文字列リストから `org-tag-alist' 用のリストを作る。
各タグの先頭英字をキーに割り当て、重複する場合はキー無しにする。"
  (let ((used nil)
        (result nil))
    (dolist (tag tags)
      (let ((ch (and (> (length tag) 0) (downcase (aref tag 0)))))
        (if (and ch (<= ?a ch) (<= ch ?z) (not (memq ch used)))
            (progn
              (push ch used)
              (push (cons tag ch) result))
          (push (list tag) result))))
    (nreverse result)))

;;;###autoload
(defun my/family-notes-reload-config ()
  "family-notes/meta/config.org から担当タグ設定を再読み込みする。
`#+family_tags:' で補完・一覧用の担当タグ、`#+family_skip_tags:' で通常アジェンダから
除外する担当タグを空白区切りで指定する。"
  (interactive)
  (let* ((dir (my/family-notes-dir))
         (cfg (and dir (expand-file-name "meta/config.org" dir)))
         (tags (and cfg (my/family-notes--read-config-words cfg "family_tags")))
         (skip (and cfg (my/family-notes--read-config-words cfg "family_skip_tags"))))
    (setq my/family-notes-assignee-tags (my/family-notes--tags-to-alist tags)
          my/family-notes-skip-tags skip)))

(defun my/family-notes-super-agenda-groups ()
  "`C-c a F' 用の `org-super-agenda-groups' を担当タグ設定から組み立てる。"
  (my/family-notes-reload-config)
  (append
   '((:name "NEXT" :todo "NEXT"))
   (mapcar (lambda (entry)
             (let ((tag (car entry)))
               `(:name ,tag :tag ,tag)))
           my/family-notes-assignee-tags)
   '((:name "Both / Unassigned" :anything t))))

(defun my/family-notes--setup-org-buffer ()
  "family-notes 配下の org バッファで担当タグ候補を設定する。"
  (when (my/family-notes-file-p)
    (unless my/family-notes-assignee-tags
      (my/family-notes-reload-config))
    (when my/family-notes-assignee-tags
      (let ((existing (or org-tag-alist nil)))
        (setq-local org-tag-alist
                    (append
                     (seq-remove (lambda (item) (assoc (car item) existing))
                                 my/family-notes-assignee-tags)
                     existing))))))

(my/family-notes-reload-config)
(add-hook 'org-mode-hook #'my/family-notes--setup-org-buffer)

;;;; org-capture テンプレート

(defun my/family-notes-register-capture-templates ()
  "family-notes 用のテンプレートを `org-capture-templates' に追加する。"
  (when-let* ((dir (my/family-notes-dir)))
    (let* ((inbox (expand-file-name "gtd/inbox-bot.org" dir))
           (ril (expand-file-name "gtd/read-it-later.org" dir))
           (templates
            `(("f" "Family")
              ("ft" "Family Task" entry (file+headline ,inbox "Inbox")
               "* TODO %?\nCREATED: %U\n%i")
              ("fn" "Family Task NEXT" entry (file+headline ,inbox "Inbox")
               "* NEXT %?\nCREATED: %U\n%i")
              ("fl" "Family ReadItLater" entry (file+headline ,ril "ReadItLater")
               "* TODO %?\nCREATED: %U\n%i"))))
      (setq org-capture-templates
            (append
             (seq-remove (lambda (tpl)
                           (member (car tpl) '("f" "ft" "fn" "fl")))
                         org-capture-templates)
             templates)))))

;;;; キーバインド

(when my/family-notes-directory
  (map! "C-c n F" #'my/family-notes-find-file)
  (map! :leader
        (:prefix "n"
         "F" nil
         (:prefix ("F" . "family-notes")
          :desc "Find family note" "f" #'my/family-notes-find-file
          :desc "New family note" "n" #'my/family-notes-new-note
          :desc "Family meeting note" "m" #'my/family-notes-open-meeting
          :desc "Family finance note" "k" #'my/family-notes-open-finance
          :desc "Family inbox" "i" #'my/family-notes-open-inbox
          :desc "Refile to family-notes" "r" #'my/family-notes-refile
          :desc "Open family-notes dir" "d" #'my/family-notes-open-dired)))
  (map! :after org
        :map org-mode-map
        :localleader
        (:prefix "r"
         :desc "Refile to family-notes" "F" #'my/family-notes-refile)
        (:prefix "s"
         :desc "Refile to family-notes" "R" #'my/family-notes-refile))
  (map! :after org-agenda
        :map org-agenda-mode-map
        :localleader
        :desc "Refile to family-notes" "R" #'my/family-notes-refile))

(provide 'family-notes)
;;; lib/family-notes.el ends here
