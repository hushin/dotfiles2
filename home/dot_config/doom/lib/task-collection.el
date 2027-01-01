;;; task-collection.el --- Task collection functions for org-agenda -*- lexical-binding: t; -*-

;;; Commentary:
;; Functions for collecting and formatting tasks from org-agenda files.

;;; Code:

(require 'seq)


(defun my/get-title-or-filename (buffer file)
  "Get the Org file #+TITLE property or use the filename if title is nil."
  (with-current-buffer buffer
    (or (cadr (assoc "TITLE" (org-collect-keywords '("TITLE"))))
      (file-name-nondirectory file))))

(defun my/get-task-type (deadline scheduled todo-keyword)
  "タスクのタイプを決定する。
DEADLINE - 期限日付
SCHEDULED - 予定日付
TODO-KEYWORD - TODOキーワード"
  (cond
    ((string= todo-keyword "NEXT") "NEXT")
    (deadline
      (let* ((today (org-today))
              (diff (- deadline today)))
        (format "期限 %+d日" diff)))
    (scheduled
      (let* ((today (org-today))
              (diff (- scheduled today)))
        (format "予定 %+d日" diff)))
    (t "")))

(defun my/ensure-org-id (pom)
  "ポイントまたは要素 POM に org-id がなければ作成し、ID を返す。"
  (let ((pos (if (consp pom) (org-element-property :begin pom) pom)))
    (org-id-get pos t)))

(defun my/format-task-link (id heading type file-title)
  "タスクへのリンクを整形する"
  (format "** TODO [[id:%s][%s]] %s : %s (%s)"
    id
    ""
    heading
    file-title
    type))

(defun my/collect-next-tasks-from-agenda-files (&optional days)
  "org-agenda-filesから条件に合うタスクを収集し、現在のバッファにリンクとして挿入する。
収集条件:
- todo-keywordがNEXT
- DUNEかCANCELED以外で、以下の条件のいずれか
- 期限が今日からX日後まで
- 予定が今日以前
その後、今週タグ（例: w03）のついたタスクを「* 今週」見出し下に追加する。
Optional argument DAYS は期限のX日数（デフォルトは5）"
  (interactive "P")
  (let* ((days (or days 5))
          (tasks '())
          (weekly-tasks '())
          (today (org-today))
          (future-limit (+ today days))
          (week-tag (my/current-week-tag))
          (collected-ids '()))  ; 重複チェック用

    ;; ファイルごとに処理
    (dolist (file (org-agenda-files))
      (let ((file-buffer (find-file-noselect file t))
              (file-title nil))
        (with-current-buffer file-buffer
          (setq file-title (my/get-title-or-filename file-buffer file))
          (org-with-wide-buffer
            (goto-char (point-min))
            (while (re-search-forward org-heading-regexp nil t)
              (let* ((element (org-element-at-point))
                      (todo-keyword (org-element-property :todo-keyword element))
                      (tags (org-element-property :tags element))
                      (deadline (org-element-property :deadline element))
                      (scheduled (org-element-property :scheduled element))
                      (heading (org-element-property :title element))
                      (deadline-date (when deadline
                                        (time-to-days
                                          (org-time-string-to-time
                                            (org-element-property :raw-value deadline)))))
                      (scheduled-date (when scheduled
                                        (time-to-days
                                          (org-time-string-to-time
                                            (org-element-property :raw-value scheduled))))))

                ;; family-notes で除外指定された担当タグが付いたタスクは対象外にする
                (unless (when-let* ((skip-tags (bound-and-true-p my/family-notes-skip-tags)))
                          (seq-some (lambda (tag) (member tag skip-tags)) tags))
                  ;; 条件判定
                  (when (or
                          ;; 条件1: todo-keywordがNEXT
                          (and todo-keyword (string= todo-keyword "NEXT"))
                          ;; 条件2: DONE/CANCELED以外で、期限がX日以内または予定が今日以前
                          (and todo-keyword
                            (not (or (string= todo-keyword "DONE")
                                    (string= todo-keyword "CANCELED")))
                            (or (and deadline-date (<= deadline-date future-limit))
                              (and scheduled-date (<= scheduled-date today)))))

                    ;; タスクの情報を収集
                    (let* ((id (my/ensure-org-id element))
                            (is-next (and todo-keyword (string= todo-keyword "NEXT")))
                            ;; 期限が明日以降かつNEXTでなく予定が今日以前でもないもの
                            (is-future-deadline
                              (and deadline-date
                                (> deadline-date today)
                                (not is-next)
                                (not (and scheduled-date (<= scheduled-date today)))))
                            (type (my/get-task-type deadline-date scheduled-date todo-keyword))
                            (task-data (list
                                          :id id
                                          :link (my/format-task-link id heading type file-title)
                                          :is-next is-next
                                          :is-future-deadline is-future-deadline
                                          :scheduled-date scheduled-date
                                          :deadline-date deadline-date
                                          :has-scheduled (not (null scheduled-date))
                                          :has-deadline (not (null deadline-date)))))
                      (push id collected-ids)
                      (push task-data tasks)))

                  ;; 今週タグ付き・日付なし・未完了タスクを「今週」用に収集
                  (when (and todo-keyword
                          (member week-tag tags)
                          (not deadline)
                          (not scheduled)
                          (not (string= todo-keyword "DONE"))
                          (not (string= todo-keyword "CANCELED")))
                    (let* ((id (my/ensure-org-id element))
                            (task-data (list
                                         :id id
                                         :link (my/format-task-link id heading week-tag file-title))))
                      (push task-data weekly-tasks))))))))))

    ;; 現在のタスクと将来期限タスクに分割
    (let* ((current-tasks (cl-remove-if (lambda (task) (plist-get task :is-future-deadline)) tasks))
            (future-tasks  (cl-remove-if-not (lambda (task) (plist-get task :is-future-deadline)) tasks)))

      ;; 現在のタスクの並び替え (NEXT→予定→期限の順、日付は過去から未来へ)
      (setq current-tasks
        (sort current-tasks
          (lambda (a b)
            (cond
              ;; NEXTを最優先
              ((and (plist-get a :is-next) (not (plist-get b :is-next))) t)
              ((and (not (plist-get a :is-next)) (plist-get b :is-next)) nil)

              ;; 次に、予定(scheduled)があるかどうかで分類
              ((and (plist-get a :has-scheduled) (not (plist-get b :has-scheduled))) t)
              ((and (not (plist-get a :has-scheduled)) (plist-get b :has-scheduled)) nil)

              ;; 両方予定があれば日付で比較（過去順）
              ((and (plist-get a :has-scheduled) (plist-get b :has-scheduled))
                (< (plist-get a :scheduled-date) (plist-get b :scheduled-date)))

              ;; 次に、期限(deadline)があるかどうかで分類
              ((and (plist-get a :has-deadline) (not (plist-get b :has-deadline))) t)
              ((and (not (plist-get a :has-deadline)) (plist-get b :has-deadline)) nil)

              ;; 両方期限があれば日付で比較（過去順）
              ((and (plist-get a :has-deadline) (plist-get b :has-deadline))
                (< (plist-get a :deadline-date) (plist-get b :deadline-date)))

              ;; それ以外の場合
              (t nil)))))

      ;; 将来期限タスクは期限日付順で並び替え
      (setq future-tasks
        (sort future-tasks
          (lambda (a b)
            (< (plist-get a :deadline-date) (plist-get b :deadline-date)))))

      ;; 現在のタスクを挿入
      (when current-tasks
        (insert (mapconcat (lambda (task) (plist-get task :link)) current-tasks "\n"))
        (insert "\n"))

      ;; すでに上で挿入済みのIDを除外
      (setq weekly-tasks
        (cl-remove-if (lambda (task) (member (plist-get task :id) collected-ids)) weekly-tasks))

      ;; 将来期限タスクを「* 期限が明日以降」見出し下に挿入
      (when future-tasks
        (insert "* 期限が明日以降\n")
        (insert (mapconcat (lambda (task) (plist-get task :link)) future-tasks "\n"))
        (insert "\n"))

      ;; 今週タグのタスクを「* 今週」見出し下に挿入（最後）
      (when weekly-tasks
        (insert (format "* 今週 :%s:\n" week-tag))
        (insert (mapconcat (lambda (task) (plist-get task :link)) weekly-tasks "\n"))
        (insert "\n"))

      (message "%d個のタスクを挿入しました（今週タグ: %d個、将来期限: %d個）"
        (+ (length current-tasks) (length weekly-tasks) (length future-tasks))
        (length weekly-tasks)
        (length future-tasks)))))


(provide 'task-collection)
