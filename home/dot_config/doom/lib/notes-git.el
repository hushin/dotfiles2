;;; lib/notes-git.el -*- lexical-binding: t; -*-
;;; Commentary:
;; notes / family-notes リポジトリ専用の Git 自動同期（複数リポジトリ対応）。
;;
;; - 起動時と 5 分ごとに `git pull --rebase'
;; - 保存から 30 秒の無操作で自動コミット（メッセージは "emacs: <path>"）
;; - 保存後 90 秒アイドル、または 5 分ごとに push
;; - 競合・push 失敗時は該当リポジトリの自動同期を停止して通知する。自動解決はしない。
;; - SSH 鍵が使えない（スリープ中の 1Password など）・ネットワーク不通は
;;   一時的な失敗として扱い、停止せずメッセージだけ出して次回の定期実行で再試行する。
;;
;; 手動コマンド:
;;   M-x my/notes-git-sync-now   … 今すぐ pull（必要なら push）
;;   M-x my/notes-git-resume     … 停止状態から再開
;;   M-x my/notes-git-status     … 全リポジトリの状態と最後のエラーを表示

;;; Code:

(require 'autorevert)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defvar my/notes-git-pull-interval 300
  "定期 pull の間隔（秒）。")

(defvar my/notes-git-push-idle-delay 90
  "保存後、push までの無操作時間（秒）。")

(defvar my/notes-git-commit-delay 30
  "保存後、コミットするまでの無操作時間（秒）。
org は数秒ごとに自動保存されるので、手が止まってからまとめてコミットする。")

(defvar my/notes-git-transient-error-regexp
  (regexp-opt '("Could not read from remote repository"
                "communication with agent failed"
                "Permission denied (publickey)"
                "Could not resolve host"
                "Connection timed out"
                "Connection refused"
                "Network is unreachable"
                "Operation timed out"
                "unable to access"))
  "一時的な失敗（鍵が使えない・ネットワーク不通）とみなす stderr のパターン。")

(cl-defstruct (my/notes-git-repo (:constructor my/notes-git-repo-create))
  name
  dir
  queue
  last-transient-error
  process
  current
  stopped
  stop-reason
  pending-push
  push-timer
  commit-timer)

(defvar my/notes-git--repos nil
  "自動同期対象の `my/notes-git-repo' リスト。")

(defvar my/notes-git--periodic-timer nil)

(defun my/notes-git--normalize-path (path)
  "PATH を絶対パス化し、Windows のドライブレターを小文字に揃える。"
  (replace-regexp-in-string
   "^\\([A-Za-z]\\):" #'downcase (expand-file-name path) t t))

(defun my/notes-git--file-in-dir-p (file dir)
  "FILE が DIR 配下にあれば non-nil。"
  (and file dir
       (string-prefix-p (file-name-as-directory (my/notes-git--normalize-path dir))
                        (my/notes-git--normalize-path file))))

(defun my/notes-git--target-directories ()
  "自動同期の対象ディレクトリ一覧を返す。"
  (let ((dirs nil))
    (dolist (candidate (list (bound-and-true-p org-directory)
                             (bound-and-true-p my/family-notes-directory)))
      (when (and (stringp candidate) (not (string-empty-p candidate)))
        (let ((dir (file-name-as-directory (expand-file-name candidate))))
          (unless (cl-find (my/notes-git--normalize-path dir) dirs
                           :key #'my/notes-git--normalize-path :test #'string=)
            (push dir dirs)))))
    (nreverse dirs)))

(defun my/notes-git--repo-for-file (file)
  "FILE を含む `my/notes-git-repo' を返す。無ければ nil。"
  (cl-find-if (lambda (repo)
                (my/notes-git--file-in-dir-p file (my/notes-git-repo-dir repo)))
              my/notes-git--repos))

(defun my/notes-git--truncate (str n)
  "STR を N 文字に切り詰める。"
  (truncate-string-to-width (or str "") n nil nil "..."))

(defun my/notes-git--notify (title body level)
  "TITLE / BODY を通知する。LEVEL は `display-warning' のレベル（:error など）。"
  (display-warning 'notes-git (concat title "\n\n" body) level)
  (message "%s" title)
  (when (fboundp 'w32-notification-notify)
    (ignore-errors
      (w32-notification-notify
        :title (my/notes-git--truncate title 60)
        :body (my/notes-git--truncate body 250)
        :level (if (eq level :error) 'error 'warning)))))

(defun my/notes-git--cancel-push-timer (repo)
  (when (timerp (my/notes-git-repo-push-timer repo))
    (cancel-timer (my/notes-git-repo-push-timer repo)))
  (setf (my/notes-git-repo-push-timer repo) nil))

(defun my/notes-git--cancel-commit-timer (repo)
  (when (timerp (my/notes-git-repo-commit-timer repo))
    (cancel-timer (my/notes-git-repo-commit-timer repo)))
  (setf (my/notes-git-repo-commit-timer repo) nil))

(defun my/notes-git--fail (repo step code stdout stderr)
  "REPO の STEP の失敗で自動同期を停止する。自動では再試行しない。"
  (setf (my/notes-git-repo-stopped repo) t
        (my/notes-git-repo-stop-reason repo)
        (format "git %s が失敗しました (exit %s)\n\n--- stderr ---\n%s\n--- stdout ---\n%s"
                step code
                (string-trim (or stderr ""))
                (string-trim (or stdout "")))
        (my/notes-git-repo-queue repo) nil
        (my/notes-git-repo-current repo) nil)
  (my/notes-git--cancel-push-timer repo)
  (my/notes-git--cancel-commit-timer repo)
  (my/notes-git--notify
    (format "notes-git[%s]: 自動同期を停止しました" (my/notes-git-repo-name repo))
    (concat
      (my/notes-git--truncate (string-trim (or stderr "")) 180)
      "\n\n"
      (format "確認: git -C \"%s\" status\n" (my/notes-git-repo-dir repo))
      "競合を直したら `git rebase --continue' を実行し、"
      "`M-x my/notes-git-resume' で再開してください。")
    :error))

(defun my/notes-git--fail-remote (repo step code stdout stderr)
  "REPO のリモート通信 STEP の失敗。一時的な失敗なら停止せず再試行に回す。"
  (if (and (string-match-p my/notes-git-transient-error-regexp (or stderr ""))
           (not (my/notes-git--operation-in-progress-p repo)))
      (progn
        (setf (my/notes-git-repo-last-transient-error repo)
              (format "%s git %s\n%s" (format-time-string "%F %T") step
                      (string-trim stderr))
              (my/notes-git-repo-queue repo)
              (seq-remove (lambda (a) (memq a '(pull push)))
                          (my/notes-git-repo-queue repo)))
        (message "notes-git[%s]: git %s に失敗しました（鍵・ネットワークが使えない可能性）。次回の定期同期で再試行します"
                 (my/notes-git-repo-name repo) step)
        (my/notes-git--done repo))
    (my/notes-git--fail repo step code stdout stderr)))

(defun my/notes-git--run (repo args callback)
  "REPO で git ARGS を非同期実行する。
CALLBACK は (EXIT-CODE STDOUT STDERR) を受ける。"
  (let* ((default-directory (my/notes-git-repo-dir repo))
         (name (my/notes-git-repo-name repo))
         (process-environment (cons "GIT_TERMINAL_PROMPT=0" process-environment))
         (stdout-buf (generate-new-buffer (format " *notes-git[%s] stdout*" name)))
         (stderr-buf (generate-new-buffer (format " *notes-git[%s] stderr*" name)))
         (proc (make-process
                 :name (format "notes-git[%s]" name)
                 :buffer stdout-buf
                 :stderr stderr-buf
                 :command (cons (or (executable-find "git") "git") args)
                 :coding (cons 'utf-8-unix 'utf-8-unix)
                 :connection-type 'pipe
                 :noquery t)))
    (setf (my/notes-git-repo-process repo) proc)
    (set-process-sentinel
      proc
      (lambda (p _event)
        (when (memq (process-status p) '(exit signal))
          (let ((code (process-exit-status p))
                (out (with-current-buffer stdout-buf (buffer-string)))
                (err (with-current-buffer stderr-buf (buffer-string))))
            (ignore-errors (kill-buffer stdout-buf))
            (ignore-errors (kill-buffer stderr-buf))
            (setf (my/notes-git-repo-process repo) nil)
            (condition-case error
                (funcall callback code out err)
              (error
               (my/notes-git--fail repo "内部エラー" nil
                                   (format "%S" error) "")))))))))

(defun my/notes-git--enqueue (repo action)
  "REPO のキューに ACTION（pull / commit / push）を積む。"
  (unless (my/notes-git-repo-stopped repo)
    (unless (or (memq action (my/notes-git-repo-queue repo))
                (and (memq action '(pull push))
                     (eq action (my/notes-git-repo-current repo))))
      (setf (my/notes-git-repo-queue repo)
            (append (my/notes-git-repo-queue repo) (list action))))
    (my/notes-git--start-next repo)))

(defun my/notes-git--start-next (repo)
  (unless (or (my/notes-git-repo-process repo)
              (my/notes-git-repo-stopped repo))
    (when-let* ((action (pop (my/notes-git-repo-queue repo))))
      (setf (my/notes-git-repo-current repo) action)
      (pcase action
        ('pull (my/notes-git--pull-flow repo))
        ('commit (my/notes-git--commit-flow repo (lambda () (my/notes-git--done repo))))
        ('push (my/notes-git--push-flow repo))
        (_ (my/notes-git--done repo))))))

(defun my/notes-git--done (repo)
  (setf (my/notes-git-repo-current repo) nil)
  (my/notes-git--start-next repo))

(defun my/notes-git--message-from-files (files)
  "FILES から \"emacs: <path>\" 形式のコミットメッセージを作る。"
  (let ((shown (seq-take files 3))
        (rest (- (length files) 3)))
    (concat "emacs: "
            (mapconcat #'identity shown ", ")
            (if (> rest 0) (format ", ... (%d files)" rest) ""))))

(defun my/notes-git--with-clean-tree (repo then)
  "REPO の作業ツリーに変更があればコミットしてから THEN を呼ぶ。"
  (my/notes-git--run
    repo
    '("status" "--porcelain")
    (lambda (code out err)
      (cond
        ((not (zerop code))
         (my/notes-git--fail repo "status" code out err))
        ((string-empty-p (string-trim out))
         (funcall then))
        (t
         (my/notes-git--commit-flow repo then))))))

(defun my/notes-git--commit-flow (repo then)
  "REPO の変更をコミットして THEN を呼ぶ。"
  (my/notes-git--run
    repo
    '("add" "-A" "--" "."
      ":(exclude)*~"
      ":(exclude)#*#"
      ":(exclude).#*"
      ":(exclude).DS_Store"
      ":(exclude)Thumbs.db")
    (lambda (code out err)
      (if (not (zerop code))
          (my/notes-git--fail repo "add" code out err)
        (my/notes-git--run
          repo
          '("diff" "--cached" "--name-only" "-z")
          (lambda (code out err)
            (if (not (zerop code))
                (my/notes-git--fail repo "diff --cached" code out err)
              (let ((files (split-string out "\0" t)))
                (if (null files)
                    (funcall then)
                  (let* ((message (my/notes-git--message-from-files files))
                         (msgfile (make-temp-file "notes-git-msg")))
                    ;; make-process は Windows で非 ASCII の引数を壊すため、
                    ;; コミットメッセージは UTF-8 のファイル経由で渡す。
                    (with-temp-file msgfile
                      (set-buffer-file-coding-system 'utf-8-unix)
                      (insert message "\n"))
                    (my/notes-git--run
                      repo
                      (list "commit" "-F" msgfile)
                      (lambda (code out err)
                        (ignore-errors (delete-file msgfile))
                        (if (zerop code)
                            (progn
                              (setf (my/notes-git-repo-pending-push repo) t)
                              (my/notes-git--schedule-push repo)
                              (funcall then))
                          (my/notes-git--fail repo "commit" code out err))))))))))))))

(defun my/notes-git--pull-flow (repo)
  (if (my/notes-git--modified-buffers-p repo)
      ;; 未保存の編集がある間は pull しない（編集中のファイルをディスク側で書き換えない）
      (my/notes-git--done repo)
    (my/notes-git--with-clean-tree
      repo
      (lambda ()
        (my/notes-git--run
          repo
          '("pull" "--rebase")
          (lambda (code out err)
            (if (zerop code)
                (progn
                  (my/notes-git--revert-buffers repo)
                  (when (my/notes-git-repo-pending-push repo)
                    (my/notes-git--schedule-push repo))
                  (my/notes-git--done repo))
              (my/notes-git--fail-remote repo "pull --rebase" code out err))))))))

(defun my/notes-git--push-flow (repo)
  (my/notes-git--with-clean-tree
    repo
    (lambda ()
      (let ((do-push
              (lambda ()
                (my/notes-git--run
                  repo
                  '("push")
                  (lambda (code out err)
                    (if (zerop code)
                        (progn
                          (setf (my/notes-git-repo-pending-push repo) nil)
                          (my/notes-git--cancel-push-timer repo)
                          (message "notes-git[%s]: push しました"
                                   (my/notes-git-repo-name repo))
                          (my/notes-git--done repo))
                      (my/notes-git--fail-remote repo "push" code out err)))))))
        (if (my/notes-git--modified-buffers-p repo)
            ;; 未保存の編集がある間は pull しない（画面の内容を上書きしない）
            (funcall do-push)
          (my/notes-git--run
            repo
            '("pull" "--rebase")
            (lambda (code out err)
              (if (zerop code)
                  (progn
                    (my/notes-git--revert-buffers repo)
                    (funcall do-push))
                (my/notes-git--fail-remote repo "pull --rebase (push 前)" code out err)))))))))

(defun my/notes-git--modified-buffers-p (repo)
  "REPO 配下に未保存のバッファがあるか。"
  (let ((dir (my/notes-git-repo-dir repo)))
    (seq-some
      (lambda (buf)
        (when-let* ((file (buffer-file-name buf)))
          (and (my/notes-git--file-in-dir-p file dir)
               (buffer-modified-p buf))))
      (buffer-list))))

(defun my/notes-git--revert-buffers (repo)
  "REPO 配下の未編集バッファをディスクの内容に合わせる。"
  (let ((dir (my/notes-git-repo-dir repo))
        (reverted 0))
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (when (and buffer-file-name
                   (my/notes-git--file-in-dir-p buffer-file-name dir)
                   (not (buffer-modified-p)))
          (let ((tick (buffer-chars-modified-tick))
                (auto-revert-mode t))
            (auto-revert-handler)
            (when (/= tick (buffer-chars-modified-tick))
              (setq reverted (1+ reverted)))))))
    (when (> reverted 0)
      (message "notes-git[%s]: %d 個のバッファを読み直しました"
               (my/notes-git-repo-name repo) reverted))))

(defun my/notes-git--schedule-commit (repo)
  ;; アイドルタイマーは、無操作時間がしきい値に達した時点で発火する。
  ;; 既に予約済みなら、そのまま次の無操作を待てばよい。
  (unless (timerp (my/notes-git-repo-commit-timer repo))
    (setf (my/notes-git-repo-commit-timer repo)
          (run-with-idle-timer my/notes-git-commit-delay nil
                               #'my/notes-git--commit-now repo))))

(defun my/notes-git--commit-now (repo)
  (setf (my/notes-git-repo-commit-timer repo) nil)
  (unless (my/notes-git-repo-stopped repo)
    (my/notes-git--enqueue repo 'commit)))

(defun my/notes-git--schedule-push (repo)
  (when (and (my/notes-git-repo-pending-push repo)
             (not (my/notes-git-repo-stopped repo))
             (not (timerp (my/notes-git-repo-push-timer repo))))
    (setf (my/notes-git-repo-push-timer repo)
          (run-with-idle-timer my/notes-git-push-idle-delay nil
                               #'my/notes-git--push-now repo))))

(defun my/notes-git--push-now (repo)
  (my/notes-git--cancel-push-timer repo)
  (when (and (my/notes-git-repo-pending-push repo)
             (not (my/notes-git-repo-stopped repo)))
    (my/notes-git--enqueue repo 'push)))

(defun my/notes-git--periodic-repo (repo)
  (unless (my/notes-git-repo-stopped repo)
    (my/notes-git--enqueue repo 'pull)
    (when (my/notes-git-repo-pending-push repo)
      (my/notes-git--push-now repo))))

(defun my/notes-git--periodic ()
  (dolist (repo my/notes-git--repos)
    (my/notes-git--periodic-repo repo)))

(defun my/notes-git--after-save ()
  (when-let* ((file buffer-file-name)
              (repo (my/notes-git--repo-for-file file)))
    (unless (my/notes-git-repo-stopped repo)
      (my/notes-git--schedule-commit repo))))

(defun my/notes-git--operation-in-progress-p (repo)
  "REPO で rebase / merge の途中かどうか。"
  (let ((git-dir (expand-file-name ".git" (my/notes-git-repo-dir repo))))
    (or (file-exists-p (expand-file-name "rebase-merge" git-dir))
        (file-exists-p (expand-file-name "rebase-apply" git-dir))
        (file-exists-p (expand-file-name "MERGE_HEAD" git-dir)))))

;;;###autoload
(defun my/notes-git-sync-now ()
  "登録済みリポジトリを今すぐ pull する（未 push があれば push も）。"
  (interactive)
  (unless my/notes-git--repos
    (user-error "notes-git: 自動同期の対象リポジトリがありません"))
  (let ((started nil)
        (stopped nil))
    (dolist (repo my/notes-git--repos)
      (if (my/notes-git-repo-stopped repo)
          (push (my/notes-git-repo-name repo) stopped)
        (my/notes-git--enqueue repo 'pull)
        (when (my/notes-git-repo-pending-push repo)
          (my/notes-git--push-now repo))
        (push (my/notes-git-repo-name repo) started)))
    (unless started
      (user-error "notes-git: すべて停止中です。M-x my/notes-git-resume で再開してください"))
    (message "notes-git: 同期を開始しました (%s)%s"
             (mapconcat #'identity (nreverse started) ", ")
             (if stopped
                 (format " / 停止中: %s" (mapconcat #'identity (nreverse stopped) ", "))
               ""))))

;;;###autoload
(defun my/notes-git-resume ()
  "失敗で停止したリポジトリの自動同期を再開する。"
  (interactive)
  (unless my/notes-git--repos
    (user-error "notes-git: 自動同期の対象リポジトリがありません"))
  (let ((resumed nil)
        (skipped nil))
    (dolist (repo my/notes-git--repos)
      (cond
       ((my/notes-git-repo-process repo)
        (push (format "%s (実行中)" (my/notes-git-repo-name repo)) skipped))
       ((my/notes-git--operation-in-progress-p repo)
        (push (format "%s (rebase/merge 進行中)" (my/notes-git-repo-name repo)) skipped))
       (t
        (setf (my/notes-git-repo-stopped repo) nil
              (my/notes-git-repo-stop-reason repo) nil)
        (my/notes-git--enqueue repo 'pull)
        (when (my/notes-git-repo-pending-push repo)
          (my/notes-git--schedule-push repo))
        (push (my/notes-git-repo-name repo) resumed))))
    (unless resumed
      (user-error "notes-git: 再開できませんでした (%s)"
                  (mapconcat #'identity (nreverse skipped) ", ")))
    (message "notes-git: 自動同期を再開しました (%s)%s"
             (mapconcat #'identity (nreverse resumed) ", ")
             (if skipped
                 (format " / スキップ: %s" (mapconcat #'identity (nreverse skipped) ", "))
               ""))))

;;;###autoload
(defun my/notes-git-status ()
  "全リポジトリの自動同期状態と最後のエラーを表示する。"
  (interactive)
  (let ((buf (get-buffer-create "*notes-git*")))
    (with-current-buffer buf
      (erase-buffer)
      (if (null my/notes-git--repos)
          (insert "自動同期の対象リポジトリはありません。\n")
        (dolist (repo my/notes-git--repos)
          (insert (format "=== %s ===\n" (my/notes-git-repo-name repo)))
          (insert (format "directory: %s\n" (my/notes-git-repo-dir repo)))
          (insert (format "stopped: %s\n" (if (my/notes-git-repo-stopped repo) "yes" "no")))
          (insert (format "pending push: %s\n" (if (my/notes-git-repo-pending-push repo) "yes" "no")))
          (insert (format "current: %s\n" (or (my/notes-git-repo-current repo) "none")))
          (when (my/notes-git-repo-stop-reason repo)
            (insert "\n" (my/notes-git-repo-stop-reason repo) "\n"))
          (when (my/notes-git-repo-last-transient-error repo)
            (insert "\n--- last transient error ---\n"
                    (my/notes-git-repo-last-transient-error repo) "\n"))
          (insert "\n"))))
    (display-buffer buf)))

(defun my/notes-git-setup ()
  "対象リポジトリ（notes / family-notes）の自動同期を有効にする。"
  (interactive)
  (when (timerp my/notes-git--periodic-timer)
    (cancel-timer my/notes-git--periodic-timer)
    (setq my/notes-git--periodic-timer nil))
  (dolist (repo my/notes-git--repos)
    (my/notes-git--cancel-push-timer repo)
    (my/notes-git--cancel-commit-timer repo))
  (setq my/notes-git--repos nil)
  (if (not (executable-find "git"))
      (message "notes-git: git が見つからないため自動同期を無効にします")
    (let ((repos nil))
      (dolist (dir (my/notes-git--target-directories))
        (if (file-directory-p (expand-file-name ".git" dir))
            (push (my/notes-git-repo-create
                   :name (file-name-nondirectory (directory-file-name dir))
                   :dir dir)
                  repos)
          (message "notes-git: %s は git リポジトリではないため自動同期対象外にします" dir)))
      (setq my/notes-git--repos (nreverse repos))
      (when my/notes-git--repos
        (setq my/notes-git--periodic-timer
              (run-with-timer my/notes-git-pull-interval
                              my/notes-git-pull-interval
                              #'my/notes-git--periodic))
        (add-hook 'after-save-hook #'my/notes-git--after-save)
        (run-with-idle-timer 5 nil #'my/notes-git--periodic)
        (message "notes-git: 自動同期を有効にしました (%s)"
                 (mapconcat #'my/notes-git-repo-name my/notes-git--repos ", "))))))

(if (my/notes-git--target-directories)
    (my/notes-git-setup)
  (message "notes-git: 対象ディレクトリが未設定のため自動同期を有効にできません"))

(provide 'notes-git)
;;; notes-git.el ends here
