;;; org-bullet-functions.el --- Functions to convert bullet points to org headings -*- lexical-binding: t; -*-

(defun my/org--parent-heading-level (pos)
  "POS より前の直近の見出しレベルを返す。見出しが無ければ 0。"
  (save-excursion
    (goto-char pos)
    (if (ignore-errors (org-back-to-heading t))
        (or (org-element-property :level (org-element-at-point)) 0)
      0)))

(defun my/org--region-end-marker (begin end)
  "BEGIN..END の対象行末の直後を指すマーカーを返す（挿入で自動追従）。"
  (save-excursion
    (goto-char end)
    (unless (and (> end begin) (bolp))
      (forward-line 1))
    (copy-marker (point) t)))

(defun my/org-bullet-to-heading-region (begin end)
  "Convert bullet points to headings in the selected region.
The heading level will be parent heading level + 1 + indent level."
  (interactive "r")
  (save-excursion
    (let* ((base-level (1+ (my/org--parent-heading-level begin)))
           (end-marker (my/org--region-end-marker begin end)))
      (unwind-protect
          (progn
            (goto-char begin)
            (beginning-of-line)

            ;; First pass: collect all indentation levels
            (let ((indent-levels (make-hash-table :test 'equal)))
              (save-excursion
                (while (and (< (point) end-marker)
                            (not (eobp)))
                  (when (looking-at "^\\([ ]*\\)[-+*] ")
                    (puthash (length (match-string 1)) t indent-levels))
                  (forward-line 1)))

              ;; Convert indent levels to heading levels
              (let ((level-map (make-hash-table :test 'equal))
                    (current-level base-level))
                (dolist (indent (sort (hash-table-keys indent-levels) #'<))
                  (puthash indent current-level level-map)
                  (setq current-level (1+ current-level)))

                ;; Second pass: convert bullets to headings
                (while (and (< (point) end-marker)
                            (not (eobp)))
                  (when (looking-at "^\\([ ]*\\)\\([-+*]\\) \\(.+\\)$")
                    (let* ((indent (length (match-string 1)))
                           (content (match-string 3))
                           (heading-level (gethash indent level-map base-level))
                           (stars (make-string heading-level ?*)))
                      (delete-region (line-beginning-position) (line-end-position))
                      (insert (format "%s %s" stars content))))
                  (forward-line 1)))))
        (set-marker end-marker nil)))))

(defun my/org-bullet-to-heading-toplevel-region (begin end)
  "Convert top-level bullet points to headings in the selected region.
The heading level will be parent heading level + 1.
Also reduces indentation of nested bullet points by 2 spaces."
  (interactive "r")
  (save-excursion
    (let* ((new-level (1+ (my/org--parent-heading-level begin)))
           (end-marker (my/org--region-end-marker begin end)))
      (unwind-protect
          (progn
            (goto-char begin)
            (beginning-of-line)

            ;; Process each line in the region
            (while (and (< (point) end-marker)
                        (not (eobp)))
              (cond
               ;; Convert top-level bullet points to headings
               ((looking-at "^\\([-+*]\\) \\(.+\\)$")
                (let* ((content (match-string 2))
                       (stars (make-string new-level ?*)))
                  (delete-region (line-beginning-position) (line-end-position))
                  (insert (format "%s %s" stars content))))

               ;; Reduce indentation of nested bullet points
               ((looking-at "^\\([ ]+\\)\\([-+*]\\) \\(.+\\)$")
                (let* ((indent (match-string 1))
                       (bullet (match-string 2))
                       (content (match-string 3))
                       (new-indent (max 0 (- (length indent) 2))))
                  (delete-region (line-beginning-position) (line-end-position))
                  (insert (format "%s%s %s"
                                  (make-string new-indent ?\s)
                                  bullet
                                  content)))))
              (forward-line 1)))
        (set-marker end-marker nil)))))

(provide 'org-bullet-functions)
;;; org-bullet-functions.el ends here