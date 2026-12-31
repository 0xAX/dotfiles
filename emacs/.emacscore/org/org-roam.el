;;; org-roam.el --- My org-roam configuration  -*- lexical-binding: t -*-

;; A project can have its own notes: set `org-roam-directory' and
;; `org-roam-db-location' in its .dir-locals.el.  Everywhere else the
;; default ~/org-roam is used.

(defun my-org-roam-menu ()
  "Ask what to do with the org-roam notes and do it.
Unlike the C-c keys below, this also works when text is selected:
`cua-mode' then uses C-c to copy."
  (interactive)
  (call-interactively
   (pcase (car (read-multiple-choice
                "Notes:"
                '((?f "find note")
                  (?i "insert link")
                  (?l "links to this note"))))
     (?f 'org-roam-node-find)
     (?i 'org-roam-node-insert)
     (?l 'org-roam-buffer-toggle))))

(global-set-key [f12] 'my-org-roam-menu)
(global-set-key (kbd "C-c n f") 'org-roam-node-find)
(global-set-key (kbd "C-c n i") 'org-roam-node-insert)
(global-set-key (kbd "C-c n l") 'org-roam-buffer-toggle)

;; org-roam is loaded by the first of the commands above, not at startup.
(with-eval-after-load 'org-roam
  ;; Show the file title and parent headings of a note when searching:
  ;; many headings share a title, like "Exercise 1".
  (cl-defmethod org-roam-node-hierarchy ((node org-roam-node))
    "Return the file title, parent headings and title of NODE."
    (if (= (org-roam-node-level node) 0)
        (org-roam-node-title node)
      (string-join (append (list (org-roam-node-file-title node))
                           (org-roam-node-olp node)
                           (list (org-roam-node-title node)))
                   " > ")))
  (setq org-roam-node-display-template "${hierarchy}")

  ;; Start the search empty.  By default the selected text is put there,
  ;; but it is the link description and rarely matches a title.
  (define-advice org-roam-node-read (:filter-args (args) start-empty)
    (cons nil (cdr args)))

  (make-directory (default-value 'org-roam-directory) t)
  (org-roam-db-autosync-mode)
  ;; The mode only sets up files opened after it is enabled, so set up
  ;; the notes that are already open too.
  (dolist (buf (buffer-list))
    (when (org-roam-buffer-p buf)
      (with-current-buffer buf
        (run-hooks 'org-roam-find-file-hook)))))
