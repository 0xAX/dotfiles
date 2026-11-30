;;; lsp-mode.el --- LSP configuration -*- lexical-binding: t -*-

(require 'lsp-mode)

;; install dependencies for lsp-mode
(when (file-exists-p "/etc/fedora-release")
  (when (string= (shell-command-to-string "command -v clangd") "")
    (sudo-shell-command "dnf install clang-tools-extra -y"))
  (when (string= (shell-command-to-string "command -v bear") "")
    (sudo-shell-command "dnf install bear -y")))

;; Setup keybindings for lsp-mode
(setq lsp-keymap-prefix "C-c C-l")

;; Disable auto-guessing
(setq lsp-auto-guess-root nil)

;; configure emacs-lisp gc and other runtime things for lsp-mode
(setq gc-cons-threshold (* 100 1024 1024)
      read-process-output-max (* 1024 1024)
      treemacs-space-between-root-nodes nil
      company-idle-delay 0.0
      company-minimum-prefix-length 1
      lsp-idle-delay 0.1)

;; disable breadcrumb
(setq lsp-headerline-breadcrumb-enable nil)

;; Enable highlighting mode for symbols
(setq lsp-enable-symbol-highlighting t)

;; set font fo lsp-mod-ui-doc
(add-hook 'lsp-ui-doc-frame-hook
          (lambda (frame _w)
            (set-face-attribute 'default frame :font "Firacode" :height 150)))

;;
;; lsp ui configuration
;;

;; Enable header for the splash window with LSP documentation
(setq lsp-ui-doc-header t)

;; The documentation popup is shown on demand, next to the symbol, and
;; goes away on the next command.  The one-line signature in the echo
;; area still follows the cursor.
(setq lsp-ui-doc-show-with-cursor nil
      lsp-ui-doc-position 'at-point)

;; C-h h - documentation for the symbol at point.  Globally this is
;; `view-hello-file'.
(define-key lsp-mode-map (kbd "C-h h") #'lsp-ui-doc-glance)

(setq lsp-ui-doc-include-signature t)
(setq lsp-ui-doc-use-childframe t)

;; TODO lsp-ui-doc-focus-frame
;; TODO lsp-ui-doc-unfocus-frame

;; Directories that lsp-mode should not watch, in addition to its defaults
;; (.git, node_modules, _build, ...).  The entries are regexps matched
;; against the full directory path.
(dolist (dir '("[/\\\\]vendor\\'"
               "[/\\\\]doc\\'"
               "[/\\\\]build\\'"
               "[/\\\\]deps\\'"
               "[/\\\\]postgres-data\\'"
               "[/\\\\]dia\\'"
               "[/\\\\]tposs[/\\\\]src\\'"))
  (add-to-list 'lsp-file-watch-ignored-directories dir t))

;; The Lean server sends workspace/inlayHint/refresh even though lsp-mode
;; never claims refreshSupport, and `lsp--on-request' has no case for it:
;; it answers nil but warns on every request.  Answer it here instead and
;; redraw the hints in the workspace's buffers that show them.
(defun my-lsp-on-inlay-hint-refresh (workspace request)
  "Handle a workspace/inlayHint/refresh REQUEST from WORKSPACE.
Return non-nil when REQUEST was handled, so `lsp--on-request' is skipped."
  (when (equal (lsp:json-request-method request) "workspace/inlayHint/refresh")
    (lsp--send-request-response workspace (current-time) request nil)
    (dolist (buf (lsp--workspace-buffers workspace))
      (when (lsp-buffer-live-p buf)
        (lsp-with-current-buffer buf
          (when (and (bound-and-true-p lsp-inlay-hints-mode)
                     (get-buffer-window (current-buffer)))
            (with-selected-window (get-buffer-window (current-buffer))
              (lsp--update-inlay-hints))))))
    t))

(advice-add 'lsp--on-request :before-until #'my-lsp-on-inlay-hint-refresh)

;; disable copilot
(setq lsp-copilot-enabled nil)

;; Add golang to exec-path and PATH environment variable
;; exec-path is for Emacs finding executables, PATH is for subprocesses like gopls
(when (file-directory-p "/home/alex/go/bin")
  (setq exec-path (cons "/home/alex/go/bin" exec-path))
  (setenv "PATH" (concat "/home/alex/go/bin:" (getenv "PATH"))))

(when (file-directory-p "/usr/local/go/bin")
  (setq exec-path (cons "/usr/local/go/bin" exec-path))
  (setenv "PATH" (concat "/usr/local/go/bin:" (getenv "PATH"))))

(defun lsp-go-install-save-hooks ()
  (add-hook 'before-save-hook #'lsp-format-buffer t t)
  (add-hook 'before-save-hook #'lsp-organize-imports t t))

(when (executable-find "gopls")
  (add-hook 'go-mode-hook #'lsp-deferred)
  (add-hook 'go-mode-hook #'lsp-go-install-save-hooks)
  (add-hook 'go-mode-hook #'company-mode))

(setq lsp-completion-enable-additional-text-edit t)

;; Every rebuild of Emacs gets a new `comp-native-version-dir', so the
;; user eln-cache collects a full copy of the compiled packages per build,
;; and only the directory of the running build is ever loaded from.
(defun my-eln-cache-clean (&optional all-versions)
  "Delete the eln-cache directories of Emacs builds other than this one.
Only directories of builds of the same Emacs version are deleted, so the
cache of another installed Emacs (e.g. the system one) stays.  With a
prefix argument ALL-VERSIONS, delete every directory but the current."
  (interactive "P")
  (unless (featurep 'native-compile)
    (user-error "This Emacs is built without native compilation"))
  (let* ((cache (car native-comp-eln-load-path))
         (version (concat (regexp-quote emacs-version) "-"))
         (stale (seq-filter
                 (lambda (dir)
                   (and (file-directory-p dir)
                        (not (string= (file-name-nondirectory dir)
                                      comp-native-version-dir))
                        (or all-versions
                            (string-match-p
                             (concat "\\`" version)
                             (file-name-nondirectory dir)))))
                 (directory-files cache t directory-files-no-dot-files-regexp))))
    (cond
     ((null stale)
      (message "No stale eln-cache directories in %s" cache))
     ((yes-or-no-p (format "Delete %d eln-cache dirs in %s (keeping %s): %s? "
                           (length stale) cache comp-native-version-dir
                           (mapconcat #'file-name-nondirectory stale " ")))
      (dolist (dir stale)
        (delete-directory dir t))
      (message "Deleted %d eln-cache directories" (length stale))))))
