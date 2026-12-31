;;; .emacs --- My init file for GNU Emacs  -*- lexical-binding: t -*-

;; Do not collect garbage during startup: with the default threshold
;; loading the configuration triggers ~50 collections (~1.4s).  Once
;; startup is done, use the 100MB that dev/lsp-mode.el also sets.
(setq gc-cons-threshold most-positive-fixnum)
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 100 1024 1024))))

;; Do not pop up *Warnings* for async native compilation, but keep
;; showing other warnings.  Set it before straight starts building.
(setq native-comp-async-report-warnings-errors 'silent)

;; Ensure Emacs can talk to the same SSH agent as the shell.
;; Some GUI Emacs sessions don't inherit SSH_AUTH_SOCK, which breaks
;; `ssh` and Git over SSH inside Emacs. We fix it by:
;; 1. If SSH_AUTH_SOCK is already set, leave it alone.
;; 2. Otherwise, use $XDG_RUNTIME_DIR/ssh-agent.socket (the common setup
;;    on Wayland/systemd), but only if the agent's socket is really there.
(unless (getenv "SSH_AUTH_SOCK")
  (let ((sock (expand-file-name "ssh-agent.socket"
                                (or (getenv "XDG_RUNTIME_DIR")
                                    (format "/run/user/%d" (user-uid))))))
    (when (file-exists-p sock)
      (setenv "SSH_AUTH_SOCK" sock))))

;; Choose tab-mode. Supported values:
;;
;;  - tabbar
;;  - centaur-tab
(defvar tab-mode 'centaur-tab
  "Tab implementation to use: `tabbar' or `centaur-tab'.")

;; Current theme. Following themes are supported:
;;
;; - catppuccin-macchiato
;; - catppuccin-mocha
;; - material
;; - gruvbox
;; - solarized
;; - nord
;; - monokai
;; - ef-day
;;
;; The configuration of the theme itself is in the .emacscore/ui.el
(defvar current-theme 'ef-day
  "Color theme to use, see .emacscore/ui.el.")

;; Current font. Following fonts are supported:
;;
;; - fira-code
;; - jetbrains-mono
;; - monospace
;;
;; The configuration of the font itself is in the .emacscore/ui.el
(defvar current-font 'fira-code
  "Font to use, see .emacscore/ui.el.")

;; Set directory for dependencies and primary configuration
(setq user-emacs-directory "~/.emacs.d")
;; Set directory with secondary configuration
(defvar user-emacs-configuration-directory "~/.emacscore"
  "Directory with the secondary configuration.")

;; Keep what Custom saves, like the answers about .dir-locals.el, out of
;; this file.  Never save faces: the themes set them.
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(load custom-file t)
(advice-add 'custom-save-faces :override #'ignore)

;; Set history for transient
(setq transient-history-file
      (concat user-emacs-configuration-directory "/transient/" "transient-history.el"))
(setq transient-values-file
      (concat user-emacs-configuration-directory "/transient/" "transient-values.el"))

;; Kill buffers without asking confirmation about active running processes
(setq kill-buffer-query-functions
      (delq 'process-kill-buffer-query-function kill-buffer-query-functions))

;; Delete text in selection mode when typing
(delete-selection-mode 1)

;; Set language environment.  This resets coding system priorities, so
;; it has to come before the settings below.
(set-language-environment "UTF-8")
;; Set character sets
(prefer-coding-system        'utf-8)
;; Set coding system of terminal output
(set-terminal-coding-system  'utf-8)
;; Set coding system for keyboard input
(set-keyboard-coding-system  'utf-8)
;; Set coding system to communicate with other X systems
(set-selection-coding-system 'utf-8)
;; Set coding system to use with system messages
(setq locale-coding-system   'utf-8)

;; Prevent creation of backup files
(setq make-backup-files         nil)
(setq auto-save-list-file-prefix nil)
(setq auto-save-default         nil)
(setq create-lockfiles          nil)

;; Packages are installed by straight; package.el is only used to browse
;; the archives (C-p l), so add MELPA once it is loaded.
(with-eval-after-load 'package
  (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/")))

;;
;; Load straight.el
;;
;; https://github.com/raxod502/straight.el
;;
;; Do not scan all package repos for changes at every startup (~1s).
;; Instead straight records a change when a file inside
;; ~/.emacs.d/straight/repos/ is saved from Emacs, and rebuilds that
;; package on the next start.  After `straight-pull-all' (or a manual git
;; pull in repos/) run `M-x straight-check-all' to rebuild what changed.
;; `update-package' below rebuilds on its own.
(setq straight-check-for-modifications '(check-on-save find-when-checking))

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

;; Install and use packages
(straight-use-package 'auctex)
(straight-use-package 'bison-mode)
(straight-use-package 'bnf-mode)
(straight-use-package 'catppuccin-theme)
(straight-use-package 'centaur-tabs)
(straight-use-package 'company)
(straight-use-package 'company-c-headers)
(straight-use-package 'counsel)
;; dune-mode is one file inside the whole ocaml/dune repo; a full clone
;; of its history is hundreds of MB, so fetch only the latest commit.
(straight-use-package
 '(dune :type git :host github :repo "ocaml/dune" :depth 1
        :files ("editor-integration/emacs/*.el")))
(straight-use-package 'ef-themes)
(straight-use-package 'erlang)
(straight-use-package 'elixir)
(straight-use-package 'git-gutter)
(straight-use-package 'git-gutter-fringe)
(straight-use-package 'go-mode)
(straight-use-package 'gptel)
(straight-use-package 'gruvbox-theme)
(straight-use-package 'ivy)
(straight-use-package 'ivy-posframe)
(straight-use-package 'julia-mode)
(straight-use-package 'julia-repl)
;; Lean 4, not the archived Lean 3 `lean-mode'. Not on MELPA, and the
;; recipe has to ship data/ as well: that is where the abbreviations
;; driving the "Lean" input method (\alpha -> α) live.
(straight-use-package
 '(lean4-mode :type git :host github
              :repo "leanprover-community/lean4-mode"
              :files ("*.el" "data")))
(straight-use-package 'lsp-mode)
(straight-use-package 'lsp-ui)
(straight-use-package 'lsp-treemacs)
(straight-use-package 'lua-mode)
(straight-use-package 'magit)
(straight-use-package 'markdown-mode)
(straight-use-package 'material-theme)
(straight-use-package 'monokai-theme)
(straight-use-package 'nerd-icons-dired)
(straight-use-package 'nix-mode)
;; Its repo is nordtheme/emacs, same name as catppuccin/emacs, so give it
;; its own directory under straight/repos/ instead of sharing "emacs".
(straight-use-package
 '(nord-theme :type git :host github :repo "nordtheme/emacs"
              :local-repo "nord-emacs"))
;; Use the Org shipped with Emacs: org-roam depends on org, and straight
;; would otherwise clone and build a second copy of it.
(straight-use-package '(org :type built-in))
(straight-use-package 'org-bullets)
(straight-use-package 'org-fragtog)
(straight-use-package 'org-roam)
(straight-use-package 'rainbow-mode)
(straight-use-package 'rfc-mode)
(straight-use-package 'rust-mode)
(straight-use-package 'rustic)
(straight-use-package 'solarized-emacs)
(straight-use-package 'slime)
(straight-use-package 'slime-company)
(straight-use-package 'swiper)
(straight-use-package 'tabbar)
(straight-use-package 'tuareg)
(straight-use-package 'typescript-mode)
(straight-use-package 'vterm)
(straight-use-package 'yaml-mode)
(straight-use-package 'yasnippet)
(straight-use-package 'yasnippet-snippets)
(straight-use-package 'zig-mode)

;; Load desktop/WM settings
(load "~/.emacscore/desktop/desktop.el")

;; Load the small libraries
(load "~/.emacscore/lisp-utils.el")
;; The GFM exporter pulls in all of org's export engine, so load it
;; together with the engine (C-c C-e or org-markdown.el) instead of at
;; startup.
(with-eval-after-load 'ox
  (load "~/.emacscore/lisp/ox-gfm.el"))
;; cmake-mode is loaded on the first CMakeLists.txt or .cmake file
(autoload 'cmake-mode "~/.emacscore/lisp/cmake" "Major mode for editing CMake files." t)
(add-to-list 'auto-mode-alist '("CMakeLists\\.txt\\'" . cmake-mode))
(add-to-list 'auto-mode-alist '("\\.cmake\\'" . cmake-mode))

;; Emacs UI and utils
(load "~/.emacscore/system.el")
(load "~/.emacscore/file-utils.el")
(load "~/.emacscore/text-utils.el")
(load "~/.emacscore/keybindings.el")
(load "~/.emacscore/ido.el")
(load "~/.emacscore/dired.el")
(load "~/.emacscore/gpg.el")
(load "~/.emacscore/ui.el")
(load "~/.emacscore/org/orgmode.el")
(load "~/.emacscore/jit-and-gc.el")
(load "~/.emacscore/vcs/magit.el")

;; Development
(load "~/.emacscore/dev/lsp-mode.el")
(load "~/.emacscore/dev/sed.el")
(load "~/.emacscore/dev/shell.el")
(load "~/.emacscore/dev/elisp.el")
(load "~/.emacscore/dev/erlang.el")
(load "~/.emacscore/dev/elixir.el")
(load "~/.emacscore/dev/company.el")
(load "~/.emacscore/dev/c.el")
(load "~/.emacscore/dev/common-lisp.el")
(load "~/.emacscore/dev/js.el")
(load "~/.emacscore/dev/gptel.el")
(load "~/.emacscore/dev/python.el")
(load "~/.emacscore/dev/rust.el")
(load "~/.emacscore/dev/lean.el")
(load "~/.emacscore/dev/ocaml.el")

;; Load miscellaneous things
(load "~/.emacscore/snippets.el")
(load "~/.emacscore/build/make.el")
(load "~/.emacscore/markups.el")
(load "~/.emacscore/dotfiles.el")
(load "~/.emacscore/mail.el")

;; do not load vterm on WSL, does not work anyway.  The WSL kernel
;; release contains "microsoft", e.g. "5.15.90.1-microsoft-standard-WSL2".
(unless (string-match-p "microsoft" (or operating-system-release ""))
  (load "~/.emacscore/term.el"))

;; do not use tabs for indentation at all
(setq-default indent-tabs-mode nil)

;; kill unneeded buffers
(when (get-buffer "*straight-process*")
  (kill-buffer "*straight-process*"))
(when (get-buffer "*straight-byte-compilation*")
  (kill-buffer "*straight-byte-compilation*"))

;; Helper functions

(defun update-package (package-name)
  "Fetch the latest version of PACKAGE-NAME using straight and rebuild it."
  (interactive "sPackage name: ")
  (straight-pull-package-and-deps package-name)
  (straight-rebuild-package package-name))

;; finally loaded everything
(message "All done, %s%s" (user-login-name) ".")
