;;; -*- lexical-binding: t; -*-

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

(straight-use-package 'use-package)

(defun coba-update-package (package)
  ;;breaks if packages and libs don't have the same name
  (interactive
   (list (straight--select-package "Update and reload package"
                                   #'straight--installed-and-buildable-p)))
  (straight-pull-package package)
  (straight-rebuild-package package)
  (load-library package))

(setq native-comp-async-report-warnings-errors 'silent)

;; Remove scroll, tool and menu bars

(scroll-bar-mode -1)

(tool-bar-mode -1)

(menu-bar-mode -1)

(recentf-mode 1)

(setq recentf-max-saved-items 10000)

(run-at-time nil (* 2 60) 'recentf-save-list)

;; Remove startup screen
(setq inhibit-splash-screen t
      inhibit-startup-message t
      inhibit-startup-echo-area-message t)

;; Show matching parenthesis
(show-paren-mode 1)

(electric-pair-mode)

;; Always indent with spaces
(setq-default indent-tabs-mode nil
              tab-width 2)

;; Remove trailing whitespace
(add-hook 'before-save-hook #'delete-trailing-whitespace)

;; I need better displays
(add-to-list 'default-frame-alist
             `(font . ,(format "BlexMono Nerd Font Mono-%d:weight=medium"
                               (if (eq system-type 'darwin) 14 11))))

(setq-default line-spacing 0.15)

;; Not-crazy scroll
(setq scroll-step 1
      scroll-conservatively 10000)

;; Keep init.el clean
(setq custom-file (expand-file-name "emacs-customize.el" user-emacs-directory))

(set-face-attribute 'variable-pitch nil
                    :family "IBM Plex Serif"
                    :weight 'regular
                    :height 1.05)

(setq shr-use-fonts nil)

(set-face-attribute 'fixed-pitch nil
                    :family "BlexMono Nerd Font Mono"
                    :weight 'medium)

(load custom-file 'noerror)

(setq delete-old-versions -1)

;; delete excess backup versions silently
(setq version-control t)

;; use version control
(setq vc-make-backup-files t)

;; make backups file even when in version controlled dir
(setq backup-directory-alist `(("." . "~/.emacs.d/backups")))

;; don't ask for confirmation when opening symlinked file
(setq vc-follow-symlinks t)

;; which directory to put backups file
(setq auto-save-file-name-transforms
      '((".*" "~/.emacs.d/auto-save-list/" t)))

;;transform backups file name
(setq inhibit-startup-screen t)

;; inhibit useless and old-school startup screen
(setq ring-bell-function 'ignore)

;; silent bell when you make a mistake
(setq coding-system-for-read 'utf-8)

;; use utf-8 by default
(setq coding-system-for-write 'utf-8)

;; sentence SHOULD end with only a point.
(setq sentence-end-double-space nil)

;; print a default message in the empty scratch buffer opened at startup
(setq initial-scratch-message nil)

(setq delete-by-moving-to-trash t)

(setq auth-sources '("~/.authinfo.gpg"))

(put #'downcase-region 'disabled nil)

(put #'upcase-region 'disabled nil)

(put #'narrow-to-region 'disabled nil)

(setopt help-window-select t)

(setopt fill-column 90)

(when (eq system-type 'darwin)
  (load "~/.emacs.d/lisp/emulate-mac-keyboard-mode.el")
  (emulate-mac-spanish-keyboard-mode)
  (setq mac-command-modifier 'control))

(defun coba-sync-init-with-system ()
  "Sync `init.el`, `ox-templates` and `snippets` from `~/.emacs.d` into `~/docs/repos/system/emacs/files`."
  (interactive)
  (shell-command
   "cp $HOME/docs/repos/system/emacs/files/init.el $HOME/.emacs.d/")
  (shell-command
   "cp $HOME/docs/repos/system/emacs/files/early-init.el $HOME/.emacs.d/")
  (shell-command
   "cp -r $HOME/docs/repos/system/emacs/files/lisp $HOME/.emacs.d/")
  (shell-command
   "cp -r $HOME/docs/repos/system/emacs/files/ox-templates $HOME/.emacs.d/")
  (shell-command
   "cp -r $HOME/.emacs.d/snippets $HOME/docs/repos/system/emacs/files/"))

(defun coba-sync-system ()
  (interactive)
  (let ((default-directory "~/docs/repos/system/computer/graphical/files/"))
    (shell-command
     "set -e
sway -C -c \"$PWD/sway/config\"
cp -r sway swayidle waybar ~/.config/
swaymsg reload
pkill -SIGUSR2 -x waybar")))

                                        ; Packages

;; Get correct path
(use-package exec-path-from-shell
  :straight t
  :config
  (exec-path-from-shell-initialize))

;; Visual
(use-package doom-themes
  :straight t
  :config
  (doom-themes-org-config)
  (setq doom-gruvbox-dark-variant "hard")
  (load-theme 'doom-gruvbox t))

(use-package memoize
  :straight t)

(use-package nerd-icons
  :straight t
  :after memoize)

(use-package mood-line
  :straight t
  :hook (after-init . mood-line-mode))

;; General - which-key
(use-package which-key
  :straight t
  :config (which-key-mode 1))

(use-package general
  :after which-key
  :straight t
  :config
  (setq general-override-states
        '(insert emacs hybrid normal visual motion operator replace))
  (general-create-definer
    coba-leader-def
    :states '(normal visual insert motion emacs)
    :keymaps 'override
    :prefix "SPC"
    :non-normal-prefix "C-SPC")
  (general-create-definer
    coba-local-leader-def
    :states '(normal visual motion)
    :prefix ",")
  (general-def
    "s-+" 'text-scale-increase "s--" 'text-scale-decrease "s-0"
    '(lambda ()
       (interactive)
       (text-scale-adjust 0))))

;; Evil
(use-package evil
  ;; revert if emacs-evil/evil/pull/2036 goes in
  :straight (:type git
                   :host github
                   :repo "emacs-evil/evil"
                   :remote "origin"
                   :branch "master"
                   :fork (:host github
                                :repo "cobac/evil"
                                :remote "cobac"
                                :branch
                                "coba/maintain-minibuffer-state"))
  :init
  (setopt evil-want-keybinding nil ;; for evil-collection
          evil-respect-visual-line-mode t)
  :custom
  (evil-want-minibuffer t)
  (evil-want-C-d-scroll nil)
  (evil-undo-system 'undo-redo)
  :config
  (general-def
    :states
    '(normal motion)
    "ñ"
    'consult-yank-pop
    "gA"
    'align-regexp
    "gc"
    'comment-dwim
    "gd"
    'xref-find-definitions
    "gR"
    'xref-find-references
    "gD"
    'eldoc
    "gi"
    'consult-imenu-multi
    "C-j"
    '(lambda ()
       (interactive)
       (evil-scroll-down 0)
       (recenter nil))
    "C-k"
    '(lambda ()
       (interactive)
       (evil-scroll-up 0)
       (recenter nil)))
  (defun coba--evil-search-region (forward)
    (unless (region-active-p)
      (user-error "No active region"))
    (let* ((visual (evil-visual-state-p))
           (beg (if visual (marker-position evil-visual-beginning)
                  (region-beginning)))
           (end (if visual (marker-position evil-visual-end)
                  (region-end)))
           (string (regexp-quote (buffer-substring-no-properties beg
                                                                 end))))
      (evil-set-jump)
      (when visual
        (evil-exit-visual-state))
      (goto-char beg)
      (evil-push-search-history string forward)
      (evil-search string forward t)))
  (defun coba-evil-search-region-forward ()
    "Search forward for the text covered by the active region."
    (interactive)
    (coba--evil-search-region t))
  (defun coba-evil-search-region-backward ()
    "Search backward for the text covered by the active region."
    (interactive)
    (coba--evil-search-region nil))
  (general-def
    :states
    '(visual)
    "C-="
    'count-words-region
    "g/"
    'coba-evil-search-region-forward
    "g?"
    'coba-evil-search-region-backward)
  (evil-mode 1))

(use-package goto-chg
  :straight t
  :after evil)

(use-package evil-collection
  :straight (:type git
                   :host github
                   :repo "emacs-evil/evil-collection") ;:branch "retain-selection")
  :after evil
  :custom (evil-collection-setup-minibuffer t)
  :config
  (evil-collection-init
   '(dired
     docker
     ediff
     elfeed
     image
     info
     magit
     magit-todos
     minibuffer
     mu4e
     nov
     org-present
     profiler
     smerge-mode
     tar-mode
     vterm
     xref)))

(use-package evil-anzu
  :straight t
  :after evil)

(use-package evil-surround
  :straight t
  :after evil
  :after evil
  :config (global-evil-surround-mode))

(setopt ediff-window-setup-function 'ediff-setup-windows-plain
        ediff-split-window-function 'split-window-horizontally)

(use-package evil-mc
  :straight t
  :after evil)

(use-package evil-numbers
  :straight (:type git
                   :host github
                   :repo "janpath/evil-numbers") ;:branch "retain-selection")
  :after evil
  :config
  (general-def
    :states
    '(normal motion visual)
    "C-a"
    'evil-numbers/inc-at-pt
    "C-x"
    'evil-numbers/dec-at-pt))

(use-package better-jumper
  :straight t
  :after evil
  :config (better-jumper-mode +1)
  (general-def
    :states
    'motion
    "C-o"
    'better-jumper-jump-backward
    "C-i"
    'better-jumper-jump-forward))

(use-package expand-region
  :straight t
  :config
  (general-def
    :keymaps 'override
    "C-f" 'er/expand-region
    "C-b" 'er/contract-region)
  ;; whyy
  (general-def
    :keymaps '(evil-motion-state-map evil-normal-state-map)
    "C-f" nil
    "C-b" nil))

;; (use-package git-timemachine
;;   :straight t
;;   :after evil
;;   :config
;;   ;; @see https://bitbucket.org/lyro/evil/issue/511/let-certain-minor-modes-key-bindings
;;   ;; Unavailable link
;;   (with-eval-after-load 'git-timemachine
;;     (evil-make-overriding-map git-timemachine-mode-map 'normal)
;;     ;; force update evil keymaps after git-timemachine-mode loaded
;;     (add-hook 'git-timemachine-mode-hook #'evil-normalize-keymaps)))

;; Vertico, Consult and completion
(use-package vertico
  :straight t
  :init (vertico-mode)
  :config
  (general-def
    :keymaps 'vertico-map
    :states
    '(motion insert)
    "C-k"
    'vertico-previous
    "C-j"
    'vertico-next
    "C-S-k"
    'vertico-previous-group
    "C-S-j"
    'vertico-next-group
    "C-l"
    'vertico-insert)
  (general-def
    :keymaps 'vertico-map
    :states
    '(normal)
    "<escape>"
    'minibuffer-keyboard-quit
    "gg"
    'vertico-first
    "G"
    'vertico-last))

(use-package posframe
  :straight t)

(use-package vertico-posframe
  :straight t
  :after (vertico posframe)
  :config
  (vertico-posframe-mode))

(use-package consult
  :straight t)

(use-package consult-dir
  :straight t
  :general
  (general-def
    :keymaps 'vertico-map
    :states '(insert normal motion)
    :predicate 'minibuffer-completing-file-name
    "C-f" #'consult-dir))

(use-package marginalia
  :straight t
  :config (marginalia-mode))

(use-package embark
  :straight t
  :after consult
  :bind (("C-." . embark-act)
         ("C-)" . embark-dwim))
  :config
  ;; C-d: kill-buffer during switch-to-buffer
  ;; https://www.reddit.com/r/emacs/comments/16g08me/killbuffer_from_the_minibuffer_after_mx/
  ;; no confirmation
  (setf (alist-get 'kill-buffer embark-pre-action-hooks)
        ())
  ;; ;; don't embark--restart
  (setf (alist-get 'kill-buffer embark-post-action-hooks)
        ())
  ;; ;; don't quit
  (setq embark-quit-after-action '((kill-buffer . nil) (t . t)))
  (general-def
    :keymaps 'minibuffer-local-map
    :states '(insert normal)
    "C-d" (general-simulate-key "C-. k C-j"))
  ;; https://github.com/oantolin/embark/wiki/Additional-Configuration#use-which-key-like-a-key-menu-prompt
  (defun embark-which-key-indicator ()
    "An embark indicator that displays keymaps using which-key.
The which-key help message will show the type and value of the
current target followed by an ellipsis if there are further
targets."
    (lambda (&optional keymap targets prefix)
      (if (null keymap)
          (which-key--hide-popup-ignore-command)
        (which-key--show-keymap
         (if (eq (plist-get (car targets) :type) 'embark-become)
             "Become"
           (format "Act on %s '%s'%s"
                   (plist-get (car targets) :type)
                   (embark--truncate-target (plist-get (car targets)
                                                       :target))
                   (if (cdr targets) "…" "")))
         (if prefix
             (pcase (lookup-key keymap prefix 'accept-default)
               ((and (pred keymapp) km) km)
               (_ (key-binding prefix 'accept-default)))
           keymap)
         nil nil t
         (lambda (binding)
           (not (string-suffix-p "-argument" (cdr binding))))))))
  (setq embark-indicators
        '(embark-which-key-indicator
          embark-highlight-indicator
          embark-isearch-highlight-indicator))
  (defun embark-hide-which-key-indicator (fn &rest args)
    "Hide the which-key indicator immediately when using the completing-read prompter."
    (which-key--hide-popup-ignore-command)
    (let ((embark-indicators
           (remq #'embark-which-key-indicator embark-indicators)))
      (apply fn args)))
  (advice-add #'embark-completing-read-prompter
              :around #'embark-hide-which-key-indicator))

(use-package embark-consult
  :straight t
  :after (embark consult)
  :config)

(use-package orderless
  :straight t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides
   '((file (styles basic partial-completion))))
  (completion-category-defaults nil)
  (completion-pcm-leading-wildcard t))

(use-package prescient
  :straight t
  :config (prescient-persist-mode))

(use-package vertico-prescient
  :straight t
  :after (vertico perscient)
  :config (vertico-prescient-mode))

(use-package wgrep
  :straight t
  :hook (wgrep-setup . evil-normal-state))

(use-package transient
  :straight t)

(use-package transient-posframe
  :straight t
  :after posframe
  :config (transient-posframe-mode t))

(coba-leader-def
  "f"
  '(:ignore t
            :which-key "Files")
  "ff"
  'find-file
  "fr"
  'recentf
  "fy"
  '(lambda ()
     (interactive)
     (let ((path
            (cond (buffer-file-name buffer-file-name)
                  ;; subtree-aware, unlike `default-directory'
                  ((derived-mode-p 'dired-mode)
                   (dired-current-directory))
                  (t default-directory))))
       (if path
           (progn
             (kill-new path)
             (message "%s" path))
         (user-error "Buffer has no associated path"))))
  "FF"
  'project-find-file
  ;; "fz" 'counsel-fzf
  "SPC"
  'switch-to-buffer
  "x"
  'execute-extended-command
  "/"
  'consult-ripgrep
  "T"
  'consult-them
  "!"
  'async-shell-command
  "¡"
  'shell-command
  ":" 'eval-expression)

(let* ((file-pairs
        '(("fi" . "~/docs/repos/system/emacs/files/init.el")
          ("fs" . "~/docs/repos/system/")
          ("fp" . "~/docs/")
          ("fP" . "~/docs/work/motherduck/repos/")
          ("fo" . "~/docs/oros/main.ledger")
          ("fe" . "~/.emacs.d/straight/repos/")))
       (find-file-or-ido-dir
        (lambda (path)
          (lambda ()
            (interactive)
            (cond ((file-directory-p path)
                   (ido-find-file-in-dir path))
                  ((file-regular-p path)
                   (find-file path))
                  (t
                   (error "Path is neither a file nor directory: %s"
                          path))))))
       (flat-list-of-pairs
        (mapcan (lambda (pair)
                  (list (car pair)
                        (funcall find-file-or-ido-dir (cdr pair))))
                file-pairs)))
  (eval (cons 'coba-leader-def flat-list-of-pairs) t))

(use-package hydra
  :straight t
  :after evil
  :config
  (defhydra coba-hydra-windows ()
    "Manage window movement with evil-window funcions."
    ("h" evil-window-left)
    ("j" evil-window-down)
    ("k" evil-window-up)
    ("l" evil-window-right)
    ("C-h" shrink-window-horizontally)
    ("C-j" shrink-window)
    ("C-k" enlarge-window)
    ("C-l" enlarge-window-horizontally)
    ("s" split-window-horizontally)
    ("d" delete-window)))

(coba-leader-def
  "w"
  'coba-hydra-windows/body
  "dd"
  'evil-delete-buffer
  "s"
  '(:ignore t
            :which-key "Split")
  "sd"
  'delete-other-windows
  "sh"
  'split-window-below
  "ss"
  'split-window-horizontally
  "sr"
  'evil-window-rotate-downwards
  "l"
  'evil-window-next
  "bs"
  'save-some-buffers
  "by"
  '(lambda ()
     (interactive)
     (let ((name (buffer-name)))
       (kill-new name)
       (message "%s" name)))
  "br"
  'rename-buffer)

;; when the emacs server starts before the graphical session (systemd service)
;; it doesn't have graphical env vars
;; this hook copies them to the server from graphical clients when initialized
(add-hook 'server-after-make-frame-hook
          (lambda ()
            (when (display-graphic-p)
              (dolist (name '("WAYLAND_DISPLAY" "DISPLAY" "SWAYSOCK"
                              "XDG_SESSION_TYPE" "XDG_CURRENT_DESKTOP"))
                (when-let* ((value (getenv name (selected-frame))))
                  (setenv name value))))))

(use-package openwith
  :straight (:type git
                   :host github
                   :repo "cobac/openwith")
  :config
  (setq openwith-associations (list
                               (list
                                (openwith-make-extension-regexp
                                 '("mpg"
                                   "mpeg"
                                   "mp3"
                                   "mp4"
                                   "avi"
                                   "wmv"
                                   "wav"
                                   "mov"
                                   "flv"
                                   "ogm"
                                   "ogg"
                                   "mkv"))
                                "vlc" '(file))
                               (list
                                (openwith-make-extension-regexp
                                 '("doc" "docx" "xls" "ppt" "pptx" "odt"
                                   "ods" "odg" "odp"))
                                "libreoffice" '(file))
                               (list
                                (openwith-make-extension-regexp
                                 '("pdf" "ps" "ps.gz" "dvi"))
                                "zathura" '(file))))
  (openwith-mode 1))

(use-package magit
  :straight t
  :after (evil transient)
  :custom
  (magit-diff-refine-hunk 'all)
  (magit-diff-refine-ignore-whitespace t)
  (magit-ediff-dwim-show-on-hunks t)
  (magit-diff-fontify-hunk 'all)
  (magit-diff-use-indicator-faces t)
  :config
  (custom-set-faces
   '(magit-diff-added ((t :foreground unspecified)))
   '(magit-diff-removed ((t :foreground unspecified)))
   '(magit-diff-added-highlight
     ((t :foreground unspecified :background unspecified :weight unspecified
         :inherit magit-diff-added)))
   '(magit-diff-removed-highlight
     ((t :foreground unspecified :background unspecified :weight unspecified
         :inherit magit-diff-removed)))
   ;; doom-themes' current-hunk backgrounds (see `doom-themes-base')
   `(diff-refine-added
     ((t :inverse-video nil :inherit nil
         :background ,(doom-blend 'vc-added 'bg 0.6))))
   `(diff-refine-removed
     ((t :inverse-video nil :inherit nil
         :background ,(doom-blend 'vc-deleted 'base3 0.6)))))
  (load "~/.emacs.d/lisp/magit-hacks.el")
  (defun coba-magit-remote-ssh-url (read-url prompt &optional suggested-url)
    (when
        (and (equal prompt "Remote url")
             (stringp suggested-url)    ; can be nil if no origin
             (or (string-prefix-p "https://github.com/cobac/"
                                  suggested-url)
                 (string-prefix-p "https://github.com/motherduckdb/"
                                  suggested-url)))
      (setq suggested-url
            (concat "git@github.com:"
                    (substring suggested-url (length "https://github.com/")))))
    (funcall read-url prompt suggested-url))
  (advice-remove #'magit-read-url #'coba-magit-remote-ssh-url)
  (advice-add #'magit-read-url :around #'coba-magit-remote-ssh-url)
  (coba-leader-def
    "g" 'magit-status
    "G" 'magit-blame-addition)
  (general-def
    :keymaps
    'git-rebase-mode-map
    "C-j"
    'git-rebase-move-line-down
    "C-k"
    'git-rebase-move-line-up)
  (defun coba-magit-push-all ()
    "Push to all remotes.
From https://www.reddit.com/r/emacs/comments/ja97xs"
    (interactive)
    (mapcar
     (lambda (remote) ;; Loops through the remotes returned by magit-list-remotes
       (magit-run-git-async
        "push" "-v" remote (magit-get-current-branch))) ;; Simply run git push -v {{remote}} {{current-branch}}
     (magit-list-remotes)) ;; Returns all remotes configured
    )
  (defun coba-magit-diff-to-main ()
    "Diff HEAD to main"
    (interactive)
    (magit-diff-range (concat (magit-main-branch) "..HEAD")))
  (transient-append-suffix
    'magit-push
    "e" '("a" "Push all" coba-magit-push-all))
  (transient-append-suffix
    'magit-diff
    "d" '("D" "Diff to main" coba-magit-diff-to-main))
  (evil-set-initial-state 'magit-commit-message-section-map 'insert)
  (add-hook 'magit-section-movement-hook
            #'magit-status-maybe-update-revision-buffer)
  (add-hook 'magit-mouse-set-point-hook
            #'magit-status-maybe-update-revision-buffer)
  (magit-add-section-hook 'magit-status-sections-hook
                          'magit-insert-worktrees
                          'magit-insert-status-headers t)
  (put 'magit-status-mode 'magit-diff-default-arguments
       '("--no-ext-diff" "--ignore-submodules=dirty"))
  (remove-hook 'magit-status-headers-hook #'magit-insert-tags-header))

;; (use-package forge
;;   :straight t
;;   :after magit)

(use-package magit-todos
  :straight t
  :after magit
  :config
  (global-hl-todo-mode 1)
  (general-def 'magit-mode-map
    "C-S-t" 'magit-todos-list))

;; Lisp

(use-package evil-cleverparens
  :straight t
  :hook (emacs-lisp-mode scheme-mode))

(coba-local-leader-def
  :keymaps
  '(emacs-lisp-mode-map
    lisp-interaction-mode-map)
  "," 'eval-last-sexp "r" 'eval-region "b" 'eval-buffer)

(use-package prettier-elisp
  :straight (prettier-elisp
             :type git
             :host github
             :repo "KarimAziev/prettier-elisp"))

(use-package paren-face
  :straight t
  :init (global-paren-face-mode)
  :config
  (set-face-attribute 'parenthesis nil
                      :inherit 'font-lock-comment-face
                      :foreground 'unspecified))

(use-package geiser
  :straight t
  :config
  (coba-local-leader-def
    :keymaps 'geiser-mode-map
    "," #'geiser-eval-definition
    "r" #'geiser-eval-region
    "b" #'geiser-eval-buffer)
  (general-def
    :keymaps '(geiser-mode-map geiser-repl-mode-map)
    :states '(motion normal)
    "gD" 'geiser-doc-look-up-manual)
  (general-def
    :states '(motion insert)
    :keymaps '(geiser-repl-mode-map)
    "C-k" #'comint-previous-input
    "C-j" #'comint-next-input))

(use-package geiser-guile
  :straight t)

(use-package lacarte
  :straight t
  :config
  (coba-leader-def "L" #'lacarte-execute-menu-command))

;; Project
(defun coba-project-root-override (dir)
  "Find DIR's project root by searching for a '.project.el' file.

If this file exists, it marks the project root. For convenient compatibility
with Projectile, '.projectile' is also considered a project root marker.

https://blog.jmthornton.net/p/emacs-project-override"
  (let ((root
         (or (locate-dominating-file dir ".project.el")
             (locate-dominating-file dir ".projectile")))
        (backend
         (ignore-errors
           (vc-responsible-backend dir))))
    (when root
      (if (version<= emacs-version "28")
          (cons 'vc root)
        (list 'vc backend root)))))

(use-package project
  :straight t
  :config
  (add-hook 'project-find-functions #'coba-project-root-override))

;; Org
(use-package org
  :straight t
  :config
  (set-face-attribute 'org-headline-done nil :strike-through t)
  (setq org-agenda-files
        '("~/docs/org/todo.org"
          "~/docs/org/work.org"
          "~/docs/org/refile.org"
          "~/docs/org/annuals.org")
        org-agenda-span 7
        org-agenda-start-on-weekday 1
        org-enforce-todo-dependencies t
        org-enforce-todo-checkbox-dependencies t
        org-log-done (quote time)
        org-log-readline (quote time)
        org-log-reschedule (quote time)
        org-refile-allow-creating-parent-nodes 'confirm
        org-archive-location "~/docs/org/archive.org::* From ??"
        org-deadline-warning-days 14
        org-refile-use-outline-path t
        org-extend-today-until 4
        org-use-property-inheritance t
        calendar-date-style 'european
        org-outline-path-complete-in-steps nil
        calendar-week-start-day 1
        org-default-notes-file "~/docs/org/refile.org"
        org-capture-templates
        '(("t"
           "Todo"
           entry
           (file "~/docs/org/refile.org")
           "* TODO %?"
           :empty-lines 1)
          ("l"
           "Link"
           entry
           (file "~/docs/org/refile.org")
           "* TODO [%?[][]]\n:PROPERTIES:\n:CREATED: %U\n:END:"
           :empty-lines 1)
          ("f"
           "File link"
           entry
           (file "~/docs/org/refile.org")
           "* TODO %A\n:PROPERTIES:\n:CREATED: %U\n:END:"
           :empty-lines 1)
          ("c"
           "Check Computer"
           entry
           (file+olp "~/docs/org/todo.org" "Computer" "Check")
           "* TODO [%?[][]]\n:PROPERTIES:\n:CREATED: %U\n:END:"
           :empty-lines 1)
          ("p"
           "Check Psychology"
           entry
           (file+olp "~/docs/org/todo.org" "Psychology" "Check")
           "* TODO [%?[][]]\n:PROPERTIES:\n:CREATED: %U\n:END:"
           :empty-lines 1)
          ("m"
           "Movies"
           entry
           (file+olp "~/docs/org/todo.org" "Leisure" "Movies")
           "* TODO %?"
           :empty-lines 1)
          ("n"
           "Movies waiting"
           entry
           (file+olp "~/docs/org/todo.org" "Leisure" "Movies" "Waiting")
           "* TODO %?"
           :empty-lines 1)
          ("s"
           "Series"
           entry
           (file+olp "~/docs/org/todo.org" "Leisure" "Series")
           "* TODO %?"
           :empty-lines 1)
          ("w"
           "Series waiting"
           entry
           (file+olp "~/docs/org/todo.org" "Leisure" "Series" "Waiting")
           "* TODO %?"
           :empty-lines 1)
          ("b"
           "Books"
           entry
           (file+olp "~/docs/org/todo.org" "Leisure" "Books")
           "* TODO %?"
           :empty-lines 1)
          ("o"
           "Otro"
           entry
           (file+olp "~/docs/org/todo.org" "Other")
           "* TODO %?"
           :empty-lines 1))
        org-refile-targets
        (quote (("~/docs/org/todo.org" :maxlevel . 10)
                ("~/docs/org/annuals.org" :maxlevel . 10)))
        org-todo-keywords '((sequence "TODO" "WAITING" "|" "DONE" "CANCELED"))
        org-agenda-custom-commands
        '(("w"
           "Weekly view"
           ((org-ql-block '(and (todo "WAITING"))) (agenda)))))
  (general-define-key
   :keymaps
   'org-capture-mode-map
   [remap evil-save-and-close]
   'org-capture-finalize
   [remap evil-save-modified-and-close]
   'org-capture-finalize
   [remap evil-quit]
   'org-capture-kill)
  (setq-default org-display-custom-times t)
  (setq org-time-stamp-custom-formats
        '("<%Y-%m-%e, %a>" . "<%Y-%m-%e, %a %H:%M>"))
  (coba-leader-def
    "c" 'org-capture
    "a" '(:ignore t
                  :which-key "Org-Agenda")
    "aa"
    '(lambda ()
       (interactive)
       (coba-org-agenda-weekly))
    "o"
    '(lambda ()
       (interactive)
       (find-file "~/docs/org/todo.org"))
    "R"
    '(lambda ()
       (interactive)
       (find-file "~/docs/org/refile.org"))
    "ad"
    '(lambda ()
       (interactive)
       (org-ql-search
         "~/docs/org/todo.org"
         '(and (done)
               (level < 4))
         :sort '(date priority todo)))
    "ap"
    '(lambda ()
       (interactive)
       (org-ql-search
         (org-agenda-files)
         '(and (tags "track")
               (or (todo "TODO")
                   (todo "WAITING")))
         :title "Projects"
         :sort '(date priority todo)
         :super-groups '((:auto-property "Project")))
       (delete-other-windows)))
  (defun coba-org-agenda-weekly ()
    "Helper to open Agenda in weekly view by default."
    (org-agenda nil "w")
    (delete-other-windows))
  (general-def
    :states '(normal motion)
    :keymaps
    'org-mode-map
    "C-t"
    'org-todo
    "C-S-T"
    'coba-org-todo-yesterday-twice
    "ga"
    'org-archive-subtree-default
    "gr"
    'org-refile
    "gR"
    'org-refile-goto-last-stored
    "gG"
    'consult-outline
    "C-P"
    'org-latex-preview)
  (general-def
    :states '(normal motion)
    :keymaps
    'org-agenda-mode-map
    "ga"
    'org-agenda-archive
    "C-t"
    'org-agenda-todo
    "C-S-T"
    'coba-org-agenda-todo-yesterday-twice)
  (coba-local-leader-def
    :keymaps
    'org-agenda-mode-map
    "s"
    'org-agenda-schedule
    "d"
    'org-agenda-deadline)
  (defun coba-org-todo-yesterday-twice ()
    "Call `org-todo-yesterday` twice."
    (interactive)
    (org-todo-yesterday)
    (org-todo-yesterday))
  (defun coba-org-agenda-todo-yesterday-twice ()
    "Call `org-todo-yesterday` twice."
    (interactive)
    (org-agenda-todo-yesterday)
    (org-agenda-todo-yesterday))
  (general-def
    :states '(normal motion)
    :keymaps
    'org-ql-view-map
    "ga"
    'org-agenda-archive)
  (coba-local-leader-def
    :keymaps 'org-mode-map
    :states
    '(normal motion)
    "s" 'org-schedule
    "d" 'org-deadline
    "t" 'org-set-tag-command)
  (add-hook 'org-mode-hook 'org-indent-mode)
  (add-hook 'org-mode-hook (lambda ()
                             (electric-indent-local-mode -1)))
  (org-babel-do-load-languages
   'org-babel-load-languages '((R . t)
                               (dot . t)))
  (setq org-confirm-babel-evaluate nil)
  (setf org-babel-default-header-args:R '((:output . "results")))
  (setq org-format-latex-options
        (plist-put org-format-latex-options :scale 1.85)))

(use-package org-present
  :after org
  :straight t)

(use-package evil-org
  :straight t
  :after org
  :config
  (add-hook 'org-mode-hook 'evil-org-mode)
  (add-hook 'evil-org-mode-hook (lambda ()
                                  (evil-org-set-key-theme)))
  (require 'evil-org-agenda)
  (evil-org-agenda-set-keys))

(use-package org-super-agenda
  :straight (:host github
                   :repo "alphapapa/org-super-agenda")
  :after org
  :general
  (general-def
    'org-super-agenda-header-map
    "j"
    'org-agenda-next-item
    "k"
    'org-agenda-previous-item)
  :config
  (setq org-super-agenda-groups
        '(
          ;;(:discard(:and(:category "Annuals" :scheduled past)))
          (:name "Today's deadlines" :deadline today :order 1)
          (:name "Overdue" :deadline past :order 0)
          (:name "Habits" :habit t :order 30)
          (:name
           "Today's Annuals"
           :and (:category "Annuals" :scheduled today)
           :order 3)
          (:name
           "Annuals"
           :and (:category "Annuals" :scheduled future)
           :order 80)
          (:name "Schedule" :time-grid t :order 2)
          (:name "Scheduled" :scheduled today :order 4)
          (:name "Deadlines" :deadline future :order 11)
          (:name "Refile" :scheduled past :order 99)))
  (org-super-agenda-mode))

(use-package transient
  :straight t)

(use-package org-ql
  :straight (:host github
                   :repo "alphapapa/org-ql")
  :after org)

(use-package org-modern
  :straight t
  :config
  (with-eval-after-load 'org
    (global-org-modern-mode))
  (setq org-modern-keyword nil
        org-modern-todo nil
        org-modern-tag nil
        org-modern-checkbox nil
        org-modern-footnote nil
        org-modern-star 'replace
        org-modern-block-name nil))

(use-package org-download
  :straight t
  :after general
  :config
  (coba-local-leader-def 'org-mode-map "p" 'org-download-clipboard)
  (setq-default org-download-image-dir "~/docs/brain/pictures"
                org-download-heading-lvl nil))

(use-package org-roam
  :after org
  :straight (:host
             github
             :repo "org-roam/org-roam"
             :branch "main"
             :files ("*.el" "out" "extensions/*.el"))
  :general
  (coba-leader-def "r" 'org-roam-node-find)
  (general-def :keymaps 'org-mode-map "C-i" 'org-roam-node-insert)
  (coba-local-leader-def
    :keymaps
    'org-mode-map
    ","
    'org-roam-buffer-toggle
    "i"
    'org-id-get-create
    "r"
    'coba-org-roam-node-rename)
  (general-unbind
    :keymaps 'org-roam-mode-map
    :states
    '(normal visual motion)
    "SPC")
  (general-def
    :keymaps 'org-roam-mode-map
    :states
    '(normal visual motion)
    "q"
    'evil-delete-buffer)
  :init (setq org-roam-v2-ack t)
  :config
  (setopt org-roam-directory (file-truename "~/docs/brain")
          org-roam-db-location "~/docs/brain/.roam.db"
          org-roam-node-display-template
          (concat "${title:*} "
                  (propertize
                   "${tags:10}"
                   'face
                   'org-tag))
          org-roam-capture-templates
          '(("r" "default" plain "%?"
             :target
             (file+head
              "${slug}.org"
              ":PROPERTIES:\n:ROAM_ALIASES:\n:ROAM_REFS:\n:END:\n#+STARTUP: latexpreview\n#+filetags:\n#+title: ${title}\n")
             :immediate-finish t
             :unnarrowed t)
            ("w" "motherduck" plain "%?"
             :target
             (file+head
              "motherduck/${slug}.org"
              ":PROPERTIES:\n:ROAM_ALIASES:\n:ROAM_REFS:\n:END:\n#+STARTUP: latexpreview\n#+filetags: motherduck\n#+title: ${title}\n")
             :immediate-finish t
             :unnarrowed t)
            ("p" "bib" plain "%?"
             :target
             (file+head
              "${citekey}.org"
              ":PROPERTIES:\n:ROAM_ALIASES: \"${author-abbrev}(${year}): ${title}\"\n:END:\n#+STARTUP: latexpreview\n#+filetags:\n#+title: ${citekey}\n")
             :immediate-finish t
             :unnarrowed t)))
  (defun coba-org-roam-node-rename ()
    "Rename the Org-roam node at point."
    (interactive)
    (let* ((node (org-roam-node-at-point 'assert))
           (title (org-trim
                   (read-string "New title: "
                                (org-roam-node-title node)))))
      (when (string-empty-p title)
        (user-error "Node title cannot be empty"))
      (org-with-wide-buffer
       (if
           ;; file-level node
           (zerop (org-roam-node-level node))
           (let* ((old-file (buffer-file-name))
                  (slug (org-roam-node-slug
                         (org-roam-node-create :title title)))
                  (new-file (expand-file-name
                             (concat slug ".org")
                             (file-name-directory old-file)))
                  (rename-file-p
                   (not (equal (file-truename old-file)
                               (file-truename new-file)))))
             (when (and rename-file-p (file-exists-p new-file))
               (user-error "File already exists: %s" new-file))
             (org-roam-set-keyword "title" title)
             (save-buffer)
             (when rename-file-p
               (rename-visited-file new-file)))
         ;; headline-level node
         (org-edit-headline title)))))
  (evil-set-initial-state 'org-roam-mode 'motion)
  ;; Show hierarchy of nodes from https://github.com/org-roam/org-roam/issues/1565
  ;; (cl-defmethod org-roam-node-filetitle ((node org-roam-node))
  ;;   "Return the file TITLE for the node."
  ;;   (org-roam-get-keyword "TITLE" (org-roam-node-file node)))
  ;; (cl-defmethod org-roam-node-hierarchy ((node org-roam-node))
  ;;   "Return the hierarchy for the node."
  ;;         (olp (org-roam-node-olp node))
  ;;         (level (org-roam-node-level node))
  ;;         (filetitle (org-roam-node-filetitle node)))
  ;;     (concat
  ;;      title
  ;;      (if (> level 0)
  ;;          (concat ", from " filetitle))
  ;;      (if (> level 1)
  ;;          (concat " -> " (string-join olp " -> "))))))
  ;;(setq org-roam-node-display-template "${hierarchy:*} ${tags:20}")
  (org-roam-db-autosync-enable)
  (defun coba-diario (&optional arg)
    "Write to `org-roam-directory/diario'."
    (interactive "P")
    (let* ((now (if arg
                    (org-read-date nil t)
                  (current-time)))
           (year-month (format-time-string "%Y-%m" now))
           (day-num (format-time-string "%d" now))
           (day-name (format-time-string "%A" now))
           (heading (format "* %s %s" day-num day-name))
           (dailies-dir (expand-file-name "diario" org-roam-directory))
           (file-path (expand-file-name (concat year-month ".org")
                                        dailies-dir)))
      (unless (file-directory-p dailies-dir)
        (make-directory dailies-dir t))
      (find-file file-path)
      (goto-char (point-min))
      (if (search-forward heading nil t)
          (beginning-of-line)
        (goto-char (point-max))
        (unless (bobp)
          (newline))
        (insert heading)
        (newline))))
  (coba-leader-def "fd" 'coba-diario))

(use-package org-roam-ui
  :after org-roam
  :straight (:host
             github
             :repo "org-roam/org-roam-ui"
             :branch "main"
             :files ("*.el" "out"))
  :hook (after-init . org-roam-ui-mode)
  :config
  (setq org-roam-ui-sync-theme t
        org-roam-ui-follow nil
        org-roam-ui-update-on-save t
        org-roam-ui-open-on-start nil))

(use-package corfu
  :straight t
  :init (global-corfu-mode)
  :custom
  (corfu-cycle t)
  (corfu-auto t)
  (corfu-auto-delay 0.2)
  (corfu-auto-prefix 2)
  (corfu-preselect 'first)
  :config
  (corfu-history-mode)
  (setq corfu-popupinfo-delay '(0.5 . 0.3))
  (corfu-popupinfo-mode)
  (general-def
    ;; override with predicates needed for C-k
    :keymaps 'override
    :states 'insert
    :predicate '(and (bound-and-true-p corfu-mode)
                     (bound-and-true-p completion-in-region-mode))
    "C-j" 'corfu-next
    "C-k" 'corfu-previous
    "TAB" 'corfu-complete
    "<tab>" 'corfu-complete
    "C-l" 'corfu-complete)
  (general-unbind 'corfu-map
    "RET"
    "<return>"))

(use-package cape
  :straight t
  :init
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-keyword)
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-abbrev))

(use-package corfu-prescient
  :straight t
  :after corfu
  :config (corfu-prescient-mode))

;; Indent
(use-package aggressive-indent
  :straight t
  :config
  (global-aggressive-indent-mode 1)
  (add-to-list 'aggressive-indent-excluded-modes 'html-mode)
  (add-to-list 'aggressive-indent-excluded-modes 'html-ts-mode))

;; Reference management

(use-package citar
  :straight t
  :after org-roam
  :hook (LaTeX-mode . citar-capf-setup)
  (org-mode . citar-capf-setup)
  :config
  (coba-leader-def
    "pp" 'citar-open "pf"
    '(lambda ()
       (interactive)
       (find-file "~/docs/brain/bib.bib")))
  (setq citar-bibliography '("~/docs/brain/bib.bib")
        citar-notes-paths '("~/docs/brain/")
        citar-library-paths '("~/docs/brain/pdf")))

(use-package citar-org-roam
  :straight t
  :after citar
  :config
  (setq citar-org-roam-note-capture-key "p")
  (citar-org-roam-mode))

;; (use-package citar-embark
;;   :after citar embark
;;   :no-require
;;   :config (citar-embark-mode))

(defun coba-file-content-as-string (filename)
  "Return the contents of FILENAME as string.
    https://gist.github.com/bigodel/56a4627afdfe9ad28f6dcc68b89a97f8"
  (with-temp-buffer
    (insert-file-contents filename)
    (buffer-string)))

(use-package graphviz-dot-mode
  :straight t
  :config
  (setq graphviz-dot-indent-width 4))

(use-package dumb-jump
  :straight t
  :config
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))

;; Flyckeck
(use-package flycheck
  :straight t
  :config
  (general-def
    :states
    '(normal motion)
    "gB" 'flycheck-list-errors
    "gJ" 'flycheck-next-error
    "gK" 'flycheck-previous-error)
  (add-hook 'after-init-hook #'global-flycheck-mode))

(use-package flycheck-eglot
  :straight t
  :after (flycheck eglot)
  :config
  (global-flycheck-eglot-mode 1))

(use-package eglot
  :straight t
  :config
  (add-to-list
   'eglot-server-programs
   '((python-mode python-ts-mode)
     . ("basedpyright-langserver" "--stdio")))
  (setq-default eglot-workspace-configuration
                '(:basedpyright
                  (:analysis
                   (:typeCheckingMode "standard"
                                      :inlayHints (:variableTypes :json-false)))))
  (general-def
    'eglot-mode-map
    :states
    '(normal motion)
    "gr" 'eglot-rename
    "C-l" 'eglot-code-actions))

(use-package eglot-booster
  :straight (eglot-booster
             :type git
             :host github
             :repo "jdtsmith/eglot-booster")
  :after eglot
  :config (eglot-booster-mode))

;; formatters
(use-package apheleia
  :straight t
  :hook ((python-mode python-ts-mode) . apheleia-mode)
  :config
  (setf (alist-get 'python-mode apheleia-mode-alist) '(ruff-isort ruff)
        (alist-get 'python-ts-mode apheleia-mode-alist) '(ruff-isort ruff)))

(use-package format-all
  :straight t
  :after apheleia
  :general
  (general-def
    'ess-r-mode-map
    :states '(normal motion) "gf" 'format-all-buffer))

;; Yasnippets

(use-package yasnippet
  :straight t
  :config
  (yas-global-mode 1)
  (define-key yas-minor-mode-map (kbd "SPC") yas-maybe-expand))

;; TODO: Pamparam repetition, or anki-el, or org-drill

;; Spellchecking

(setq ispell-program-name "aspell"
      ispell-extra-args '("--sug-mode=ultra"))

(add-hook 'text-mode-hook 'flyspell-mode)

(add-hook 'prog-mode-hook 'flyspell-prog-mode)

(use-package auto-dictionary
  :straight (:type git
                   :host github
                   ;; fork that uses ispell instead of hardcoded word lists.
                   ;; it also only scans only 100 words before and after the
                   ;; cursor instead of the whole buffer,
                   ;; that should be enough to prevent hangs
                   :repo "813gan/auto-dictionary-mode")
  :config
  (setopt adict-operation-mode 'ispell
          adict-dictionary-list-ispell '("en" "es" "nl"))
  (add-hook
   'flyspell-mode-hook (lambda ()
                         (auto-dictionary-mode 1)))
  (coba-leader-def "zz" 'adict-change-dictionary))

(use-package elfeed
  :straight t
  :custom
  (elfeed-feeds '("https://archlinux.org/feeds/news/"
                  "https://cobac.eu/rss.xml"))
  :general
  (coba-leader-def
    "E"
    '(lambda ()
       (interactive)
       (elfeed)
       (elfeed-update))))

;; Dired

(use-package dired
  :hook (dired-mode . dired-hide-details-mode)
  :config)

(use-package dired-subtree
  :straight t
  :after dired)

(use-package dired-filter
  :straight t)

;; Olivetti
(use-package olivetti
  :straight t
  :after polymode
  :config (coba-leader-def "W" 'olivetti-mode)
  ;; WAITING: Remove if github.com/polymode/polymode/pull/340 get's merged
  (add-to-list
   'polymode-move-these-minor-modes-from-old-buffer 'olivetti-mode)
  (add-to-list
   'polymode-move-these-vars-from-old-buffer 'olivetti-body-width)
  (add-hook 'olivetti-mode-on-hook #'visual-line-mode))

;; Libvterm
(use-package vterm
  :init (setq vterm-always-compile-module t)
  :straight (:type git
                   :host github
                   :repo "akermu/emacs-libvterm"))

(use-package multi-vterm
  :straight t
  :general (coba-leader-def "RET" 'coba-multi-vterm-side)
  :config
  (add-to-list 'display-buffer-alist
               '("\\*vterminal<"
                 (display-buffer-in-side-window)
                 (side . right)
                 (window-width . 0.5)
                 (window-parameters . ((no-delete-other-windows . t)))))
  ;; `multi-vterm' uses `switch-to-buffer', which ignores
  ;; `display-buffer-alist' unless told otherwise
  (defun coba-multi-vterm-side ()
    (interactive)
    (let ((switch-to-buffer-obey-display-actions t))
      (multi-vterm))))

(use-package lsp-mode
  :straight t
  :init (setq lsp-keymap-prefix "C-l")
  ;; Optimization stuff
  (setq gc-cons-threshold 100000000
        read-process-output-max (* 1024 1024)
        lsp-completion-provider
        :capf
        lsp-idle-delay 0.500)
  :hook ((lsp-mode . lsp-enable-which-key-integration))
  :general
  (general-def 'lsp-browser-mode-map "q" 'quit-window)
  (general-def 'lsp-mode-map "C-l i" 'lsp-ivy-workspace-symbol)
  :config
  (evil-set-initial-state 'lsp-browser-mode 'motion)
  (setq lsp-headerline-breadcrumb-segments '(symbols)
        lsp-log-io t
        lsp-print-performance t
        lsp-modeline-code-actions-segments '(count name)
        lsp-lens-enable nil))

;; ==========================
;; From https://github.com/blahgeek/emacs-lsp-booster
(defun lsp-booster--advice-json-parse (old-fn &rest args)
  "Try to parse bytecode instead of json."
  (or
   (when (equal (following-char) ?#)
     (let ((bytecode (read (current-buffer))))
       (when (byte-code-function-p bytecode)
         (funcall bytecode))))
   (apply old-fn args)))

(advice-add (if (progn
                  (require 'json)
                  (fboundp 'json-parse-buffer))
                'json-parse-buffer
              'json-read)
            :around
            #'lsp-booster--advice-json-parse)

(defun lsp-booster--advice-final-command (old-fn cmd &optional test?)
  "Prepend emacs-lsp-booster command to lsp CMD."
  (let ((orig-result (funcall old-fn cmd test?)))
    (if (and (not test?) ;; for check lsp-server-present?
             (not (file-remote-p default-directory)) ;; see lsp-resolve-final-command, it would add extra shell wrapper
             lsp-use-plists
             (not (functionp 'json-rpc-connection)) ;; native json-rpc
             (executable-find "emacs-lsp-booster"))
        (progn
          (when-let
              ((command-from-exec-path
                (executable-find
                 (car
                  orig-result)))) ;; resolve command from exec-path (in case not found in $PATH)
            (setcar orig-result command-from-exec-path))
          (message "Using emacs-lsp-booster for %s!" orig-result)
          (cons "emacs-lsp-booster" orig-result))
      orig-result)))

(advice-add 'lsp-resolve-final-command :around
            #'lsp-booster--advice-final-command)

;; ==========================
;; end of copied snippet

;; gpg passwords

(defun coba-lookup-password (&rest keys)
  "Helper to get KEYS from emacsclient."
  (when-let* ((result (apply #'auth-source-search keys)))
    (funcall (plist-get (car result) :secret))))

;; Languages


;; Systemd
(use-package systemd
  :straight t)

(use-package eterm-256color
  :straight t
  :config (add-hook 'term-mode-hook #'eterm-256color-mode))

;; Markdown
(use-package markdown-mode
  :straight t
  :mode
  (("README\\.md\\'" . gfm-mode)
   ("\\.md\\'" . markdown-mode)
                                        ;("\\.Rmd\\'" . markdown-mode)
   ("\\.markdown\\'" . markdown-mode))
  :config
  (general-def 'markdown-view-mode-map "q" 'quit-window)
  (setq markdown-hide-markup nil))

;; Polymode
(use-package polymode
  :straight t
  :config
  (let ((cancel-buffer-local-timers
         (lambda ()
           (dolist (variable '(aggressive-indent--idle-timer
                               adict-timer))
             (when
                 (and (boundp variable)
                      (timerp (symbol-value variable)))
               (cancel-timer (symbol-value variable))
               (set variable nil))))))
    (add-hook 'change-major-mode-hook cancel-buffer-local-timers)
    (add-hook 'kill-buffer-hook cancel-buffer-local-timers)))

(use-package poly-org
  :straight (:type git
                   :host github
                   :repo "polymode/poly-org"))

(use-package quarto-mode
  :straight t)

;; Python

;; (use-package elpy
;;   :straight t
;;   :init
;;   (elpy-enable)
;;   )

;;(use-package python-mode
;;  :straight t
;;  :hook (python-mode . lsp)
;;  :config
;;  (setq py-keep-windows-configuration t)
;;  (general-def 'python-mode-map
;;    "C-c C-c" 'py-execute-region
;;    "C-c C-l" 'py-execute-line
;;    "C-c C-b" 'py-execute-buffer)
;;  )

(use-package python
  :straight t
  :hook (python-mode . eglot-ensure)
  :config
  (general-def
    'python-mode-map
    "C-c C-c"
    'python-shell-send-region
    "C-c C-b"
    'python-shell-send-buffer))

(use-package pyvenv
  :straight t
  :config
  (general-def 'python-mode-map "C-c C-a" 'pyvenv-workon)
  (pyvenv-mode 1))

;; Notebooks

(use-package ein
  :straight t)

(use-package treesit-auto
  :straight t
  :custom
  (treesit-auto-install 'prompt)
  (treesit-auto-langs '(typescript tsx javascript go gomod))
  :config
  (treesit-auto-add-to-auto-mode-alist treesit-auto-langs)
  (global-treesit-auto-mode))

(use-package go-mode
  :straight t
  :hook (((go-mode go-ts-mode) . eglot-ensure)
         ((go-mode go-ts-mode) . apheleia-mode)))

(use-package typescript-ts-mode
  :hook (((typescript-ts-mode tsx-ts-mode js-ts-mode) . eglot-ensure)
         ((typescript-ts-mode tsx-ts-mode js-ts-mode) . apheleia-mode)))

;; Rust
(use-package rustic
  :straight t
  :init
  (setq rustic-lsp-client 'eglot)
  :config
  (setq rustic-format-trigger nil)
  (add-hook 'eglot-managed-mode-hook
            (lambda ()
              (when (derived-mode-p 'rustic-mode)
                (if (eglot-managed-p)
                    (add-hook 'before-save-hook #'eglot-format-buffer nil t)
                  (remove-hook 'before-save-hook #'eglot-format-buffer t)))))
  (add-hook 'rustic-mode-hook
            (lambda ()
              (when buffer-file-name
                (setq-local compilation-ask-about-save nil))))
  (evil-set-initial-state 'rustic-popup-mode 'emacs)
  (general-def
    'rustic-mode-map
    "C-c C-c s"
    'eglot-events-buffer
    "C-c C-c C-S-r"
    'rustic-cargo-comint-run
    "C-c C-c C-S-d"
    'coba-rustic-cargo-doc-std
    "C-c C-c C-S-b"
    'rustic-cargo-build-doc)
  (general-def
    'rustic-mode-map "C-ñ"
    '(lambda ()
       (interactive)
       (insert "-> ")))
  (defun coba-rustic-cargo-doc-std ()
    "Open the documentation for the standard library in a browser."
    (interactive)
    (shell-command "rustup docs --std"))
  (defun coba-cargo-new (args)
    "Call cargo new with args"
    (interactive "scargo new: ")
    (message (format "cargo new %s" args))
    (shell-command (format "cargo new %s" args)))
  (add-hook
   'rustic-mode-hook
   (lambda ()
     (push '(?< . ("< " . " >")) evil-surround-pairs-alist))))

;; Yaml
(use-package yaml-mode
  :straight t
  :config
  (add-to-list 'auto-mode-alist '("\\.yml\\'" . yaml-mode)))

(use-package kdl-mode
  :straight t)

;; Make
(add-hook
 'makefile-mode-hook
 (lambda ()
   (add-hook
    'before-save-hook (lambda ()
                        (tabify (point-min)
                                (point-max)))
    nil 'make-it-local)))

(coba-leader-def
  "CC" 'project-compile
  "Cc" 'compile)

(setq compilation-scroll-output 'first-error)

(defun coba-colorize-compilation-buffer ()
  "From https://stackoverflow.com/questions/13397737/ansi-coloring-in-compilation-mode ."
  (when (eq major-mode 'compilation-mode)
    (ansi-color-apply-on-region
     compilation-filter-start (point-max))))

(add-hook 'compilation-filter-hook 'coba-colorize-compilation-buffer)

(use-package docker
  :straight t
  :general (coba-leader-def "D" 'docker)
  :config (setq docker-run-as-root t))

(use-package dockerfile-mode
  :straight t)

(use-package powerthesaurus
  :straight t
  :general
  (coba-leader-def "it" 'powerthesaurus-lookup-synonyms-dwim))

(use-package image
  :config
  (general-def
    'image-mode-map
    :states '(normal) "J" 'image-next-file "K" 'image-previous-file))

(use-package nix-mode
  :straight t)

(use-package envrc
  :straight t
  :config (envrc-global-mode))

(use-package terraform-mode
  :straight t
  :config
  (setq terraform-format-on-save t)
  (general-def
    :keymaps 'terraform-mode-map
    :states '(motion normal)
    "gD" 'terraform-open-doc
    "<tab>" 'terraform-toggle-or-indent)
  (add-hook 'terraform-mode-hook #'outline-minor-mode))

(use-package dbt-mode
  :straight (:type git
                   :host github
                   :repo "CyberShadow/dbt-mode"))

(use-package csv-mode
  :straight t)

(use-package calfw
  :straight (:type git
                   :host github
                   :repo "kiwanami/emacs-calfw")
  :config
  (coba-leader-def "am" 'calfw-org-open-calendar)
  (setopt calfw-display-calendar-holidays nil)
  (general-def calfw-calendar-mode-map
    :keymaps 'calfw-calendar-mode-map
    :states '(normal motion)
    "q" 'calfw-org-clean-exit
    "]]" 'calfw-navi-next-view
    "[[" 'calfw-navi-prev-view
    "." 'calfw-navi-goto-today-command
    ;; "gd" 'calfw-org-goto-date
    "RET" 'coba-calfw-org-open-agenda-week)
  (defun coba-calfw-set-faces ()
    "Set calfw faces using standard Emacs faces for theme compatibility."
    (set-face-attribute 'calfw-title-face nil
                        :inherit 'font-lock-type-face
                        :height 1.5
                        :weight 'bold)
    (set-face-attribute 'calfw-header-face nil
                        :inherit 'font-lock-type-face
                        :foreground 'unspecified
                        :weight 'bold)
    (set-face-attribute 'calfw-sunday-face nil
                        :inherit 'calfw-day-title-face
                        :foreground 'unspecified)
    (set-face-attribute 'calfw-saturday-face nil
                        :inherit 'calfw-day-title-face
                        :foreground 'unspecified)
    (set-face-attribute 'calfw-holiday-face nil
                        :inherit 'font-lock-warning-face)
    (set-face-attribute 'calfw-grid-face nil
                        :inherit 'shadow)
    (set-face-attribute 'calfw-default-content-face nil
                        :inherit 'font-lock-string-face)
    (set-face-attribute 'calfw-periods-face nil
                        :inherit 'font-lock-keyword-face
                        :slant 'italic)
    (set-face-attribute 'calfw-day-title-face nil
                        :inherit 'default)
    (set-face-attribute 'calfw-default-day-face nil
                        :inherit 'calfw-day-title-face)
    (set-face-attribute 'calfw-annotation-face nil
                        :inherit 'calfw-day-title-face)
    (set-face-attribute 'calfw-disable-face nil
                        :inherit 'shadow)
    (set-face-attribute 'calfw-today-title-face nil
                        :inherit 'calfw-day-title-face
                        :background 'unspecified
                        :foreground (doom-color 'yellow)
                        :weight 'bold)
    (set-face-attribute 'calfw-today-face nil
                        :inherit 'calfw-sanitized-face
                        :background 'unspecified
                        :foreground 'unspecified
                        :weight 'bold)
    (set-face-attribute 'calfw-toolbar-face nil
                        :inherit 'calfw-day-title-face
                        :background 'unspecified
                        :foreground 'unspecified)
    (set-face-attribute 'calfw-toolbar-button-off-face nil
                        :inherit 'calfw-toolbar-face
                        :background 'unspecified
                        :foreground 'unspecified)
    (set-face-attribute 'calfw-toolbar-button-on-face nil
                        :inherit 'calfw-toolbar-face
                        :background 'unspecified
                        :foreground 'unspecified))
  (with-eval-after-load 'calfw
    (coba-calfw-set-faces))
  (add-hook 'after-load-theme-hook #'coba-calfw-set-faces))

(use-package calfw-org
  :straight (:type git
                   :host github
                   :repo "kiwanami/emacs-calfw")
  :config
  (defun coba-calfw-org-open-agenda-week ()
    "Rewritten from calfw-org's `calfw-org-open-agenda-day'"
    (interactive)
    (let ((date (calfw-cursor-to-nearest-date)))
      (when date
        (org-agenda-list nil (calendar-absolute-from-gregorian date) 7)))))

(use-package gt
  :straight t
  :config
  (setq gt-langs '(nl en))
  (setq gt-default-translator (gt-translator :engines (gt-google-engine) :render (gt-buffer-render))))

(use-package lilypond-mode
  ;; arch package installs it
  :mode ("\\.ly\\'" "\\.ily\\'"))

(use-package mixed-pitch
  :straight t
  :after agent-shell
  :custom
  (mixed-pitch-variable-pitch-cursor nil)
  (mixed-pitch-set-height t)
  :config
  (let ((serif-faces
         '(agent-shell-input
           agent-shell-markdown-bold
           agent-shell-markdown-italic
           agent-shell-markdown-strikethrough
           agent-shell-markdown-link
           agent-shell-markdown-blockquote
           agent-shell-markdown-header-1
           agent-shell-markdown-header-2
           agent-shell-markdown-header-3
           agent-shell-markdown-header-4
           agent-shell-markdown-header-5
           agent-shell-markdown-header-6
           agent-shell-markdown-list-done
           agent-shell-thought-body)))
    (dolist (face (append
                   '(comint-highlight-prompt)
                   (seq-filter
                    (lambda (face)
                      (let ((name (symbol-name face)))
                        (or (string-prefix-p "font-lock-" name)
                            (and (string-prefix-p "agent-shell-" name)
                                 (not (memq face serif-faces))))))
                    (face-list))))
      (add-to-list 'mixed-pitch-fixed-pitch-faces face)))
  :hook (agent-shell-mode . mixed-pitch-mode))

(use-package agent-shell
  :straight t
  :preface
  (defun coba-agent-shell-return-dwim ()
    "activate the button at point, otherwise newline."
    (interactive)
    (let* ((keymap-at-point (get-char-property (point) 'keymap))
           (command-return (and (keymapp keymap-at-point)
                                (lookup-key keymap-at-point
                                            (kbd "RET")))))
      (if (commandp command-return)
          (call-interactively command-return)
        (newline))))
  (defun coba-agent-shell-rename-buffer-advice (original &rest arguments)
    "Persist agent-shell buffer renames as agent-recall labels.
ORIGINAL and ARGUMENTS are the advised `shell-maker-rename-buffer' call."
    (if (not (derived-mode-p 'agent-shell-mode))
        (apply original arguments)
      (let ((session-id
             (map-nested-elt agent-shell--state '(:session :id)))
            (shell-buffer (current-buffer))
            (viewport-buffer
             (when (fboundp 'agent-shell-viewport--buffer)
               (agent-shell-viewport--buffer
                :shell-buffer (current-buffer)
                :existing-only t))))
        (unless session-id
          (user-error "Agent session is still initializing"))
        (apply original arguments)
        (when (buffer-live-p viewport-buffer)
          (with-current-buffer viewport-buffer
            (rename-buffer
             (concat (buffer-name shell-buffer)
                     agent-shell-viewport--suffix)
             t)))
        (agent-recall-metadata-put session-id 'label
                                   (buffer-name shell-buffer)))))
  (defun coba-agent-shell-restore-label (metadata shell-buffer)
    "Restore the session label in METADATA onto SHELL-BUFFER."
    (when-let ((label (alist-get 'label metadata)))
      (with-current-buffer shell-buffer
        (shell-maker-set-buffer-name shell-buffer label))))
  (defun coba-agent-shell-copy-as-markdown-advice (original start end &optional delete)
    "Make copies from agent-shell buffers yield the original markdown.
ORIGINAL is `agent-shell--filter-buffer-substring', which backs every
copy command there (`kill-ring-save', evil yanks, ...).  Deletions
keep the plain text so editing the prompt behaves as usual."
    (if delete
        (funcall original start end delete)
      (substring-no-properties
       (agent-shell--buffer-markdown-substring (min start end)
                                               (max start end)))))
  (defun coba-agent-shell-change-directory ()
    "Change the shell directory, keeping OpenCode sessions in sync."
    (interactive)
    (let* ((session-id (or (agent-shell-session-id)
                           (user-error "Agent session is still initializing")))
           (target-directory (project-prompt-project-dir))
           (agent-config (agent-shell-get-config (current-buffer))))
      (when (eq (map-elt agent-config :identifier) 'opencode)
        (let ((opencode-directory
               (directory-file-name (expand-file-name target-directory)))
              (opencode-executable (car agent-shell-opencode-acp-command)))
          (with-temp-buffer
            (unless (eq (call-process opencode-executable nil t nil
                                      "api" "post"
                                      (format "/api/session/%s/move" session-id)
                                      "--data"
                                      (json-serialize
                                       `((directory . ,opencode-directory))))
                        0)
              (error "Couldn't move OpenCode session %s to %s: %s"
                     session-id opencode-directory
                     (string-trim (buffer-string)))))))
      (cd target-directory)
      (agent-recall-metadata-put session-id 'emacs-directory default-directory)
      (agent-shell--schedule-save-sessions)
      (pwd)))
  :init
  (when-let* ((codex (executable-find "codex")))
    (setenv "CODEX_PATH" codex))
  (when-let* ((claude (executable-find "claude")))
    (setenv "CLAUDE_CODE_EXECUTABLE" claude))
  (setq agent-shell-markdown-table-zebra-stripe nil)
  :custom
  (agent-shell-activity-group-expand-by-default nil)
  (agent-shell-agent-configs
   (list #'agent-shell-anthropic-make-claude-code-config
         #'agent-shell-openai-make-codex-config
         #'agent-shell-opencode-make-agent-config))
  ;; don't prefill new shells with any file/buffer context
  (agent-shell-context-sources nil)
  (agent-shell-show-usage-at-turn-end nil)
  (agent-shell-show-cost-indicator t)
  (agent-shell-header-style 'text)
  (agent-shell-chat-mode-enabled nil)
  (agent-shell-busy-submit-default-function
   #'agent-shell-busy-submit-queue)
  (agent-shell-busy-submit-override-function
   #'agent-shell-busy-submit-steer)
  (agent-shell-session-restore-verbosity 'full) ; replay history on resume
  (agent-shell-transcript-file-path-function
   (lambda ()
     (let* ((project-name
             (file-name-nondirectory
              (directory-file-name (agent-shell-cwd))))
            (transcript-dir
             (expand-file-name
              (format "%s/.agent-shell/transcripts" project-name)
              "~/.emacs.d/agent-shell/")))
       (make-directory transcript-dir t)
       (expand-file-name
        (format-time-string "%F-%H-%M-%S-%6N.md")
        transcript-dir))))
  (agent-shell-anthropic-default-model-id "claude-opus-5-6")
  (agent-shell-openai-default-model-id "gpt-6.3-astra")
  (agent-shell-opencode-default-config-options
   '(("model" . "opencode-go/deepseek-v4.1-flash")
     ("effort" . "default")
     ("mode" . "build")))
  :config
  (advice-add 'shell-maker-rename-buffer :around
              #'coba-agent-shell-rename-buffer-advice)
  (advice-add 'agent-shell--filter-buffer-substring :around
              #'coba-agent-shell-copy-as-markdown-advice)
  ;; hide marginalia's modified/read-only flags for agent-shell buffers
  (advice-add 'marginalia--buffer-status :around
              (lambda (orig buffer)
                (let ((status (funcall orig buffer)))
                  (if (with-current-buffer buffer
                        (derived-mode-p 'agent-shell-mode))
                      (concat "   " (substring status 3))
                    status))))
  ;; consult source for agent-shell-switch-buffer
  (defvar coba-consult-source-agent-shell-buffer
    `(:name "Agent Shell"
            :narrow ?a
            :category buffer
            :face consult-buffer
            :history buffer-name-history
            :state ,#'consult--buffer-state
            :items
            ,(lambda ()
               (consult--buffer-query
                :sort 'visibility
                :as (lambda (buf)
                      (propertize (buffer-name buf) 'face
                                  (pcase (agent-shell-status :shell-buffer buf)
                                    ('blocked 'error)
                                    ('busy 'font-lock-comment-face))))
                :predicate (lambda (buf)
                             (with-current-buffer buf
                               (derived-mode-p 'agent-shell-mode))))))
    "Consult source for active agent-shell buffers.")
  (add-to-list 'consult-buffer-sources
               'coba-consult-source-agent-shell-buffer 'append)
  (defun coba-agent-shell-buffers ()
    "List active agent-shell buffers and switch to one (embark-able)."
    (interactive)
    (consult-buffer (list coba-consult-source-agent-shell-buffer)))
  (transient-define-prefix coba-agent-shell-menu ()
    [["Current buffer"
      ("s" "Claude" agent-shell-anthropic-start-claude-code)
      ("S" "Codex" agent-shell-openai-start-codex)
      ("u" "OpenCode" agent-shell-opencode-start-agent)]
     ["Other directories"
      ("t" "Opencode in /tmp"
       (lambda ()
         (interactive)
         (agent-shell-new-temp-shell
          :config (agent-shell-opencode-make-agent-config))))
      ("T" "Codex in /tmp"
       (lambda ()
         (interactive)
         (agent-shell-new-temp-shell
          :config (agent-shell-openai-make-codex-config))))
      ("C-t" "Claude in /tmp"
       (lambda ()
         (interactive)
         (agent-shell-new-temp-shell
          :config (agent-shell-anthropic-make-claude-code-config))))
      ("d" "Claude in Downloads"
       (lambda ()
         (interactive)
         (agent-shell-new-downloads-shell
          :config (agent-shell-anthropic-make-claude-code-config))))
      ("D" "Codex in Downloads"
       (lambda ()
         (interactive)
         (agent-shell-new-downloads-shell
          :config (agent-shell-openai-make-codex-config))))]
     ["Sessions"
      ("SPC" "Active" coba-agent-shell-buffers)
      ("a" "All"
       (lambda ()
         (interactive)
         (coba-agent-recall--resume)))
      ("c" "Change directory" coba-agent-shell-change-directory
       :if-derived agent-shell-mode)]
     ["Interact"
      ("p" "Send region" agent-shell-send-region-to)]])
  (coba-leader-def
    "u" #'coba-agent-shell-menu
    "U" #'coba-agent-shell-buffers)
  (general-def 'agent-shell-ui-mode-map
    "<tab>" 'agent-shell-ui-toggle-fragment)
  (general-def
    :states '(motion normal visual insert)
    :keymaps 'agent-shell-mode-map
    "<return>" 'coba-agent-shell-return-dwim
    "C-<return>" 'agent-shell-submit-override
    "C-S-<return>" 'agent-shell-submit))

(use-package agent-recall
  :straight (agent-recall
             :type git
             :host github
             :repo "mrx-xo/agent-recall"
             :remote "origin"
             :branch "main")
  :after agent-shell
  :commands agent-recall-metadata-put
  :preface
  (defun coba-agent-recall--recorded-workdir (file)
    "Return the working directory recorded in transcript FILE.
Unlike `agent-recall--read-working-directory', the path need not exist."
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file nil 0 1000)
        (goto-char (point-min))
        (when
            (re-search-forward
             (concat "^\\(?:"
                     "\\*\\*Working Directory:\\*\\*[ \t]+\\(.+\\)"
                     "\\|#\\+PROPERTY:[ \t]+Working_Directory[ \t]+\\(.+\\)"
                     "\\|working_directory:[ \t]*\\(.+\\)"
                     "\\)[ \t]*$")
             nil t)
          (string-trim
           (string-trim (or (match-string 1)
                            (match-string 2)
                            (match-string 3)))
           "[\"']" "[\"']")))))
  (defun coba-agent-recall--recreate-tmp-workdir-advice (original file)
    "Recreate a missing temporary working directory before resuming FILE."
    (or (funcall original file)
        (when-let* ((dir (coba-agent-recall--recorded-workdir file))
                    (dir (directory-file-name (expand-file-name dir)))
                    ((or (string-prefix-p "/tmp/" dir)
                         (and (string-prefix-p "temp-" (file-name-nondirectory dir))
                              (not (file-remote-p dir))
                              (file-equal-p (file-name-directory dir)
                                            temporary-file-directory)))))
          (make-directory dir t)
          (message "Recreated missing working directory %s" dir)
          dir)))
  (defun coba-agent-recall--resume (&optional project)
    "Browse recent sessions and resume one, optionally limited to PROJECT."
    (require 'agent-recall)
    (agent-recall--setup-embark)
    (let ((transcripts
           (if project
               (agent-recall--list-transcripts-for-project project)
             (agent-recall--list-transcripts))))
      (unless transcripts
        (if project
            (user-error "No transcripts indexed for project %s"
                        project)
          (user-error
           "No transcripts indexed.  Run M-x agent-recall-reindex")))
      (let* ((candidates (agent-recall--browse-candidates transcripts))
             (selection
              (agent-recall--browse-default
               candidates
               (agent-recall--browse-annotation-function candidates))))
        (when selection
          (agent-recall-embark-resume selection)))))
  :hook
  (agent-shell-mode . agent-recall-track-sessions)
  :custom
  (agent-recall-search-paths '("~/.emacs.d/agent-shell"))
  (agent-recall-search-function 'consult-ripgrep)
  (agent-recall-browse-sort 'modified-desc)
  (agent-recall-browse-preview nil)
  (agent-recall-show-provider-icons t)
  :config
  (advice-add 'agent-recall--read-working-directory :around
              #'coba-agent-recall--recreate-tmp-workdir-advice)
  (add-hook 'agent-recall-restore-functions
            #'coba-agent-shell-restore-label)
  (add-hook 'agent-recall-restore-functions
            (lambda (metadata shell-buffer)
              (when-let* ((dir (alist-get 'emacs-directory metadata))
                          ((file-accessible-directory-p dir)))
                (with-current-buffer shell-buffer
                  (cd dir))))))

(when (not (eq system-type 'darwin))
  (load "~/.emacs.d/lisp/big_init.el"))

;; meant to be installation-specific
(load "~/.emacs.d/custom.el" t)
