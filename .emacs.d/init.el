;;; init.el --- Tangled from Emacs.org -*- lexical-binding: t -*-

;; Automatically tangle our Emacs.org config file when we save it
(defun efs/org-babel-tangle-config ()
  (when (string-equal (buffer-file-name)
                      (expand-file-name "~/.dotfiles/.emacs.d/Emacs.org"))
    ;; Dynamic scoping to the rescue: without the defvar, lexical-binding
    ;; would make this `let' a local that org never sees.
    (defvar org-confirm-babel-evaluate)
    (let ((org-confirm-babel-evaluate nil))
      (org-babel-tangle))))

(add-hook 'org-mode-hook (lambda () (add-hook 'after-save-hook #'efs/org-babel-tangle-config)))

;; Must precede the first use-package: async native compilation of
;; packages starts as soon as they load, and warnings emitted before
;; this is set still pop up.
(setq native-comp-async-report-warnings-errors 'silent)
(setq native-comp-async-query-on-exit nil)

(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (bootstrap-version 6))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))
(setq straight-use-package-by-default t) ;; Automatically use `straight.el` with `use-package`


(use-package no-littering)

;; Functions for upgrading packages
(defun efs/upgrade-all-packages ()
  "Upgrade all straight.el packages."
  (interactive)
  (message "Upgrading all packages...")
  (straight-pull-all)
  (straight-rebuild-all)
  (message "All packages upgraded!"))

(defun efs/upgrade-package (package)
  "Upgrade a specific PACKAGE."
  (interactive
   (list (completing-read "Upgrade package: "
                         (hash-table-keys straight--recipe-cache)
                         nil t)))
  (message "Upgrading %s..." package)
  (straight-pull-package package)
  (straight-rebuild-package package)
  (message "Package %s upgraded!" package))

;; Add these to global key bindings
(global-set-key (kbd "C-c u a") 'efs/upgrade-all-packages)
(global-set-key (kbd "C-c u p") 'efs/upgrade-package)

;; You will most likely need to adjust this font size for your system!
;; If fonts are missing on Linux (Ubuntu doesn't package the Nerd Font variant):
;;   sudo apt install fonts-cantarell
;;   mkdir -p ~/.local/share/fonts/FiraCode && cd ~/.local/share/fonts/FiraCode
;;   curl -fLO https://github.com/ryanoasis/nerd-fonts/releases/latest/download/FiraCode.tar.xz
;;   tar xf FiraCode.tar.xz && rm FiraCode.tar.xz && fc-cache -f
(defvar efs/default-font-size 100)
(defvar efs/default-variable-font-size 100)
(defvar efs/default-font-family "FiraCode Nerd Font Mono")
(defvar efs/fixed-font-family "FiraCode Nerd Font Mono")
(defvar efs/variable-font-family "Cantarell")
(defvar efs/default-fill-column 96)

;; Make frame transparency overridable
(defvar efs/frame-transparency '(90 . 90))

;; Set UTF-8 encoding everywhere for proper unicode support
(prefer-coding-system 'utf-8)
(set-default-coding-systems 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)
(setq default-buffer-file-coding-system 'utf-8)

;; MacOS key bindings
(when (eq system-type 'darwin) ;; mac specific settings
  (message "adding %s inits" (system-name))

  ;; osx may require the following...
  ;;
  ;; brew install svn
  ;; brew tap homebrew/cask-fonts
  ;; brew install --cask font-fira-code font-fira-mono
  ;; brew install --cask font-fira-code-nerd-font
  ;; brew install --cask font-cantarell
  ;; brew install coreutils

  ;; these mac-* settings assumes System->Keyboard->Modifier Keys...
  ;; Caps Lock Key: Control
  ;; Control Key  : Option
  ;; Option Key   : Command
  ;; Command Key  : Command
  (setq mac-control-modifier 'super)
  (setq mac-command-modifier 'control)
  (setq mac-option-modifier 'meta)
  (setq insert-directory-program "gls" dired-use-ls-dired t)

  ;; nice up the osx screen on 3440x1440 display
  (setq efs/default-font-size 160)
  (setq efs/default-variable-font-size 160))

;; The default is 800 kilobytes.  Measured in bytes.
(setq gc-cons-threshold (* 500 1000 1000))
(setq read-process-output-max (* 2 1024 1024))

(defun efs/display-startup-time ()
  (message "Emacs loaded in %s with %d garbage collections."
           (format "%.2f seconds"
                   (float-time
                    (time-subtract after-init-time before-init-time)))
           gcs-done))

(add-hook 'emacs-startup-hook #'efs/display-startup-time)

;; top level look/feel
(setq inhibit-startup-message t)

(if window-system
    (progn
      (set-fringe-mode 10)        ; Give some breathing room
      (scroll-bar-mode -1)))        ; Disable visible scrollbar

(tool-bar-mode -1)          ; Disable the toolbar
(tooltip-mode -1)           ; Disable tooltips
(display-time-mode 1)       ; Anyone know what time it is?
(menu-bar-mode -1)            ; Disable the menu bar

;; Set up the visible bell
(setq visible-bell t)

;; Intelligent frame setup based on display configuration
(defvar my/setup-frames-done nil
  "Non-nil if `my/setup-frames' has already run.")

(defun my/setup-frames ()
  "Setup frames intelligently based on display configuration.
For 2+ monitors: create one frame per monitor — maximize on the smaller
display, and size the frame on the larger display to match the smaller
display's dimensions.
For 1 wide display (>1920px): create two side-by-side frames.
For 1 standard display (<=1920px): maximize single frame."
  (when (and (display-graphic-p) (not my/setup-frames-done))
    (setq my/setup-frames-done t)
    (let* ((monitors (display-monitor-attributes-list))
           (num-monitors (length monitors)))
      (cond
       ;; Multi-monitor: one frame per monitor, sized to the smaller display
       ((>= num-monitors 2)
        (let* ((sorted (sort (copy-sequence monitors)
                             (lambda (a b)
                               (< (nth 3 (assoc 'geometry a))
                                  (nth 3 (assoc 'geometry b))))))
               (smaller (car sorted))
               (larger (cadr sorted))
               (sm-geom (assoc 'geometry smaller))
               (sm-work (or (assoc 'workarea smaller) sm-geom))
               (sm-x (nth 1 sm-work))
               (sm-y (nth 2 sm-work))
               (sm-w (nth 3 sm-work))
               (sm-h (nth 4 sm-work))
               (lg-geom (assoc 'geometry larger))
               (lg-work (or (assoc 'workarea larger) lg-geom))
               (lg-x (nth 1 lg-work))
               (lg-y (nth 2 lg-work))
               (lg-w (nth 3 lg-work))
               (lg-h (nth 4 lg-work))
               (small-frame (selected-frame))
               (large-frame (make-frame)))
          ;; Frame on the smaller display — maximize it
          (set-frame-position small-frame sm-x sm-y)
          (set-frame-parameter small-frame 'fullscreen 'maximized)
          ;; Frame on the larger display — match the smaller display's size,
          ;; but constrained to this display's workarea.  Subtract frame
          ;; chrome (fringes, borders) so the outer edge stays in bounds.
          (set-frame-parameter large-frame 'fullscreen nil)
          (set-frame-position large-frame lg-x lg-y)
          (let* ((target-w (min sm-w lg-w))
                 (target-h (min sm-h lg-h))
                 (chrome-w (- (frame-outer-width large-frame)
                              (frame-text-width large-frame)))
                 (chrome-h (- (frame-outer-height large-frame)
                              (frame-text-height large-frame))))
            (set-frame-size large-frame
                            (- target-w chrome-w)
                            (- target-h chrome-h) t))))

       ;; Single wide display: two side-by-side frames
       ((> (nth 3 (assoc 'geometry (car monitors))) 1920)
        (let* ((work (or (assoc 'workarea (car monitors))
                         (assoc 'geometry (car monitors))))
               (monitor-x (nth 1 work))
               (monitor-y (nth 2 work))
               (monitor-width (nth 3 work))
               (monitor-height (nth 4 work))
               (left-frame (selected-frame))
               (right-frame (make-frame))
               (chrome-w (- (frame-outer-width left-frame)
                            (frame-text-width left-frame)))
               (chrome-h (- (frame-outer-height left-frame)
                            (frame-text-height left-frame)))
               (frame-width (- (/ monitor-width 2) chrome-w))
               (frame-height (- monitor-height chrome-h)))
          (set-frame-parameter left-frame 'fullscreen nil)
          (set-frame-position left-frame monitor-x monitor-y)
          (set-frame-size left-frame frame-width frame-height t)
          (set-frame-position right-frame (+ monitor-x (/ monitor-width 2)) monitor-y)
          (set-frame-size right-frame frame-width frame-height t)))

       ;; Single standard display: maximize
       (t (set-frame-parameter nil 'fullscreen 'maximized))))))

;; Apply frame setup after initialization
(add-hook 'after-init-hook #'my/setup-frames)

;; line and column numbers
(column-number-mode)
(global-display-line-numbers-mode t)
;; Disable line numbers for some modes.
;; Must run on `after-change-major-mode-hook' (not the mode's own hook),
;; because `global-display-line-numbers-mode' enables line numbers via
;; `after-change-major-mode-hook', which runs AFTER the mode hook —
;; so a mode-hook-based disable is a no-op and line numbers end up on.
;; Using DEPTH 90 ensures we run after the globalized enable.
(defun my/disable-line-numbers-in-some-modes ()
  "Disable `display-line-numbers-mode' in modes where line numbers are noise."
  (when (derived-mode-p 'org-mode
                        'term-mode
                        'vterm-mode
                        'eat-mode
                        'shell-mode
                        'treemacs-mode
                        'eshell-mode
                        'dired-mode
                        'pdf-view-mode
                        'org-agenda-mode)
    (display-line-numbers-mode -1)))
(add-hook 'after-change-major-mode-hook
          #'my/disable-line-numbers-in-some-modes 90)

(defun efs/set-face-font (face family height &rest attrs)
  "Set FACE to FAMILY at HEIGHT plus ATTRS; on a missing font, warn and keep going."
  (condition-case err
      (apply #'set-face-attribute face nil :font family :height height attrs)
    (error
     (display-warning 'efs-fonts
                      (format "Font %S unavailable for `%s' (%s); using fallback"
                              family face (error-message-string err)))
     (apply #'set-face-attribute face nil :height height attrs))))

;; default face
(efs/set-face-font 'default efs/default-font-family efs/default-font-size)
;; Set the fixed pitch face
(efs/set-face-font 'fixed-pitch efs/fixed-font-family efs/default-font-size)
;; Set the variable pitch face
(efs/set-face-font 'variable-pitch efs/variable-font-family
                   efs/default-variable-font-size :weight 'regular)

(setq global-auto-revert-non-file-buffers t  ; Dired, buffer-menu, ...
      auto-revert-verbose nil                ; no message per real change
      dired-auto-revert-buffer t)            ; refresh on revisiting a directory
(global-auto-revert-mode 1)

(save-place-mode 1)

;;(load-theme 'tango-dark)
;; have tried: doom-palenight doom-material-dark doom-solarized-light doom-solarized-light doom-zenburn doom-monokai-machine doom-oceanic-next
(use-package doom-themes
  :init (load-theme 'doom-solarized-light t)
  :config
  (custom-set-faces
   '(region ((t (:background "#cfcbc6"))))))

;; Replace the all-the-icons package with nerd-icons
;; all-the-icons is broken in doomemacs, see
;; https://github.com/doomemacs/doomemacs/issues/7379
;;
;; You may need to
;; M-x nerd-icons-install-fonts
;; and
;; fc-cache -f -v # from shell
(use-package nerd-icons
  :if (display-graphic-p)
  :commands nerd-icons-install-fonts
  :init
  (unless (find-font (font-spec :name "Symbols Nerd Font Mono"))
    (nerd-icons-install-fonts t)))

(use-package doom-modeline
  :init (doom-modeline-mode 1)
  :custom
  ((doom-modeline-height 15)
   (doom-modeline-icon t)
   (doom-modeline-major-mode-icon t)
   (doom-modeline-major-mode-color-icon t)))

(use-package rainbow-delimiters
  :defer t
  :hook (prog-mode . rainbow-delimiters-mode))

;; Make ESC quit prompts
(global-set-key (kbd "<escape>") 'keyboard-escape-quit)

;; from https://www.fettesps.com/emacs-disable-suspend-button/
;; Unbind Pesky Sleep Button
(global-unset-key [(control z)])
(global-unset-key [(control x)(control z)])

;; Windows Style Undo
(global-set-key [(control z)] 'undo)

;; Comment toggle
(global-set-key (kbd "C-c C-/") 'comment-or-uncomment-region)

;; Confirm before exiting Emacs (C-x C-c fat-finger protection)
(setq confirm-kill-emacs 'y-or-n-p)

(defcustom rod/screenshot-directory
  (cond
   ((eq system-type 'darwin) "~/Pictures/Screenshots")
   ((eq system-type 'gnu/linux) "~/Pictures/Screenshots")
   ((eq system-type 'windows-nt) "~/Pictures/Screenshots")
   (t "~/Pictures/Screenshots"))
  "Directory where screenshots are saved."
  :type 'directory
  :group 'convenience)

(defun rod/yank-latest-screenshot ()
  "Copy the full path of the most recent PNG in `rod/screenshot-directory' to the kill ring."
  (interactive)
  (let* ((dir (expand-file-name rod/screenshot-directory))
         (files (directory-files dir t "\\.png\\'" nil))
         (sorted (sort files (lambda (a b)
                               (time-less-p (file-attribute-modification-time (file-attributes b))
                                            (file-attribute-modification-time (file-attributes a))))))
         (latest (car sorted)))
    (if latest
        (progn
          (kill-new latest)
          (message "Copied: %s" latest))
      (message "No PNG files found in %s" dir))))

(global-set-key (kbd "C-c y s") 'rod/yank-latest-screenshot)

(defun rod/yank-latest-download ()
  "Copy the full path of the most recent non-directory file in ~/Downloads to the kill ring."
  (interactive)
  (let* ((dir (expand-file-name "~/Downloads"))
         (files (cl-remove-if
                 #'file-directory-p
                 (directory-files dir t "\\`[^.]" nil)))
         (sorted (sort files (lambda (a b)
                               (time-less-p (file-attribute-modification-time (file-attributes b))
                                            (file-attribute-modification-time (file-attributes a))))))
         (latest (car sorted)))
    (if latest
        (progn
          (kill-new latest)
          (message "Copied: %s" latest))
      (message "No files found in %s" dir))))

(global-set-key (kbd "C-c y d") 'rod/yank-latest-download)

(use-package general)

(use-package which-key
  :straight (:type built-in)  ;; built in since Emacs 30
  :defer t
  :init
  (which-key-mode)
  :config
  (setq which-key-idle-delay 1))

(use-package ivy
  :diminish
  :bind (("C-s" . swiper)
         ("C-c i" . imenu)
         :map ivy-minibuffer-map
         ("TAB" . ivy-alt-done)
         ("C-l" . ivy-partial)
         :map ivy-switch-buffer-map
         ("C-l" . ivy-partial)
         ("C-d" . ivy-switch-buffer-kill)
         :map ivy-reverse-i-search-map
         ("C-d" . ivy-reverse-i-search-kill))
  :config
  (ivy-mode 1))

(global-set-key (kbd "C-M-j") 'counsel-switch-buffer)
(define-key emacs-lisp-mode-map (kbd "C-x M-t") 'counsel-load-theme)

(use-package counsel
  :bind (("C-M-j" . 'counsel-switch-buffer)
         :map minibuffer-local-map
         ("C-r" . 'counsel-minibuffer-history))
  :custom
  (counsel-linux-app-format-function #'counsel-linux-app-format-function-name-only)
  ;; Configure ripgrep path - works on both macOS and Linux
  (counsel-rg-base-command
   `(,(or (executable-find "rg") "rg") "--no-heading" "--line-number" "--color" "never" "%s"))
  :config
  (counsel-mode 1)
  ;; Configure counsel-rg to start searching after 3 characters
  (setq ivy-more-chars-alist '((counsel-rg . 3))))

(use-package ivy-rich
  :after ivy
  :init
  (ivy-rich-mode 1))

(use-package helpful
  :defer t
  :commands (helpful-callable helpful-variable helpful-command helpful-key)
  :custom
  (counsel-describe-function-function #'helpful-callable)
  (counsel-describe-variable-function #'helpful-variable)
  :bind
  ([remap describe-function] . counsel-describe-function)
  ([remap describe-command] . helpful-command)
  ([remap describe-variable] . counsel-describe-variable)
  ([remap describe-key] . helpful-key))

(use-package hydra
  :defer t)

;; Python/Eglot Navigation Hydra
(defhydra hydra-python (:color blue :hint nil)
  "
^Navigation^        ^Code Actions^       ^Diagnostics^
^^^^^^^^------------------------------------------------------
_d_: definition     _r_: rename          _e_: list errors
_D_: declaration    _f_: format buffer   _n_: next error
_R_: references     _F_: format region   _p_: prev error
_i_: implementation _a_: code actions    _q_: quit
_t_: type def       _h_: hover
"
  ("d" xref-find-definitions)
  ("D" eglot-find-declaration)
  ("R" xref-find-references)
  ("i" eglot-find-implementation)
  ("t" eglot-find-typeDefinition)
  ("r" eglot-rename)
  ("f" eglot-format-buffer)
  ("F" eglot-format)
  ("a" eglot-code-actions)
  ("h" eldoc-doc-buffer)
  ("e" flymake-show-buffer-diagnostics)
  ("n" flymake-goto-next-error)
  ("p" flymake-goto-prev-error)
  ("q" nil))

;; Window Management Hydra
(defhydra hydra-window (:color red :hint nil)
  "
^Move^          ^Split^         ^Resize^          ^Other^
^^^^^^^^--------------------------------------------------------
_h_: left       _v_: vertical   _H_: shrink h     _d_: delete
_j_: down       _x_: horizontal _J_: enlarge v    _D_: delete other
_k_: up         _z_: undo       _K_: shrink v     _b_: balance
_l_: right      _Z_: redo       _L_: enlarge h    _f_: new frame
_o_: other                                        _q_: quit
"
  ("h" windmove-left)
  ("j" windmove-down)
  ("k" windmove-up)
  ("l" windmove-right)
  ("o" other-window)
  ("v" split-window-right)
  ("x" split-window-below)
  ("d" delete-window)
  ("D" delete-other-windows)
  ("b" balance-windows)
  ("f" make-frame-command)
  ("H" shrink-window-horizontally)
  ("J" enlarge-window)
  ("K" shrink-window)
  ("L" enlarge-window-horizontally)
  ("z" winner-undo)
  ("Z" winner-redo)
  ("q" nil))

;; Text Scaling Hydra
(defhydra hydra-zoom (:color red :hint nil)
  "
Zoom: _+_/_=_ in, _-_ out, _0_ reset, _q_ quit
"
  ("+" text-scale-increase)
  ("=" text-scale-increase)
  ("-" text-scale-decrease)
  ("0" (text-scale-set 0))
  ("q" nil))

;; Git Operations Hydra (for Magit)
(defhydra hydra-git (:color blue :hint nil)
  "
^Status^      ^Changes^        ^History^       ^Actions^
^^^^^^^^--------------------------------------------------------
_s_: status   _d_: diff        _l_: log        _c_: commit
_b_: blame    _D_: diff dwim   _L_: log file   _p_: push
_t_: timemachine               _r_: reflog     _P_: pull
_f_: file dispatch             _w_: worktree   _!_: git command
                                               _q_: quit
"
  ("s" magit-status)
  ("b" magit-blame)
  ("d" magit-diff)
  ("D" magit-diff-dwim)
  ("l" magit-log)
  ("L" magit-log-buffer-file)
  ("r" magit-reflog)
  ("t" git-timemachine)
  ("f" magit-file-dispatch)
  ("w" magit-worktree)
  ("c" magit-commit)
  ("p" magit-push)
  ("P" magit-pull)
  ("!" magit-git-command)
  ("q" nil))

;; Multiple Cursors Hydra
(defhydra hydra-multiple-cursors (:color red :hint nil)
  "
^Mark^            ^Edit^           ^Other^
^^^^^^^^-----------------------------------------
_n_: next         _l_: lines       _q_: quit
_p_: previous     _a_: all         _Q_: quit & disable
_N_: skip next    _r_: regexp
_P_: skip prev    _d_: defun
"
  ("n" mc/mark-next-like-this)
  ("p" mc/mark-previous-like-this)
  ("N" mc/skip-to-next-like-this)
  ("P" mc/skip-to-previous-like-this)
  ("l" mc/edit-lines)
  ("a" mc/mark-all-like-this)
  ("r" mc/mark-all-in-region-regexp)
  ("d" mc/mark-all-like-this-in-defun)
  ("q" nil)
  ("Q" mc/keyboard-quit))

;; Global key bindings for hydras
(global-set-key (kbd "C-c h p") 'hydra-python/body)
(global-set-key (kbd "C-c h w") 'hydra-window/body)
(global-set-key (kbd "C-c h z") 'hydra-zoom/body)
(global-set-key (kbd "C-c h g") 'hydra-git/body)
(global-set-key (kbd "C-c h m") 'hydra-multiple-cursors/body)

;; Alternative bindings for quick access
(global-set-key (kbd "C-c w") 'hydra-window/body)
(global-set-key (kbd "C-c z") 'hydra-zoom/body)

(use-package exec-path-from-shell
  :custom
  ;; Non-interactive login shell: skips the interactive rc and cuts
  ;; the startup cost from ~900ms to ~100ms.
  (exec-path-from-shell-arguments '("-l"))
  :init (exec-path-from-shell-initialize))
;; eshell
(defun efs/configure-eshell ()
  ;; Save command history when commands are entered
  (add-hook 'eshell-pre-command-hook 'eshell-save-some-history)

  ;; Truncate buffer for performance
  (add-to-list 'eshell-output-filter-functions 'eshell-truncate-buffer)

  (setq eshell-history-size         100000
        eshell-buffer-maximum-lines 100000
        eshell-hist-ignoredups t
        eshell-scroll-to-bottom-on-input t))

(use-package eshell-git-prompt
  :after eshell)

(use-package eshell
  :hook (eshell-first-time-mode . efs/configure-eshell)
  :bind (("C-r" . 'counsel-esh-history))
  :config

  (with-eval-after-load 'esh-opt
    (setq eshell-destroy-buffer-when-process-dies nil)
    (setq eshell-visual-commands '("htop"
                                   "zsh"
                                   "vim"
                                   "ntl"
                                   "netlify"
                                   "python"
                                   "ipython"
                                   "psql"
                                   "ssh"
                                   "mysql"
                                   "poetry"
                                   "docker"
                                   "ansible-playbook"
                                   "hugo"
                                   "aws"
                                   "copilot")))

  (eshell-git-prompt-use-theme 'powerline))

(use-package dired
  :straight (:type built-in)  ;; Tell straight.el this is a built-in package
  :commands (dired dired-jump)
  :bind (("C-x C-j" . dired-jump))
  :custom
  (dired-listing-switches "-aghoL --group-directories-first"))

(require 'server)

(defun my/start-server-once ()
  "Start the Emacs server unless one is already running.
Skips batch and daemon sessions, and any session where another Emacs
already owns the socket.  Failures are reported rather than signalled, so
they cannot abort the rest of `emacs-startup-hook'."
  (unless (or noninteractive (daemonp) (server-running-p))
    (condition-case err
        (progn
          (server-start)
          (message "Emacs server started: %s" server-name))
      (error
       (message "Emacs server failed to start: %s"
                (error-message-string err))))))

(add-hook 'emacs-startup-hook #'my/start-server-once)

(use-package dirvish
  :straight (dirvish :type git :host github :repo "alexluigit/dirvish")
  :init
  (dirvish-override-dired-mode)
  :custom
  (dirvish-quick-access-entries ; It's a custom option, `setq' won't work
   '(("h" "~/"                          "Home")
     ("d" "~/Downloads/"                "Downloads")
     ("p" "~/Projects/"                 "Projects")
     ("s" "~/Screenshots/"              "Screenshots")))
  :config
  ;; (dirvish-peek-mode) ; Preview files in minibuffer
  ;; (dirvish-side-follow-mode) ; similar to `treemacs-follow-mode'
  (setq dirvish-mode-line-format
        '(:left (sort symlink) :right (omit yank index)))
  (setq dirvish-attributes
        '(nerd-icons file-time file-size collapse subtree-state vc-state))
  (setq delete-by-moving-to-trash nil)
  (setq dirvish-hide-details nil)
  (setq dired-listing-switches
        "-l --almost-all --human-readable --group-directories-first --no-group")
  :bind ; Bind `dirvish|dirvish-side|dirvish-dwim' as you see fit
  (("C-c f" . dirvish-fd)
   :map dirvish-mode-map ; Dirvish inherits `dired-mode-map'
   ("a"   . dirvish-quick-access)
   ("f"   . dirvish-file-info-menu)
   ("y"   . dirvish-yank-menu)
   ("N"   . dirvish-narrow)
   ("h"   . dirvish-history-jump) ; remapped `describe-mode'
   ("s"   . dirvish-quicksort)    ; remapped `dired-sort-toggle-or-edit'
   ("v"   . dirvish-vc-menu)      ; remapped `dired-view-file'
   ("TAB" . dirvish-subtree-toggle)
   ("M-f" . dirvish-history-go-forward)
   ("M-b" . dirvish-history-go-backward)
   ("M-l" . dirvish-ls-switches-menu)
   ("M-m" . dirvish-mark-menu)
   ("M-t" . dirvish-layout-toggle)
   ("M-s" . dirvish-setup-menu)
   ("M-e" . dirvish-emerge-menu)
   ("M-j" . dirvish-fd-jump)))

;; Install and configure eat
(straight-use-package
 '(eat :type git
       :host codeberg
       :repo "akib/emacs-eat"
       :files ("*.el" ("term" "term/*.el") "*.texi"
               "*.ti" ("terminfo/e" "terminfo/e/*")
               ("terminfo/65" "terminfo/65/*")
               ("integration" "integration/*")
               (:exclude ".dir-locals.el" "*-tests.el"))))

;; Basic configuration
(add-hook 'eshell-load-hook #'eat-eshell-mode)
(add-hook 'eshell-load-hook #'eat-eshell-visual-command-mode)

;; Enable directory tracking
(setq eat-enable-directory-tracking t)

;; Terminal settings
(setq eat-default-shell (getenv "SHELL"))
(setq eat-enable-mouse t)
(setq eat-kill-buffer-on-exit t)

;; Keybindings
(global-set-key (kbd "C-c t") #'eat)

;; Project-specific eat launcher
(defun efs/eat-project ()
  "Open eat terminal in the current project root directory."
  (interactive)
  (let ((default-directory (or (project-root (project-current))
                              default-directory)))
    (eat)))

(global-set-key (kbd "C-c T") #'efs/eat-project)

;; Auto-scroll to bottom when switching to eat buffer
(defun my-eat-goto-bottom ()
  "Move point to the end of the buffer in Eat buffers."
  (when (derived-mode-p 'eat-mode)
    (goto-char (point-max))))

;; (add-hook 'window-state-change-hook #'my-eat-goto-bottom)

;; Vterm - Fully-featured terminal emulator
(use-package vterm
  :commands vterm
  :custom
  ;; Terminal behavior
  (vterm-max-scrollback 100000)
  (vterm-kill-buffer-on-exit t)
  (vterm-clear-scrollback-when-clearing t)

  ;; Shell settings
  (vterm-shell (getenv "SHELL"))

  ;; Display settings
  (vterm-term-environment-variable "xterm-256color")

  ;; Performance tuning
  (vterm-timer-delay 0.01)

  ;; Disable automatic shell configuration to prevent prompt issues
  ;; Ensure UTF-8 locale for proper unicode rendering
  (vterm-environment '("INSIDE_EMACS=vterm" "LANG=en_US.UTF-8" "LC_ALL=en_US.UTF-8"))

  :config
  ;; Set up vterm buffer display
  (add-to-list 'display-buffer-alist
               '("\\*vterm\\*"
                 (display-buffer-reuse-window display-buffer-same-window)))

  ;; Fix cursor disappearing and width after buffer switches
  (add-hook 'window-buffer-change-functions
            (lambda (window)
              (when (derived-mode-p 'vterm-mode)
                ;; Force cursor visible when switching to a vterm buffer
                (setq-local cursor-type t)
                (internal-show-cursor window t)
                (when-let ((proc (get-buffer-process (current-buffer))))
                  (when (process-live-p proc)
                    (vterm--invalidate)
                    (when (and (string-match-p "\\*claude:" (buffer-name))
                               (my/vterm-ready-p proc window))
                      (ignore-errors
                        (my/claude-code-resize-vterm proc window))))))))

  ;; Fix cursor visibility in vterm copy-mode when using claude-code
  ;; https://github.com/stevemolitor/claude-code.el/issues/118
  (add-hook 'vterm-copy-mode-hook
            (lambda ()
              (when (bound-and-true-p claude-code-mode)
                (setq-local cursor-type (if vterm-copy-mode t nil)))))

  ;; Project-specific vterm launcher
  (defun efs/vterm-project ()
    "Open vterm in the current project root directory."
    (interactive)
    (if-let* ((project (project-current))
              (root (project-root project))
              (project-name (project-name project))
              (buffer-name (format "*%s-vterm*" project-name)))
        (if (get-buffer buffer-name)
            (pop-to-buffer buffer-name)
          (let ((default-directory root))
            (vterm buffer-name)))
      (user-error "Not in a project")))

  ;; Helper function to send text to vterm
  (defun efs/vterm-send-string (string)
    "Send STRING to current vterm buffer."
    (interactive "sText to send: ")
    (vterm-send-string string))

  ;; Helper to clear scrollback
  (defun efs/vterm-clear-scrollback ()
    "Clear vterm buffer and scrollback."
    (interactive)
    (vterm-clear)
    (vterm-clear-scrollback))

  :bind
  (("C-c v" . vterm)
   ("C-c V" . efs/vterm-project)
   :map vterm-mode-map
   ("C-c C-l" . efs/vterm-clear-scrollback)
   ("C-q" . vterm-send-next-key)
   ;; Make sure these don't interfere with terminal programs
   ("M-1" . nil)
   ("M-2" . nil)
   ("M-3" . nil)
   ("M-4" . nil)
   ("M-5" . nil)
   ("M-6" . nil)
   ("M-7" . nil)
   ("M-8" . nil)
   ("M-9" . nil)
   ("M-0" . nil)))

;; Force consistent monospace font to fix cursor positioning
(add-hook 'vterm-mode-hook
          (lambda ()
            ;; Set face-remapping-alist to remap default to fixed-pitch
            (setq-local face-remapping-alist '((default fixed-pitch default)))
            ;; Also ensure the vterm face uses fixed-pitch with correct size
            (face-remap-add-relative 'default
                                     :family efs/fixed-font-family
                                     :height efs/default-font-size)
            ;; Disable variable-pitch-mode if it's on
            (when (bound-and-true-p variable-pitch-mode)
              (variable-pitch-mode -1))))

;; Optional: vterm-toggle for quick terminal access
(use-package vterm-toggle
  :after vterm
  :bind
  (("C-c `" . vterm-toggle)
   ("C-c ~" . vterm-toggle-cd)
   :map vterm-mode-map
   ("s-n" . vterm-toggle-forward)
   ("s-p" . vterm-toggle-backward))
  :custom
  (vterm-toggle-scope 'project)
  (vterm-toggle-fullscreen-p nil)
  (vterm-toggle-reset-window-configration-after-exit t))

;; Follow URLs printed in terminal output.
  ;; `goto-address-mode' is autoloaded, so declaring it keeps the byte-compiler
  ;; quiet without loading goto-addr in sessions that never open a terminal.
  (declare-function goto-address-mode "goto-addr" (&optional arg))
  (defvar vterm-mode-map)
  (defvar vterm-copy-mode-map)

  (defun my/vterm-copy-mode-goto-address ()
    "Highlight URLs while `vterm-copy-mode' is active, and only then.
vterm rewrites its buffer on every redraw, which destroys the overlays
`goto-address-mode' adds and makes refontifying a busy terminal wasted
work.  Copy mode asks the program to pause, so they mostly survive.
Disabling the mode on the way out removes the overlays it added."
    (goto-address-mode (if (bound-and-true-p vterm-copy-mode) 1 -1)))

  (with-eval-after-load 'vterm
    (add-hook 'vterm-copy-mode-hook #'my/vterm-copy-mode-goto-address)
    ;; Bound in both maps. `vterm--enter-copy-mode' does `(use-local-map nil)',
    ;; so while copy mode is active `vterm-mode-map' is not consulted at all and
    ;; a binding there alone would be undefined exactly where it is most wanted.
    ;; Outside copy mode, claude-code.el parents its keymap to `vterm-mode-map',
    ;; so Claude buffers inherit it.
    (dolist (map (list vterm-mode-map vterm-copy-mode-map))
      (let ((existing (lookup-key map (kbd "C-c C-o"))))
        (cond
         ;; nil, or our own binding from an earlier evaluation. `with-eval-after-load'
         ;; runs immediately once vterm is loaded, so re-evaluating init.el would
         ;; otherwise report this binding as a conflict with itself.
         ((memq existing '(nil browse-url-at-point))
          (define-key map (kbd "C-c C-o") #'browse-url-at-point))
         ;; `lookup-key' answers with a number when a prefix of the sequence is
         ;; bound to a command -- reachable by removing "C-c" from
         ;; `vterm-keymap-exceptions'. `define-key' would signal here.
         ((numberp existing)
          (warn "Not binding C-c C-o: C-c is not a prefix key in this map"))
         (t (warn "Not binding C-c C-o; already bound to %S" existing))))))

  ;; Rejoin URLs that Claude split across rows. Its renderer lets the terminal
  ;; wrap a full row, then writes a hanging indent as real text, so the URL is
  ;; broken by a fake newline and the spaces after it.
  (defvar thing-at-point-provider-alist)

  (defun my/vterm--wrap-continuation (end)
    "Bounds of the text continuing, on the next row, a run ending at END.
Nil unless END is a fake newline -- one carrying `vterm-line-wrap' --
with no blank before it.  The continuation is the next row's first word
after any indent, and it must share the face of the text before the
wrap: Claude colours a URL across the break, but not prose that follows
a URL that happens to fill its row."
    (when (and (eq (char-after end) ?\n)
               (get-text-property end 'vterm-line-wrap)
               (> end (point-min))
               (not (memq (char-before end) '(?\s ?\t ?\n))))
      (save-excursion
        (goto-char (1+ end))
        (skip-chars-forward " ")
        (let ((start (point)))
          (skip-chars-forward "^ \t\n")
          (when (and (> (point) start)
                     (equal (get-text-property (1- end) 'font-lock-face)
                            (get-text-property start 'font-lock-face)))
            (cons start (point)))))))

  (defun my/vterm--wrap-predecessor (start)
    "Bounds of the run that the run beginning at START continues, or nil."
    (save-excursion
      (goto-char start)
      (skip-chars-backward " ")
      (when (and (eq (char-before) ?\n)
                 (get-text-property (1- (point)) 'vterm-line-wrap))
        (let ((end (1- (point))))
          (goto-char end)
          (skip-chars-backward "^ \t\n")
          (and (< (point) end)
               (eq (car (my/vterm--wrap-continuation end)) start)
               (cons (point) end))))))

  (defun my/vterm-url-at-point ()
    "Return the URL at point, rejoined across rows the terminal wrapped.
A `thing-at-point' provider, so it serves `browse-url-at-point' and
goto-address's buttons alike.  Nil when the word at point does not cross
a wrap, which leaves the URL to the default lookup."
    (let* ((pt (point))
           (bounds (save-excursion
                     (cons (progn (skip-chars-backward "^ \t\n") (point))
                           (progn (skip-chars-forward "^ \t\n") (point)))))
           (len 0)
           prev parts offset)
      ;; Back to the row the URL starts on, then forward through its rows.
      (while (setq prev (my/vterm--wrap-predecessor (car bounds)))
        (setq bounds prev))
      (while bounds
        (when (and (not offset) (<= (car bounds) pt (cdr bounds)))
          (setq offset (+ len (- pt (car bounds)))))
        (push (buffer-substring-no-properties (car bounds) (cdr bounds)) parts)
        (setq len (+ len (length (car parts)))
              bounds (my/vterm--wrap-continuation (cdr bounds))))
      (when (and (cdr parts) offset)
        (with-temp-buffer
          (insert (apply #'concat (nreverse parts)))
          (goto-char (1+ offset))
          (thing-at-point 'url t)))))

  (defun my/vterm-wrapped-url-setup ()
    "Let `thing-at-point' find URLs that cross a terminal wrap."
    (require 'thingatpt)
    (unless (rassq 'my/vterm-url-at-point thing-at-point-provider-alist)
      (setq-local thing-at-point-provider-alist
                  (cons '(url . my/vterm-url-at-point)
                        thing-at-point-provider-alist))))

  (defun my/vterm--url-overlay-at (pos)
    "The goto-address URL overlay starting at POS, if there is one."
    (seq-find (lambda (ov) (and (eq (overlay-get ov 'category) 'goto-address)
                                (= (overlay-start ov) pos)))
              (overlays-at pos)))

  (defun my/vterm-goto-address-wrapped (&optional start end)
    "Carry goto-address highlighting onto the rows a URL wraps onto.
Runs after `goto-address-fontify', whose overlays stop at the wrap.
Each continuation gets a copy of the URL's overlay, so it is highlighted
and clickable, and following it rejoins the whole URL through
`my/vterm-url-at-point'.

`jit-lock' can fontify the two rows separately, and each pass first
deletes the overlays in its region -- a continuation included.  So the
search starts two characters early, reaching a URL that ends at the fake
newline just before the region, and an existing continuation is reused
rather than stacked."
    (when (derived-mode-p 'vterm-mode)
      (let ((from (max (point-min) (- (or start (point-min)) 2))))
        (dolist (ov (overlays-in from (or end (point-max))))
          ;; Only URL overlays carry this category; e-mail ones do not.
          (when (eq (overlay-get ov 'category) 'goto-address)
            (let ((link ov) next)
              (while (setq next (my/vterm--wrap-continuation (overlay-end link)))
                (setq link (or (my/vterm--url-overlay-at (car next))
                               (let ((copy (copy-overlay ov)))
                                 (move-overlay copy (car next) (cdr next))
                                 (overlay-put copy 'button copy)
                                 copy))))))))))

  (add-hook 'vterm-mode-hook #'my/vterm-wrapped-url-setup)
  (with-eval-after-load 'goto-addr
    (advice-add 'goto-address-fontify :after #'my/vterm-goto-address-wrapped))

;; org mode
(defun efs/org-font-setup ()
  ;; Replace list hyphen with dot
  (font-lock-add-keywords 'org-mode
                          '(("^ *\\([-]\\) "
                             (0 (prog1 () (compose-region (match-beginning 1) (match-end 1) "•"))))))

  ;; Set faces for heading levels
  (dolist (face '((org-level-1 . 1.4)
                  (org-level-2 . 1.3)
                  (org-level-3 . 1.2)
                  (org-level-4 . 1.1)
                  (org-level-5 . 1.1)
                  (org-level-6 . 1.1)
                  (org-level-7 . 1.1)
                  (org-level-8 . 1.1)))
    (set-face-attribute (car face) nil :font "Cantarell" :weight 'regular :height (cdr face)))

  ;; Ensure that anything that should be fixed-pitch in Org files appears that way
  (set-face-attribute 'org-block nil    :foreground nil :inherit 'fixed-pitch)
  (set-face-attribute 'org-table nil    :inherit 'fixed-pitch)
  (set-face-attribute 'org-formula nil  :inherit 'fixed-pitch)
  (set-face-attribute 'org-code nil     :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-table nil    :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-verbatim nil :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-special-keyword nil :inherit '(font-lock-comment-face fixed-pitch))
  (set-face-attribute 'org-meta-line nil :inherit '(font-lock-comment-face fixed-pitch))
  (set-face-attribute 'org-checkbox nil  :inherit 'fixed-pitch)
  (set-face-attribute 'line-number nil :inherit 'fixed-pitch)
  (set-face-attribute 'line-number-current-line nil :inherit 'fixed-pitch))

(defun efs/org-mode-setup ()
  (org-indent-mode)
  (variable-pitch-mode 1)
  (visual-line-mode 1))

(use-package org
  :straight (:type built-in)
  :commands (org-capture org-agenda)
  :hook (org-mode . efs/org-mode-setup)
  :config
  (setq-default fill-column efs/default-fill-column)
  (setq org-ellipsis " ▾")

  (setq org-agenda-start-with-log-mode t)
  (setq org-log-done 'time)
  (setq org-log-into-drawer t)
  (setq org-image-actual-width (list 640))

  (setq org-directory "~/org")

  (setq org-tag-alist
        '(("runbook" . ?r)
          ("reference" . ?n)
          ("meeting" . ?m)
          ("adr" . ?a)
          ("investigation" . ?i)
          ("aws" . ?w)
          ("data" . ?d)))
  (setq org-fast-tag-selection-single-key t)

  ;; Capture templates — meeting notes only.
  ;; Knowledge-base capture is handled by denote (C-c n n).
  (setq org-capture-templates
        `(("m" "Meeting" entry (file+olp+datetree "meetings.org")
           (file "templates/meeting.org")
           :tree-type week)

          ("1" "1-1 Meeting" entry (file+olp+datetree "meetings.org")
           (file "templates/1-1_meeting.org")
           :tree-type week)))

  (efs/org-font-setup))

;; org mode code blocks
(with-eval-after-load 'org
  ;; This is needed as of Org 9.2
  (require 'org-tempo)

  (add-to-list 'org-structure-template-alist '("sh" . "src shell"))
  (add-to-list 'org-structure-template-alist '("el" . "src emacs-lisp"))
  (add-to-list 'org-structure-template-alist '("py" . "src python"))
  (add-to-list 'org-structure-template-alist '("go" . "src go"))
  (add-to-list 'org-structure-template-alist '("ya" . "src yaml"))
  (add-to-list 'org-structure-template-alist '("ty" . "src typescript"))
  (add-to-list 'org-structure-template-alist '("sq" . "src sql"))
  (add-to-list 'org-structure-template-alist '("mm" . "src mermaid"))

  ;; don't ask on eval block C-c C-c
  (setq org-confirm-babel-evaluate nil))

;; org mode key bindings
(define-key global-map (kbd "C-c c")
  (lambda () (interactive) (org-capture nil)))
;;(global-set-key (kbd "\C-cc") 'org-capture)
(define-key global-map (kbd "C-c l") 'org-store-link)

(use-package org-bullets
  :defer t
  :hook (org-mode . org-bullets-mode)
  :custom
  (org-bullets-bullet-list '("◉" "↪" "→" "○" "●" "✸" "✿" "•" "★" "•" "★" "•" "★")))

(defun efs/org-mode-visual-fill ()
  (setq visual-fill-column-width efs/default-fill-column
        visual-fill-column-center-text t)
  (visual-fill-column-mode 1))

(use-package visual-fill-column
  :defer t
  :hook (org-mode . efs/org-mode-visual-fill))

(use-package ob-go
  :defer t
  :after org)

(use-package ob-mermaid
  :defer t
  :after org
  :config
  (setq ob-mermaid-cli-path (expand-file-name "~/.nvm/versions/node/v18.16.0/bin/mmdc")))

(org-babel-do-load-languages
 'org-babel-load-languages
 '((emacs-lisp . t)
   (mermaid . t)
   (shell . t)
   (python . t)
   (go . t)))

;; denote - file-naming-based knowledge management (no database)
(use-package denote
  :hook ((dired-mode . denote-dired-mode)
         (text-mode  . denote-fontify-links-mode))
  :bind (:map global-map
         ("C-c n n" . denote)
         ("C-c n f" . denote-open-or-create)
         ("C-c n i" . denote-link)
         ("C-c n b" . denote-backlinks)
         ("C-c n g" . denote-grep)
         ("C-c n r" . denote-rename-file-using-front-matter)
         ("C-c n k" . denote-keywords-add)
         ("C-c n K" . denote-keywords-remove))
  :config
  (setq denote-directory (expand-file-name "~/org/notes/"))
  (setq denote-file-type 'org)
  (setq denote-known-keywords '("runbook" "reference" "meeting" "adr"
                                "investigation" "aws" "data" "cnote"
                                "pim" "vendor" "ai" "roadmap"))
  (setq denote-sort-keywords t)
  (setq denote-prompts '(title keywords))
  (denote-rename-buffer-mode 1))

;; consult-denote for enhanced search (optional, requires consult)
(use-package consult-denote
  :after (consult denote)
  :config
  (consult-denote-mode 1))

;; ox-hugo - Export Org to Hugo-compatible Markdown
(use-package ox-hugo
  :after ox
  :config
  ;; Hugo blog base directory
  (setq org-hugo-base-dir "/home/rod/Projects/github.com/rmorison/rmorison.github.io")

  ;; Automatically export when saving org files in the blog directory
  (defun efs/org-hugo-export-on-save ()
    "Export the current org file to Hugo markdown when saving."
    (when (and (eq major-mode 'org-mode)
               (string-match-p "/rmorison\\.github\\.io/org/" (buffer-file-name)))
      (org-hugo-export-wim-to-md t)))

  ;; Optional: Enable auto-export on save (uncomment to activate)
  ;; (add-hook 'after-save-hook #'efs/org-hugo-export-on-save)

  :bind
  (:map org-mode-map
        ("C-c H" . org-hugo-export-wim-to-md)))

;; YAML Mode Configuration
(use-package yaml-mode
  :mode ("\\.ya?ml\\'" . yaml-mode)
  :hook (yaml-mode . (lambda ()
                      (define-key yaml-mode-map "\C-m" 'newline-and-indent))))

;; Terraform Mode Configuration
(use-package terraform-mode
  :mode ("\\.tf\\'" "\\.tfvars\\'")
  :hook (terraform-mode . terraform-format-on-save-mode))

;; Markdown Mode for composing, editing, and reviewing markdown documents
(use-package markdown-mode
  :mode (("README\\.md\\'" . gfm-mode)
         ("\\.md\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode))
  :init
  (setq markdown-command "pandoc")  ;; Use pandoc for previewing
  :custom
  (markdown-fontify-code-blocks-natively t)  ;; Syntax highlight code blocks
  (markdown-enable-math t)  ;; Enable LaTeX math support
  (markdown-enable-wiki-links t)  ;; Enable wiki-style links
  (markdown-italic-underscore t)  ;; Use underscores for italic
  (markdown-asymmetric-header t)  ;; Don't add trailing # on headers
  (markdown-gfm-additional-languages '("shell" "bash" "python" "sql" "go" "typescript"))
  (markdown-header-scaling t)  ;; Scale headers
  (markdown-header-scaling-values '(1.5 1.3 1.1 1.0 1.0 1.0))  ;; Header scaling factors
  (markdown-hide-urls t)  ;; Hide URL part of [text](url); show just the label
  (markdown-indent-on-enter t)  ;; Automatically indent new lines
  (markdown-make-gfm-checkboxes-buttons t)  ;; Make checkboxes clickable
  (markdown-fontify-whole-heading-line t)  ;; Extend heading face to end of line
  :config
  ;; Use visual-line-mode and visual-fill-column-mode for better text wrapping,
  ;; with the column centered for a GitHub-reader feel.
  (add-hook 'markdown-mode-hook #'visual-line-mode)
  (add-hook 'markdown-mode-hook (lambda ()
                                  (setq visual-fill-column-width efs/default-fill-column
                                        visual-fill-column-center-text t)
                                  (visual-fill-column-mode 1)))
  ;; Variable-pitch body text, fixed-pitch code blocks (handled by mixed-pitch).
  (add-hook 'markdown-mode-hook #'mixed-pitch-mode)
  ;; Pixel-accurate GFM table alignment, which also fixes table layout under
  ;; mixed-pitch where columns would otherwise drift.
  (add-hook 'markdown-mode-hook #'valign-mode)

  ;; Key bindings
  :bind (:map markdown-mode-map
         ("C-c C-s a" . markdown-table-align)  ;; Align tables
         ("C-c C-s t" . markdown-toc-generate-toc)  ;; Generate TOC
         ("C-c C-s p" . markdown-live-preview-mode)  ;; Toggle preview
         ("C-c C-s m" . markdown-toggle-markup-hiding)  ;; Toggle markup hiding
         ("C-c C-s u" . markdown-toggle-url-hiding)  ;; Toggle URL hiding
         ("C-c C-x i" . markdown-insert-image)))  ;; Insert image

;; Variable-pitch body text with fixed-pitch for code, inline-code, tables, etc.
;; Gives markdown buffers a proportional-font "reader" look without breaking code.
(use-package mixed-pitch
  :defer t
  :custom
  (mixed-pitch-set-height nil))

;; Pixel-accurate alignment for org/markdown tables (works under mixed-pitch).
(use-package valign
  :defer t
  :custom
  (valign-fancy-bar t))

;; Live preview of Markdown
(use-package markdown-preview-mode
  :after markdown-mode
  :custom
  (markdown-preview-stylesheets
   '("https://cdnjs.cloudflare.com/ajax/libs/github-markdown-css/5.2.0/github-markdown.min.css"))
  :config
  (add-to-list 'markdown-preview-javascript
               "https://cdnjs.cloudflare.com/ajax/libs/highlight.js/11.7.0/highlight.min.js"))

;; Add markdown table of contents support
(use-package markdown-toc
  :after markdown-mode)

;; Imenu integration for markdown headers
(add-hook 'markdown-mode-hook
          (lambda ()
            (setq imenu-generic-expression
                  '(("Heading 1" "^# \\(.+\\)" 1)
                    ("Heading 2" "^## \\(.+\\)" 1)
                    ("Heading 3" "^### \\(.+\\)" 1)
                    ("Heading 4" "^#### \\(.+\\)" 1)
                    ("Heading 5" "^##### \\(.+\\)" 1)
                    ("Heading 6" "^###### \\(.+\\)" 1)))))

;; Enable flyspell for spell checking in markdown documents
(add-hook 'markdown-mode-hook 'flyspell-mode)

;; Integrate with markdownlint if available
(when (executable-find "markdownlint")
  (use-package flymake-markdownlint
    :after markdown-mode
    :hook (markdown-mode . flymake-markdownlint-setup)))

;; PDF viewing via poppler instead of doc-view's ghostscript/mupdf path.
(use-package pdf-tools
  ;; `auto-mode-case-fold' is t, so this matches .PDF too.
  :mode ("\\.pdf\\'" . pdf-view-mode)
  ;; Every real PDF starts "%PDF-". The trailing dash keeps a TeX or Matlab
  ;; file opening with a "%PDF ..." comment from being captured, since
  ;; `magic-mode-alist' is consulted before `auto-mode-alist'.
  :magic ("%PDF-" . pdf-view-mode)
  :custom
  ;; Sharp rendering on Retina displays.
  (pdf-view-use-scaling t)
  (pdf-view-resize-factor 1.1)
  (pdf-view-display-size 'fit-page)
  :bind (:map pdf-view-mode-map
              ;; C-s is globally `swiper'; use pdf-tools' cross-page isearch.
              ("C-s" . isearch-forward))
  :config
  ;; Builds epdfinfo if absent, registers the pdf-view-mode handlers, and
  ;; must stay in `:config' -- see Notes on the autoload chain above.
  (pdf-tools-install :no-query)
  ;; `pdf-tools-install' unconditionally re-adds its own bare "%PDF" magic
  ;; entry, which re-opens the TeX/Matlab hole the `:magic' matcher above
  ;; closes. Drop it and let the stricter "%PDF-" entry stand alone.
  (setq magic-mode-alist
        (remove pdf-tools-magic-mode-alist-entry magic-mode-alist)))

;; Reopen PDFs on the page you left off at. Rides on `save-place-mode',
;; enabled in the Saved Places section.
(use-package saveplace-pdf-view
  :after (pdf-tools saveplace))

;; Magit configuration
(use-package magit
  :commands magit-status
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  (git-commit-summary-max-length 88)
  (git-commit-fill-column 88)
  :bind
  ("C-x g" . magit-status)
  ("C-x M-g" . magit-dispatch))

;; Git Gutter configuration
(use-package git-gutter
  :hook (prog-mode . git-gutter-mode)
  :config
  (setq git-gutter:update-interval 0.02))

;; Git Time Machine - Step through historic versions of git controlled files
(use-package git-timemachine
  :bind ("C-c g t" . git-timemachine)
  :custom
  ;; Show commit info when switching revisions
  (git-timemachine-show-minibuffer-details t))

;; Ensure tree-sitter grammars are installed
(use-package treesit
  :straight (:type built-in)
  :config
  (setq treesit-language-source-alist
        '((python "https://github.com/tree-sitter/tree-sitter-python")
          (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
          (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
          (javascript "https://github.com/tree-sitter/tree-sitter-javascript")
          (go "https://github.com/tree-sitter/tree-sitter-go")
          (sql "https://github.com/m-novikov/tree-sitter-sql")))

  ;; Auto-install grammars if they're missing
  (dolist (grammar treesit-language-source-alist)
    (unless (treesit-language-available-p (car grammar))
      (treesit-install-language-grammar (car grammar))))

  ;; Use tree-sitter modes when available
  ;; Set up remappings for modes that are commonly available
  (setq major-mode-remap-alist
        '((python-mode . python-ts-mode)
          (typescript-mode . typescript-ts-mode)
          (js-mode . js-ts-mode)
          (js2-mode . js-ts-mode)
          (go-mode . go-ts-mode)))

  ;; For SQL mode, we need to ensure sql-mode is loaded before remapping
  ;; Otherwise we get "Ignoring unknown mode 'sql-mode'" errors
  (with-eval-after-load 'sql
    (when (and (treesit-language-available-p 'sql)
               (fboundp 'sql-ts-mode))
      (add-to-list 'major-mode-remap-alist '(sql-mode . sql-ts-mode))))

  ;; Ensure font-lock works well
  (setq treesit-font-lock-level 4))

;; Ensure we use built-in project package
(use-package project
  :straight (:type built-in)  ;; Tell straight.el this is a built-in package
  :demand t  ;; Load immediately to avoid conflicts
  :bind-keymap
  ("C-c p" . project-prefix-map)  ;; Similar to projectile's prefix
  :custom
  (project-list-file (locate-user-emacs-file "projects"))
  (project-vc-extra-root-markers '(".git" "pyproject.toml" "package.json"))
  (project-switch-commands 'project-find-file)
  (project-ignored-directories '(".venv" "node_modules" ".git"))
  (project-ignored-globs '("*.pyc" "*.o" "*.elc"))
  :config
  ;; Use ripgrep for project searches when available
  (when (executable-find "rg")
    (setq xref-search-program 'ripgrep))

  ;; Set project search paths
  (when (file-directory-p "~/Projects")
    (setq project-switch-commands 'project-dired))

  ;; Custom function to use counsel-rg for project search
  (defun efs/project-search-with-counsel-rg ()
    "Search project using counsel-rg with live results (includes hidden files)."
    (interactive)
    (if-let* ((project (project-current))
              (root (project-root project)))
        (let ((default-directory root))
          (counsel-rg nil nil "--hidden"))
      (user-error "Not in a project")))

  ;; Search with --hidden --no-ignore (search everything including gitignored files)
  (defun efs/project-search-with-counsel-rg-all ()
    "Search project using counsel-rg with --hidden --no-ignore (searches all files)."
    (interactive)
    (if-let* ((project (project-current))
              (root (project-root project)))
        (let ((default-directory root))
          (counsel-rg nil nil "--hidden --no-ignore"))
      (user-error "Not in a project")))

  ;; Bind search to 's' in project keymap to use counsel-rg
  (define-key project-prefix-map "s" #'efs/project-search-with-counsel-rg)
  ;; Bind 'S' for search all (including gitignored files)
  (define-key project-prefix-map "S" #'efs/project-search-with-counsel-rg-all)

  ;; Add eat terminal in project root
  (defun efs/project-eat ()
    "Start or switch to an eat terminal in the project root directory."
    (interactive)
    (if-let* ((project (project-current))
              (root (project-root project))
              (project-name (project-name project))
              (buffer-name (format "*%s-eat*" project-name)))
        (if (get-buffer buffer-name)
            (pop-to-buffer buffer-name)
          (let ((default-directory root)
                (created-buffer))
            (eat)
            ;; Find the newly created eat buffer
            (setq created-buffer
                  (car (cl-remove-if-not
                        (lambda (buf)
                          (string-match-p "\\*eat\\*" (buffer-name buf)))
                        (buffer-list))))
            (when created-buffer
              (with-current-buffer created-buffer
                (rename-buffer buffer-name t)))))
      (user-error "Not in a project")))

  ;; Bind eat to 't' in project keymap
  (define-key project-prefix-map "t" #'efs/project-eat)

  ;; Bind vterm to 'v' in project keymap
  (define-key project-prefix-map "v" #'efs/vterm-project)

  ;; Add project management commands
  (define-key project-prefix-map "r" #'project-forget-project)
  (define-key project-prefix-map "z" #'project-forget-zombie-projects))

(use-package claude-code
    :straight (:type git :host github :repo "stevemolitor/claude-code.el" :branch "main"
                     :files ("*.el" (:exclude "demo.gif")))
    :bind-keymap
    ("C-c C" . claude-code-command-map)
    :custom
    (claude-code-program (expand-file-name "~/.local/bin/claude"))
    (claude-code-startup-delay 0.5)
    ;; Focus the Claude window whenever a session starts. Upstream leaves focus
    ;; behind on start, continue and new-instance, but resume always switches
    ;; (it must, to drive the picker), so the commands disagreed. This also
    ;; makes C-c C t focus the window when it toggles it open.
    (claude-code-toggle-auto-select t)
    :config
    (setq claude-code-terminal-backend 'vterm)

    ;; Force Claude Code's classic (native-scrollback) renderer under vterm.
    ;; Fullscreen rendering (settings.json "tui": "fullscreen") draws on the
    ;; terminal's alternate screen buffer, which vterm never saves to
    ;; scrollback — so the buffer can only scroll one page. This env var
    ;; overrides the saved tui setting for Emacs-launched Claude only, leaving
    ;; fullscreen active in standalone terminals like iTerm.
    (setenv "CLAUDE_CODE_DISABLE_ALTERNATE_SCREEN" "1")

    ;; Set claude-code face to use the same font settings as default with readable colors
    (set-face-attribute 'claude-code-repl-face nil
                        :family efs/fixed-font-family
                        :height efs/default-font-size
                        :foreground "#073642"  ; Solarized Light dark base02
                        :background "#fdf6e3") ; Solarized Light base3

    ;; Shorten claude buffer names to just the project directory name
    (defvar my/claude-code-short-name-to-dir (make-hash-table :test 'equal)
      "Map short project names back to full directory paths.")

    (defun my/claude-code-short-buffer-name (orig-fun &optional instance-name)
      "Use short project name instead of full path in claude buffer names."
      (let ((dir (claude-code--directory)))
        (if dir
            (let ((short-name (file-name-nondirectory
                               (directory-file-name (file-truename dir)))))
              (puthash short-name (abbreviate-file-name (file-truename dir))
                       my/claude-code-short-name-to-dir)
              (if instance-name
                  (format "*claude:%s:%s*" short-name instance-name)
                (format "*claude:%s*" short-name)))
          (funcall orig-fun instance-name))))
    (advice-add 'claude-code--buffer-name :around #'my/claude-code-short-buffer-name)

    (defun my/claude-code-extract-dir-short-name (orig-fun buffer-name)
      "Resolve short project names back to full directory paths.
The upstream extract function returns the first capture group from
the buffer name, which is the short name (e.g. \".dotfiles\") rather
than a real directory path.  We must always resolve it through the
hash table so that callers like `claude-code--find-claude-buffers-for-directory'
can match it against real paths."
      (or (when (string-match "^\\*claude:\\([^:]+\\)\\(?::\\([^*]+\\)\\)?\\*$" buffer-name)
            (let ((short-name (match-string 1 buffer-name)))
              (gethash short-name my/claude-code-short-name-to-dir)))
          (funcall orig-fun buffer-name)))
    (advice-add 'claude-code--extract-directory-from-buffer-name
                :around #'my/claude-code-extract-dir-short-name)

    ;; Prevent "You cannot change major mode in vterm buffers" error when
    ;; starting a second claude-code instance in the same project.
    ;; The upstream code calls vterm-mode unconditionally on get-buffer-create,
    ;; which fails if the buffer already exists in vterm-mode.
    (defun my/vterm-mode-skip-if-active (orig-fun &rest args)
      "Skip vterm-mode if buffer is already in vterm-mode."
      (unless (derived-mode-p 'vterm-mode)
        (apply orig-fun args)))
    (advice-add 'vterm-mode :around #'my/vterm-mode-skip-if-active)

    (defun my/vterm-ready-p (proc window)
      "Return non-nil when PROC and WINDOW are safe for vterm resize."
      (and proc
           (process-live-p proc)
           (buffer-live-p (process-buffer proc))
           (window-live-p window)
           (> (window-body-width window t) 0)
           (> (window-body-height window t) 0)
           (boundp 'vterm--term)
           (buffer-local-value 'vterm--term (process-buffer proc))))

    (defun my/claude-code-resize-vterm (proc window)
      "Resize vterm for PROC to match WINDOW dimensions.
    Subtracts 1 from height to prevent content falling below the fold.
    Caches dimensions to skip no-op resizes."
      (let ((target-width (window-body-width window))
            (target-height (1- (window-body-height window))))
        (unless (and (local-variable-p 'my/vterm--last-width)
                     (eql my/vterm--last-width target-width)
                     (local-variable-p 'my/vterm--last-height)
                     (eql my/vterm--last-height target-height))
          (let ((inhibit-read-only t))
            (vterm--set-size vterm--term target-height target-width)
            (set-process-window-size proc target-height target-width)
            (setq-local my/vterm--last-width target-width)
            (setq-local my/vterm--last-height target-height)))))

    ;; Adjust vterm terminal size for visible claude-code buffers on window resize
    (defun my/claude-code-adjust-vterm-size (&optional frame)
      "Adjust vterm terminal size for visible claude-code buffers."
      (interactive)
      (dolist (window (if (and (called-interactively-p 'any)
                               (derived-mode-p 'vterm-mode)
                               (string-match-p "\\*claude:" (buffer-name)))
                          (list (selected-window))
                        (window-list frame)))
        (with-current-buffer (window-buffer window)
          (when (and (derived-mode-p 'vterm-mode)
                     (string-match-p "\\*claude:" (buffer-name)))
            (let ((proc (get-buffer-process (current-buffer))))
              (when (my/vterm-ready-p proc window)
                (ignore-errors
                  (my/claude-code-resize-vterm proc window))
                (when (called-interactively-p 'any)
                  (message "Resized vterm to %dx%d"
                           (window-body-width window)
                           (1- (window-body-height window))))))))))

    (add-hook 'window-size-change-functions #'my/claude-code-adjust-vterm-size)

    ;; One-shot resize after startup — the window-change hook often fires
    ;; before vterm--term is initialised.
    (add-hook 'claude-code-start-hook
              (lambda () (run-with-idle-timer
                          1.0 nil #'my/claude-code-adjust-vterm-size)))

    (define-key claude-code-command-map (kbd "w") #'my/claude-code-adjust-vterm-size)

    (claude-code-mode))

;; Select which Claude Code account a session runs under, per directory.
  ;; Directories declare an account in `.dir-locals.el'; the account is passed
  ;; as the first argument to `my/claude-account-program'. Inert until that is
  ;; set. See the Reference above for the wrapper contract.
  (declare-function claude-code--directory "claude-code")
  (defvar claude-code-program)
  (defvar claude-code-program-switches)
  (defvar claude-code-command-map)

  (defgroup my/claude-account nil
    "Per-directory account selection for Claude Code sessions."
    :group 'claude-code)

  (defcustom my/claude-account-program nil
    "Wrapper program that runs Claude under a named account.
Invoked as PROGRAM ACCOUNT [claude args...].  When nil, account
selection is disabled and Claude starts via `claude-code-program'."
    :type '(choice (const :tag "Disabled" nil) file)
    :group 'my/claude-account)

  (defcustom my/claude-account-base-program nil
    "The plain Claude program `claude-code-program' normally holds.
Account selection stands down whenever `claude-code-program' differs
from this, so that commands which rebind it (e.g. `claude-code-sandbox')
keep working.

Left nil, it is captured from `claude-code-program' once `claude-code'
loads.  Setting it by hand duplicates that value, and the two drifting
apart disables the feature silently."
    :type '(choice (const :tag "Capture from `claude-code-program'" nil) file)
    :group 'my/claude-account)

  (defcustom my/claude-account-choices nil
    "Accounts `my/claude-account-program' accepts.
Also the set of values allowed in `.dir-locals.el'."
    :type '(repeat string)
    :group 'my/claude-account)

  (defcustom my/claude-account-default nil
    "Account for directories that declare none.
When nil, the first entry of `my/claude-account-choices' is used."
    :type '(choice (const :tag "First choice" nil) string)
    :group 'my/claude-account)

  (defvar my/claude-account nil
    "Account to run Claude Code under in this directory.
Intended to be set from a directory's `.dir-locals.el', e.g.

    ((nil . ((my/claude-account . \"team\"))))")

  (defun my/claude-account-valid-p (value)
    "Return non-nil if VALUE is an account this configuration accepts."
    (and (stringp value) (member value my/claude-account-choices) t))

  ;; Restricting to known accounts keeps a checked-out repository from
  ;; injecting an arbitrary command-line argument, and avoids a safety prompt.
  (put 'my/claude-account 'safe-local-variable #'my/claude-account-valid-p)

  (defvar my/claude-account--override nil
    "Account for the session currently being started.
Bound by `my/claude-code-with-account'; nil means consult the directory.")

  (defvar-local my/claude-account-session nil
    "Account this Claude buffer was started under, or nil if unknown.")

  (defun my/claude-account--from-dir-locals (dir)
    "Return the account DIR declares in `.dir-locals.el', or nil."
    (when (and dir (file-directory-p dir))
      (with-temp-buffer
        ;; Must end in a slash: otherwise the last component is taken for a
        ;; file name and dir-local lookup starts from DIR's parent.
        (setq default-directory (file-name-as-directory (expand-file-name dir)))
        (let ((enable-local-variables :safe))
          (hack-dir-local-variables-non-file-buffer))
        (and (local-variable-p 'my/claude-account)
             (my/claude-account-valid-p my/claude-account)
             my/claude-account))))

  (defun my/claude-account-for-directory (dir)
    "Return the account to use for DIR."
    (or (my/claude-account--from-dir-locals (or dir default-directory))
        my/claude-account-default
        (car my/claude-account-choices)))

  (defun my/claude-account--current-directory ()
    "Directory the pending Claude session will run in."
    (or (ignore-errors (claude-code--directory)) default-directory))

  (defun my/claude-account-read ()
    "Prompt for an account, defaulting to the one the directory declares."
    (let ((default (my/claude-account-for-directory
                    (my/claude-account--current-directory))))
      (completing-read (format "Claude account (default %s): " default)
                       my/claude-account-choices nil t nil nil default)))

  (defun my/claude-account--around-start (orig &rest args)
    "Run Claude through `my/claude-account-program' under the chosen account.
Stands down when the feature is disabled or another command has already
rebound `claude-code-program'."
    (when (and my/claude-account-program (null my/claude-account-base-program))
      (warn "my/claude-account-base-program was never captured; \
Claude account selection is inactive"))
    (if (or (null my/claude-account-program)
            (null my/claude-account-base-program)
            (not (equal claude-code-program my/claude-account-base-program)))
        (apply orig args)
      (let* ((account (or my/claude-account--override
                          (my/claude-account-for-directory
                           (my/claude-account--current-directory))))
             (claude-code-program my/claude-account-program)
             (claude-code-program-switches
              (cons account claude-code-program-switches))
             (my/claude-account--override account))
        (apply orig args))))

  (defun my/claude-account--record ()
    "Record the account on the Claude buffer, from `claude-code-start-hook'."
    (setq-local my/claude-account-session my/claude-account--override))

  (defun my/claude-code-with-account ()
    "Prompt for an account, then run a Claude Code command under it.
After choosing, press the `claude-code-command-map' key for the command
to run: c to start, C to continue, R to resume, i for a new instance,
d to start in a directory.  The account applies to whichever of them
starts the session, so resuming under a chosen account works the same
way as starting one."
    (interactive)
    (let* ((account (my/claude-account-read))
           (my/claude-account--override account)
           (key (read-key-sequence-vector
                 (format "Claude as %s -- command key (c C R i d): " account)))
           (cmd (lookup-key claude-code-command-map key)))
      (cond
       ((commandp cmd) (call-interactively cmd))
       ((keymapp cmd) (message "%s is a prefix key" (key-description key)))
       (t (message "No Claude Code command on %s" (key-description key))))))

  (defun my/claude-account-show ()
    "Report which account the current Claude buffer is running under."
    (interactive)
    (message "Claude account: %s"
             (or my/claude-account-session
                 "not recorded for this buffer")))

  (defun my/claude-account-import-env ()
    "Import the wrapper's environment variables for each configured account.
`exec-path-from-shell' copies only PATH and MANPATH by default, so a
GUI-launched Emacs would not see them.  Without them the wrapper cannot
tell a token-authenticated account from an ambient-login one.

Only done where Emacs did not inherit a shell environment -- a window
system or a daemon -- since it costs a subshell.  A terminal Emacs
already has them."
    (when (and (fboundp 'exec-path-from-shell-copy-envs)
               (or (memq window-system '(mac ns x pgtk w32)) (daemonp)))
      (exec-path-from-shell-copy-envs
       (mapcan (lambda (account)
                 (let ((suffix (upcase (replace-regexp-in-string "-" "_" account))))
                   (list (concat "CLAUDE_ACCT_TOKEN_" suffix)
                         (concat "CLAUDE_ACCT_TOKEN_REF_" suffix)
                         (concat "CLAUDE_ACCT_AMBIENT_" suffix))))
               my/claude-account-choices))))

  ;; Local, site-specific wiring. Everything above is generic; this points the
  ;; feature at a particular wrapper and names the accounts it accepts.
  ;; `my/claude-account-base-program' is deliberately left unset: it is captured
  ;; from `claude-code-program' below, so the two cannot drift apart.
  (setopt my/claude-account-program (expand-file-name "~/.local/bin/claude-acct")
          my/claude-account-choices '("max" "team")
          my/claude-account-default "max")
  (my/claude-account-import-env)

  (with-eval-after-load 'claude-code
    ;; Capture the plain program rather than restating it, so the equality test
    ;; in `my/claude-account--around-start' cannot be broken by editing one of
    ;; two copies. Runs after claude-code applies its own customizations.
    (unless my/claude-account-base-program
      (setq my/claude-account-base-program claude-code-program))
    (dolist (key '("a" "A"))
      (when (lookup-key claude-code-command-map (kbd key))
        (warn "Claude account selection is shadowing an existing %s binding" key)))
    (if (not (fboundp 'claude-code--start))
        (warn "claude-code--start is missing; Claude account selection is inactive")
      (advice-add 'claude-code--start :around #'my/claude-account--around-start)
      (add-hook 'claude-code-start-hook #'my/claude-account--record)
      (define-key claude-code-command-map (kbd "a") #'my/claude-code-with-account)
      (define-key claude-code-command-map (kbd "A") #'my/claude-account-show)))

;; Rename a Claude session and its Emacs buffer together. claude-code.el names
  ;; instances only at creation, and that name never reaches Claude; `/rename' is
  ;; Claude's own and is what `--resume' lists. This keeps both in step.
  (declare-function claude-code--buffer-p "claude-code")
  (declare-function claude-code--get-or-prompt-for-buffer "claude-code")
  (declare-function claude-code--term-send-string "claude-code")
  (declare-function claude-code--extract-instance-name-from-buffer-name "claude-code")
  (defvar claude-code-terminal-backend)
  (defvar claude-code-command-map)

  (defconst my/claude-code--buffer-name-regexp
    "\\`\\*claude:\\([^:]+\\)\\(?::\\([^*]+\\)\\)?\\*\\'"
    "Match a Claude buffer name, capturing directory and instance.
Mirrors the pattern `claude-code--extract-instance-name-from-buffer-name'
uses: the directory part holds no colon and the instance no asterisk.")

  (defun my/claude-code--rename-to (buffer-name instance)
    "Return BUFFER-NAME with its instance portion replaced by INSTANCE.
Substituting into the existing name rather than rebuilding it from the
directory keeps whatever naming convention is in force."
    (unless (string-match my/claude-code--buffer-name-regexp buffer-name)
      (user-error "Not a Claude buffer name: %s" buffer-name))
    (let ((dir (match-string 1 buffer-name))
          (rest (match-string 2 buffer-name)))
      ;; `[^:]+' for the directory is upstream's own pattern, and it cannot
      ;; split a name whose directory contains a colon -- a TRAMP
      ;; `default-directory', say, parses as "/ssh" plus an instance holding
      ;; the rest. Rewriting that would silently truncate the directory and
      ;; leave a name that no longer resolves, so refuse instead.
      (when (and rest (string-match-p ":" rest))
        (user-error "Cannot tell directory from instance in %s" buffer-name))
      (format "*claude:%s:%s*" dir instance)))

  (defun my/claude-code--check-instance-name (name)
    "Signal unless NAME is usable as both a buffer name and a slash argument."
    (cond
     ((string-empty-p (string-trim name))
      (user-error "Session name cannot be empty"))
     ((string-match-p "[*:]" name)
      (user-error "Session name cannot contain `*' or `:'"))
     ((string-match-p "[[:cntrl:]]" name)
      (user-error "Session name cannot contain control characters"))))

  (defun my/claude-code-rename (name &optional buffer)
    "Rename the Claude session in BUFFER, and BUFFER itself, to NAME.

Sends `/rename NAME' so Claude's own session name matches, which is what
the CLI's `--resume' picker lists, then renames the Emacs buffer so the
two agree.  Interactively, acts on the current Claude buffer when there
is one and otherwise prompts, defaulting to the current instance name."
    (interactive
     (let* ((buf (if (claude-code--buffer-p (current-buffer))
                     (current-buffer)
                   (claude-code--get-or-prompt-for-buffer)))
            (current (and buf (claude-code--extract-instance-name-from-buffer-name
                               (buffer-name buf)))))
       (unless buf (user-error "No Claude session to rename"))
       (list (read-string (format "Rename Claude session%s to: "
                                  (if current (format " (%s)" current) ""))
                          nil nil current)
             buf)))
    (let* ((buffer (or buffer (current-buffer)))
           (name (string-trim name))
           new-name)
      ;; Validate before deriving, so a bad name reports itself rather than
      ;; surfacing as a complaint about the buffer.
      (my/claude-code--check-instance-name name)
      (setq new-name (my/claude-code--rename-to (buffer-name buffer) name))
      (when-let* ((clash (get-buffer new-name)))
        (unless (eq clash buffer)
          (user-error "A Claude buffer named %s already exists" new-name)))
      (with-current-buffer buffer
        ;; Rename first: it is the half that can fail detectably, and doing it
        ;; before the send means a failure leaves both names untouched rather
        ;; than renaming the session and not the buffer.
        (rename-buffer new-name)
        ;; `claude-code--term-send-string' appends to whatever is already in
        ;; Claude's input line, so a half-typed prompt would turn the slash
        ;; command into ordinary text and submit it. Clear the line first.
        (claude-code--term-send-string claude-code-terminal-backend (kbd "ESC"))
        (sit-for 0.1)
        ;; Same shape as `claude-code--do-send-command', sent to this buffer
        ;; rather than re-prompting for one.
        (claude-code--term-send-string claude-code-terminal-backend
                                       (concat "/rename " name))
        (sit-for 0.1)
        (claude-code--term-send-string claude-code-terminal-backend (kbd "RET")))
      (message "Renamed to %s (sent /rename %s)" new-name name)
      new-name))

  (with-eval-after-load 'claude-code
    ;; Guard every private function the command calls, not just one: a key that
    ;; stays bound after an upstream rename fails with a void-function backtrace,
    ;; which is the outcome this check exists to avoid.
    (let ((missing (seq-remove #'fboundp
                               '(claude-code--term-send-string
                                 claude-code--buffer-p
                                 claude-code--get-or-prompt-for-buffer
                                 claude-code--extract-instance-name-from-buffer-name))))
      (cond
       (missing
        (warn "Claude session rename unavailable; missing: %s"
              (mapconcat #'symbol-name missing ", ")))
       (t
        (when (lookup-key claude-code-command-map (kbd "N"))
          (warn "Claude session rename is shadowing an existing N binding"))
        (define-key claude-code-command-map (kbd "N") #'my/claude-code-rename)))))

;; Give a newly created instance's name to the Claude session as well, so the
  ;; buffer and the resume picker agree from the start.
  (defgroup my/claude-code-naming nil
    "Keeping Claude buffer names and session names together."
    :group 'claude-code)

  (defconst my/claude-code--unnamed-instance "default"
    "Instance name `claude-code.el' uses when it does not prompt.
A session called this was never deliberately named, so it is left alone.")

  (defcustom my/claude-code-name-new-sessions t
    "Whether creating a named instance also renames the Claude session."
    :type 'boolean
    :group 'my/claude-code-naming)

  (defcustom my/claude-code-resume-ready-timeout 300
    "Seconds to wait for a resumed session's name to appear.
Generous on purpose: the clock starts when the session is created, but
the resume picker then waits for a person to choose from it."
    :type 'number
    :group 'my/claude-code-naming)

  (defcustom my/claude-code-session-ready-timeout 20
    "Seconds to wait for a new Claude session to become ready before giving up."
    :type 'number
    :group 'my/claude-code-naming)

  (defconst my/claude-code--ready-tail 2000
    "How far back from `point-max' to look for evidence the interface is up.")

  (defconst my/claude-code--scrape-tail 2500
    "How far back from `point-max' to read the session name.
Only a reach limit: searching backward already guarantees the newest
divider wins, so the window does not need to be tight to avoid stale
ones -- it needs to be wide enough to contain the current one, which
sits above whatever status lines Claude draws beneath it.")

  (defcustom my/claude-code-ready-regexp
    "\\(?:mode on\\|for agents\\|for shortcuts\\|esc to interrupt\\)"
    "Match chrome that only Claude's composer shows.
Deliberately not the `❯' pointer: that is the CLI's selection cursor,
drawn on the focused row of any picker or dialog, all of which are
bordered.  Matching it would declare a folder-trust prompt ready and
type into it -- and that dialog focuses its cancel option, so the
injected return would exit.  The mode line beneath the composer is not
drawn by those dialogs.  Scraped from rendered output, so it is
adjustable here when the interface moves."
    :type 'regexp
    :group 'my/claude-code-naming)

  (defun my/claude-code--tail (buffer chars)
    "Return the last CHARS characters of BUFFER."
    (with-current-buffer buffer
      (buffer-substring-no-properties
       (max (point-min) (- (point-max) chars)) (point-max))))

  (defun my/claude-code--session-ready-p (buffer)
    "Non-nil once BUFFER shows Claude's composer, ready for typed text.
Requires a box border *and* composer chrome: a border alone is drawn by
dialogs that must not be typed into."
    (and (buffer-live-p buffer)
         (let ((tail (my/claude-code--tail buffer my/claude-code--ready-tail)))
           (and (string-match-p "─" tail)
                (string-match-p my/claude-code-ready-regexp tail)
                t))))

  (defun my/claude-code--reconcile-after-rename (buffer requested before deadline)
    "Bring BUFFER's name back into line with whatever the session is called.
REQUESTED is the name that was asked for; the CLI yields a different one
when that name is already held by another live session on this machine.
BEFORE is what the divider showed prior to the send, so a read that lands
ahead of the redraw is waited out rather than taken for the answer."
    (when (buffer-live-p buffer)
      (let ((actual (my/claude-code--scraped-session-name buffer)))
        (cond
         ((equal actual requested) nil)          ; the name took
         ((or (null actual) (equal actual before))
          ;; Nothing drawn yet, or still the pre-send name.
          (if (< (float-time) deadline)
              (run-at-time 0.5 nil #'my/claude-code--reconcile-after-rename
                           buffer requested before deadline)
            (message "Session name for %s never settled; leaving it as %s"
                     (buffer-name buffer) requested)))
         (t
          (message "Session is called %s, not %s; following it" actual requested)
          (my/claude-code--adopt-session-name buffer actual))))))

  (defvar-local my/claude-code--naming-timer nil
    "Pending naming poll for this buffer, so typing can cancel it.")

  (defun my/claude-code--cancel-naming ()
    "Abandon a pending naming poll once the session is being used.
Readiness stays true while Claude is responding, so a late escape would
interrupt a turn deliberately started and discard what was typed."
    (when my/claude-code--naming-timer
      (cancel-timer my/claude-code--naming-timer)
      (setq my/claude-code--naming-timer nil))
    (remove-hook 'pre-command-hook #'my/claude-code--cancel-naming t))

  (defun my/claude-code--poll-again (fn buffer deadline &optional cancel-on-input)
    "Schedule FN for BUFFER, optionally cancelling it on the next command.

CANCEL-ON-INPUT belongs only to the create path, where the poll ends by
typing into the session and a stray escape would interrupt a turn.  The
resume path must not use it: `claude-code-resume' opens a picker in this
same buffer, so the arrow keys and return used to choose a session are
commands, and cancelling on them would abandon the adoption of the very
name just chosen."
    (with-current-buffer buffer
      (setq my/claude-code--naming-timer
            (run-at-time 0.5 nil fn buffer deadline))
      (when cancel-on-input
        (add-hook 'pre-command-hook #'my/claude-code--cancel-naming nil t))))

  (defun my/claude-code--name-session-when-ready (buffer deadline)
    "Rename the Claude session in BUFFER to its instance name once it is ready.
Re-reads the name each time, so renaming the buffer by hand while waiting
wins.  Gives up at DEADLINE rather than typing into a terminal that never
came up."
    (when (buffer-live-p buffer)
      (let ((name (claude-code--extract-instance-name-from-buffer-name
                   (buffer-name buffer))))
        (cond
         ((or (null name) (equal name my/claude-code--unnamed-instance)) nil)
         ((my/claude-code--session-ready-p buffer)
          ;; Reported, not signalled: this runs from a timer, and can run
          ;; synchronously inside `claude-code-start-hook', where an error
          ;; would abort the rest of session startup.
          (condition-case err
              (let ((before (my/claude-code--scraped-session-name buffer)))
                (my/claude-code-rename name buffer)
                ;; Session names are unique per machine, so the CLI may answer
                ;; with a different one than it was asked for. The buffer was
                ;; renamed before the send, so without reading back it would
                ;; hold a name no session has -- the divergence this exists to
                ;; remove. `before' is what the divider showed beforehand, so a
                ;; read that lands before the redraw is not mistaken for the
                ;; answer and followed back to the old name.
                (my/claude-code--reconcile-after-rename
                 buffer name before
                 (+ (float-time) my/claude-code-session-ready-timeout)))
            (error (message "Not naming the session %s: %s"
                            name (error-message-string err)))))
         ((> (float-time) deadline)
          (message "Claude session in %s never became ready; not renaming to %s"
                   (buffer-name buffer) name))
         (t
          (my/claude-code--poll-again
           #'my/claude-code--name-session-when-ready buffer deadline t))))))

  (defun my/claude-code--resuming-p (&optional buffer)
    "Non-nil if the session in BUFFER continues an existing conversation.
Read from the command line of the process actually spawned, rather than
from the arguments `claude-code--start' was called with.  That needs no
advice, so it cannot be broken by a change to that function's signature
or by the start hook moving out of its dynamic extent -- and when it
cannot tell, it says nothing rather than guessing \"new\", which is the
direction that types into the resume picker."
    (when-let* ((proc (get-buffer-process (or buffer (current-buffer)))))
      (let* ((command (mapconcat #'identity (process-command proc) " "))
             ;; The process is spawned through `sh -c "... exec claude ARGS"',
             ;; so match only from the exec onwards. Scanning the whole line
             ;; would see the shell's own `-c' and call every session a resume.
             (args (if (string-match "\\bexec\\b" command)
                       (substring command (match-end 0))
                     command)))
        ;; Long, short and =VALUE forms, since a miss falls through to the
        ;; create branch -- the one that types into the picker.
        (string-match-p
         "\\(?:^\\| \\)\\(?:--\\(?:resume\\|continue\\)\\(?:[ =]\\|$\\)\\|-[rc]\\(?: \\|$\\)\\)"
         args))))

  (defcustom my/claude-code-adopt-session-name t
    "Whether resuming a session renames its buffer to the session's name."
    :type 'boolean
    :group 'my/claude-code-naming)

  (defconst my/claude-code--session-name-regexp
    "^─+ \\([^ \n─][^\n─]*?\\) ─+\n❯"
    "Match the session name on the divider directly above the composer.
Anchoring to the composer prompt rather than scanning for any rule is
what keeps prose out: a line like `─── Summary of changes ───' in
Claude's own output is structurally identical to a name-bearing divider,
and only its position distinguishes them.  The captured name may not
itself contain `─', which rejects a multi-segment status line.")

  (defun my/claude-code--scraped-session-name (buffer)
    "Return the session name Claude is displaying in BUFFER, or nil.
Searches backward, so the newest composer wins when a resumed transcript
has replayed several dividers into view."
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (save-excursion
          (goto-char (point-max))
          (when (re-search-backward
                 my/claude-code--session-name-regexp
                 (max (point-min) (- (point-max) my/claude-code--scrape-tail)) t)
            (let ((name (string-trim (match-string-no-properties 1))))
              (unless (string-empty-p name) name)))))))

  (defun my/claude-code--adopt-session-name (buffer name)
    "Rename BUFFER's instance to NAME, leaving the session alone.
The session already carries NAME; only the Emacs side needs to catch up."
    (condition-case err
        (let (new-name)
          ;; Validate before deriving, as `my/claude-code-rename' does, so a bad
          ;; name reports itself rather than as a complaint about the buffer.
          (my/claude-code--check-instance-name name)
          (setq new-name (my/claude-code--rename-to (buffer-name buffer) name))
          (if-let* ((clash (get-buffer new-name)))
              (unless (eq clash buffer)
                (message "Not adopting session name %s: %s already exists"
                         name new-name))
            (with-current-buffer buffer (rename-buffer new-name))
            (message "Buffer renamed to %s to match the session" new-name)))
      (error (message "Not adopting session name %s: %s"
                      name (error-message-string err)))))

  (defun my/claude-code--adopt-name-when-ready (buffer deadline)
    "Rename BUFFER to the name of the session it resumed, once one appears.
Waiting for a name also waits past the resume picker, which draws a
border but displays no session name."
    (when (buffer-live-p buffer)
      (let ((name (my/claude-code--scraped-session-name buffer))
            (instance (claude-code--extract-instance-name-from-buffer-name
                       (buffer-name buffer))))
        (cond
         ((and name (equal name instance)) nil)   ; already agree
         (name (my/claude-code--adopt-session-name buffer name))
         ((> (float-time) deadline)
          (message "No session name appeared in %s; leaving it as %s"
                   (buffer-name buffer) (or instance "unnamed")))
         (t (my/claude-code--poll-again
             #'my/claude-code--adopt-name-when-ready buffer deadline))))))

  (defun my/claude-code--sync-names-on-start ()
    "From `claude-code-start-hook', keep the buffer and session names together.
Creating an instance gives its name to the session; resuming takes the
session's name for the buffer.  A resumed session must not be renamed:
its name is the one that was chosen, and `--resume' opens a picker whose
border satisfies the readiness check, so sending there types into the
list and selects an entry nobody chose."
    (let ((deadline (+ (float-time) my/claude-code-session-ready-timeout))
          (proc (get-buffer-process (current-buffer))))
      (cond
       ;; No process to read the command line from, so there is no way to tell a
       ;; new session from a resumed one. Do nothing: guessing "new" is the
       ;; direction that types into the resume picker.
       ((null proc) nil)
       ((my/claude-code--resuming-p (current-buffer))
        (when my/claude-code-adopt-session-name
          ;; The resume picker is driven by a human, so the clock cannot start
          ;; at spawn: choosing a session takes as long as it takes.
          (my/claude-code--adopt-name-when-ready
           (current-buffer)
           (+ (float-time) my/claude-code-resume-ready-timeout))))
       (my/claude-code-name-new-sessions
        (my/claude-code--name-session-when-ready (current-buffer) deadline)))))

  (with-eval-after-load 'claude-code
    ;; Guarded like the sibling features in this file: `run-hooks' in
    ;; `claude-code--start' is bare and the buffer is displayed after it, so an
    ;; error here would leave a session created but never shown.
    (if (fboundp 'claude-code--extract-instance-name-from-buffer-name)
        (add-hook 'claude-code-start-hook #'my/claude-code--sync-names-on-start)
      (warn "claude-code--extract-instance-name-from-buffer-name is missing; \
Claude session naming is inactive")))

;; Run a Claude Code command in a chosen project without visiting it.
  (require 'cl-lib)
  (declare-function claude-code--directory "claude-code")
  (defvar claude-code-command-map)

  (defun my/claude-code--read-project ()
    "Prompt for a project root, as `project-switch-project' does."
    (expand-file-name
     (if (and (boundp 'project-prompter) project-prompter)
         (funcall project-prompter)
       (project-prompt-project-dir))))

  (defun my/claude-code--project-command (key)
    "Return the command KEY names in `claude-code-command-map', or nil.
RET stands for `claude-code', so the commonest case needs no thought."
    (if (member key '([return] [?\r]))
        #'claude-code
      (lookup-key claude-code-command-map key)))

  (defun my/claude-code--read-project-command (name)
    "Read a `claude-code-command-map' key for project NAME; return its command.
Asks again after a key that names no command, so a stray key costs a
retry rather than the whole selection.  C-g quits.

Messages are inhibited while waiting: every Claude session that finishes
a turn posts a \"Claude Ready\" notice, which would otherwise replace
the prompt and leave you facing a silent Emacs that is waiting for a key.
They are still logged to *Messages*."
    (let ((inhibit-message t)
          (note "")
          (cmd nil))
      (while (not (commandp cmd))
        (let ((key (read-key-sequence-vector
                    (format "%sClaude in %s -- command key (RET/c C R i b a): "
                            note name))))
          (when (equal key [?\C-g]) (keyboard-quit))
          (setq cmd (my/claude-code--project-command key))
          (unless (commandp cmd)
            (setq note (format "[%s is not a Claude command] "
                               (key-description key))))))
      cmd))

  (defun my/claude-code-call-in-directory (dir cmd)
    "Call CMD interactively as though invoked from a buffer in DIR.
DIR becomes the session directory for every `claude-code.el' command,
and `default-directory' for anything else that consults it."
    (let ((dir (file-name-as-directory (expand-file-name dir))))
      (cl-letf (((symbol-function 'claude-code--directory) (lambda () dir)))
        (let ((default-directory dir))
          (call-interactively cmd)))))

  (defun my/claude-code-in-project (dir)
    "Prompt for a project, then run a Claude Code command in it.
After choosing, press the `claude-code-command-map' key for the command:
RET or c to start, C to continue, R to resume, i for a new instance,
b for the project's Claude buffer, a to choose an account first.  A
prefix argument passes through to that command."
    (interactive (list (my/claude-code--read-project)))
    (let ((cmd (my/claude-code--read-project-command
                (file-name-nondirectory (directory-file-name dir)))))
      (when (eq cmd #'my/claude-code-in-project)
        (user-error "Already choosing a project"))
      (my/claude-code-call-in-directory dir cmd)))

  (with-eval-after-load 'claude-code
    ;; Ours already being there is a reload, not a conflict.
    (let ((old (lookup-key claude-code-command-map (kbd "P"))))
      (when (and old (not (eq old #'my/claude-code-in-project)))
        (warn "Claude start-in-project is shadowing %s on P" old)))
    (define-key claude-code-command-map (kbd "P") #'my/claude-code-in-project))

;; Claude Code IDE - Enhanced IDE features for Claude Code
(use-package claude-code-ide
  :straight (:type git :host github :repo "manzaltu/claude-code-ide.el")
  :after claude-code
  :config
  (claude-code-ide-mode 1)
  :bind
  ;; Use C-c B prefix for easy access
  (("C-c B m" . claude-code-ide-menu)  ; Main menu entry point
   ("C-c B e" . claude-code-ide-explain-code)
   ("C-c B i" . claude-code-ide-improve-code)
   ("C-c B d" . claude-code-ide-generate-docs)
   ("C-c B t" . claude-code-ide-generate-tests)
   ("C-c B r" . claude-code-ide-refactor)
   ("C-c B f" . claude-code-ide-fix-error)))

(use-package yasnippet
  :hook (prog-mode . yas-minor-mode)
  :config
  (yas-reload-all))

(use-package yasnippet-snippets
  :after yasnippet)

(use-package company
  :after lsp-mode
  :hook (prog-mode . company-mode)
  :custom
  (company-minimum-prefix-length 1)
  (company-idle-delay 0.0))

;; Dockerfile mode for editing Dockerfiles
(use-package dockerfile-mode
  :mode ("Dockerfile\\'" . dockerfile-mode))

;; Docker management from Emacs
(use-package docker
  :bind ("C-c D" . docker)
  :config
  (setq docker-command "docker"))

;; docker compose mode
(use-package docker-compose-mode)

;; Configure Emacs Lisp mode to use spaces instead of tabs
(add-hook 'emacs-lisp-mode-hook
          (lambda ()
            (setq indent-tabs-mode nil)))

;; Also apply to lisp-interaction-mode (used in *scratch* buffer)
(add-hook 'lisp-interaction-mode-hook
          (lambda ()
            (setq indent-tabs-mode nil)))

;; Go Development Configuration

;; go-ts-mode is built in; .go files are remapped to it via
;; major-mode-remap-alist, so hooks must target go-ts-mode.
(use-package go-ts-mode
  :straight (:type built-in)
  :mode "\\.go\\'"
  :hook (go-ts-mode . eglot-ensure)
  :custom
  (go-ts-mode-indent-offset 4)
  :config
  (add-hook 'go-ts-mode-hook
            (lambda ()
              (setq tab-width 4))))

;; Configure Eglot for Go
(with-eval-after-load 'eglot
  ;; Configure gopls settings
  (setq-default eglot-workspace-configuration
                '((:gopls .
                   ((staticcheck . t)           ;; Enable staticcheck linting
                    (matcher . "CaseSensitive")
                    (completeUnimported . t)    ;; Complete unimported packages
                    (usePlaceholders . t)))))   ;; Add parameter placeholders

  ;; Format and organize imports on save
  (defun my/go-mode-setup ()
    "Setup Go mode with formatting and import organization."
    (add-hook 'before-save-hook #'eglot-format-buffer nil t)
    (add-hook 'before-save-hook
              (lambda ()
                (when (eglot-managed-p)
                  (eglot-code-action-organize-imports (point-min) (point-max))))
              nil t))

  (add-hook 'go-ts-mode-hook #'my/go-mode-setup))

;; Ensure Go module projects are detected correctly
(with-eval-after-load 'project
  (defun project-find-go-module (dir)
    "Find Go module root by locating go.mod file."
    (when-let ((root (locate-dominating-file dir "go.mod")))
      (cons 'go-module root)))

  (cl-defmethod project-root ((project (head go-module)))
    (cdr project))

  (add-hook 'project-find-functions #'project-find-go-module))

;; Python Development Configuration

;; Find programs in virtual env bin dir or relay on PATH
(defun efs/find-venv-directory (&optional start-dir)
  "Find .venv directory by traversing up from START-DIR.
If START-DIR is not provided, uses the current project root or default-directory."
  (let ((dir (or start-dir
                 (when (project-current)
                   (project-root (project-current)))
                 default-directory)))
    (while (and dir
                (not (equal dir "/"))
                (not (file-exists-p (expand-file-name ".venv" dir))))
      (setq dir (file-name-directory (directory-file-name dir))))
    (when (and dir (file-exists-p (expand-file-name ".venv" dir)))
      (expand-file-name ".venv" dir))))

(defun efs/get-venv-program (program-name)
  "Get command for PROGRAM-NAME using project's virtualenv.
Returns a list containing the full path if found in virtualenv,
otherwise returns a list with just the program name.
Traverses up the directory tree to find .venv if not in project root."
  (let* ((venv-dir (efs/find-venv-directory))
         (venv-program (when venv-dir
                         (expand-file-name (concat "bin/" program-name) venv-dir))))
    (if (and venv-program (file-executable-p venv-program))
        (list venv-program)
      (list program-name))))

;; Function to activate virtualenv for current project
(defun efs/activate-venv ()
  "Activate the project's virtual environment by adding it to exec-path and PATH.
Traverses up the directory tree to find .venv if not in project root."
  (interactive)
  (let* ((venv-dir (efs/find-venv-directory))
         (venv-bin (when venv-dir
                     (expand-file-name "bin" venv-dir))))
    (when (and venv-bin (file-directory-p venv-bin))
      ;; Add to exec-path for Emacs to find executables
      (setq-local exec-path (cons venv-bin exec-path))
      ;; Update PATH environment variable for subprocesses
      (setenv "PATH" (concat venv-bin path-separator (getenv "PATH")))
      ;; Set VIRTUAL_ENV for tools that check for it
      (setenv "VIRTUAL_ENV" venv-dir)
      (message "Activated virtualenv: %s" venv-dir))))

;; Use treesit-based python mode when available
(use-package python
  :straight (:type built-in)
  :mode ("\\.py\\'" . python-ts-mode)
  :custom
  (python-indent-offset 4)
  ;; Look for .venv by traversing up the directory tree
  (python-shell-virtualenv-root #'efs/find-venv-directory)
  :config
  ;; Function to get the project's virtualenv python
  (defun efs/get-project-python ()
    "Get python executable from project's virtualenv."
    (car (efs/get-venv-program "python")))

  ;; Set python shell interpreter dynamically
  (setq python-shell-interpreter #'efs/get-project-python)
  
  ;; Auto-activate virtualenv when opening Python files
  :hook ((python-mode . efs/activate-venv)
         (python-ts-mode . efs/activate-venv)))

;; Configure eglot for Python
(use-package eglot
  :straight (:type built-in)
  :hook ((python-ts-mode . (lambda ()
                             (efs/activate-venv)
                             (eglot-ensure)))
         (python-mode . (lambda ()
                         (efs/activate-venv)
                         (eglot-ensure))))
  :init (setq eglot-stay-out-of '(flymake))
  :custom
  (eglot-autoshutdown t)  ; Shutdown language server when buffer is closed
  (eglot-send-changes-idle-time 0.1)  ; How quickly to send changes to server
  (eglot-auto-display-help-buffer nil)  ; Don't automatically show help
  (eglot-sync-connect 3)  ; Give server 3 seconds to start
  (eglot-connect-timeout 10)  ; Connection timeout in seconds
  :config
  ;; Function to get virtualenv-aware jedi command
  (defun efs/get-jedi-command (&rest _args)
    "Get the Python language server command using the project's virtualenv.
  Prefers jedi-language-server, then pylsp, then pyls from the venv; falls
  back to a system jedi-language-server."
    (or (seq-some (lambda (name)
                    (let ((prog (car (efs/get-venv-program name))))
                      (when (and prog (file-executable-p prog))
                        (list prog))))
                  '("jedi-language-server" "pylsp" "pyls"))
        (list "jedi-language-server")))

  ;; Replace the default Python server entries with ours
  (setq eglot-server-programs
        (cl-remove-if (lambda (entry)
                        (and (listp (car entry))
                             (or (memq 'python-mode (car entry))
                                 (memq 'python-ts-mode (car entry)))))
                      eglot-server-programs))
  (add-to-list 'eglot-server-programs
               '((python-ts-mode python-mode) . efs/get-jedi-command)))

;; Format Python code with ruff
(use-package reformatter
  :config
  ;; Function to get ruff formatter command
  (defun efs/get-ruff-command ()
    "Get ruff command from virtualenv or global install."
    (car (efs/get-venv-program "ruff")))

  ;; Define formatters for both format and isort
  (reformatter-define ruff-format
    :program (efs/get-ruff-command)
    :args '("format" "-"))

  (reformatter-define ruff-isort
    :program (efs/get-ruff-command)
    :args '("check" "--select" "I" "--fix" "-"))

  ;; Combined formatting function
  (defun ruff-format-and-sort ()
    "Run ruff format and import sorting on current buffer."
    (interactive)
    (ruff-isort-buffer)
    (ruff-format-buffer))

  ;; Hook to run both on save
  :hook ((python-ts-mode . (lambda ()
                             (add-hook 'before-save-hook #'ruff-format-and-sort nil t)))
         (python-mode . (lambda ()
                          (add-hook 'before-save-hook #'ruff-format-and-sort nil t)))))

;; Configure pytest integration
(use-package python-pytest
  :after python
  :custom
  (python-pytest-confirm t)
  :bind
  (:map python-ts-mode-map
        ("C-c C-x t" . python-pytest-dispatch))
  (:map python-mode-map
        ("C-c C-x t" . python-pytest-dispatch)))

;; Legacy support for poetry projects
(use-package poetry
  :after python
  :config
  (poetry-tracking-mode))

;; Improved Python docstring editing
(use-package python-docstring
  :hook ((python-ts-mode python-mode) . python-docstring-mode))

;; Advanced Python folding
(use-package origami
  :hook ((python-ts-mode python-mode) . origami-mode))

;; Python Linting Configuration
(use-package flymake
  :straight (:type built-in)
  :custom
  (flymake-fringe-indicator-position 'left-fringe)
  (flymake-suppress-zero-counters t)
  (flymake-start-on-save-buffer t)
  (flymake-no-changes-timeout 0.3)
  :config
  ;; Show flymake diagnostics first in minibuffer
  (setq eldoc-documentation-functions
        (cons #'flymake-eldoc-function
              (remove #'flymake-eldoc-function eldoc-documentation-functions)))
  :hook ((python-ts-mode . flymake-mode)
         (python-mode . flymake-mode)))

(use-package flymake-ruff
  :straight (flymake-ruff :type git :host github :repo "erickgnavar/flymake-ruff")
  :config
  ;; Dynamically set ruff program based on current buffer's project
  (defun efs/setup-flymake-ruff ()
    "Setup flymake-ruff with virtualenv-aware ruff path."
    (setq-local flymake-ruff-program (car (efs/get-venv-program "ruff"))))
  :hook ((python-ts-mode . (lambda ()
                             (efs/setup-flymake-ruff)
                             (flymake-ruff-load)))
         (python-mode . (lambda ()
                          (efs/setup-flymake-ruff)
                          (flymake-ruff-load)))))

;; DAP Mode for debugging
(use-package dap-mode
  :after lsp-mode
  :config
  (dap-auto-configure-mode)
  (require 'dap-python)
  ;; Use debugpy for Python debugging
  (setq dap-python-debugger 'debugpy)
  ;; Get debugpy executable from virtualenv
  (setq dap-python-executable (car (efs/get-venv-program "python")))
  ;; Default to a fixed port
  (setq dap-python-default-debug-port 5678))

;; SQL Mode Configuration
;; Note, you'll need
;; # For Ubuntu/Debian
;; sudo apt install pgformatter
;; # For MacOS
;; brew install pgformatter

;; Basic SQL Mode
(use-package sql
  :straight (:type built-in)
  :mode ("\\.sql\\'" . sql-mode)  ;; Regular mapping, tree-sitter handled by remap
  :init
  ;; Ensure sql-ts-mode is available before use
  (when (and (fboundp 'treesit-language-available-p)
             (treesit-language-available-p 'sql))
    (require 'sql-ts-mode nil t))
  :custom
  (sql-product 'postgres)  ; Default to PostgreSQL
  (sql-indent-offset 2)
  :config
  ;; Log SQL tree-sitter status
  (message "SQL tree-sitter status: language-available=%s, sql-ts-mode-defined=%s"
           (and (fboundp 'treesit-language-available-p)
                (treesit-language-available-p 'sql))
           (fboundp 'sql-ts-mode))
  ;; Load connection configuration if it exists
  (when (file-exists-p (expand-file-name "sql-connections.el" user-emacs-directory))
    (load (expand-file-name "sql-connections.el" user-emacs-directory)))

  ;; Helper function for SQL connections
  (defun efs/sql-connect-preset (name)
    "Connect to a predefined SQL connection by NAME."
    (interactive
     (list
      (completing-read "SQL connection: "
                       (mapcar #'car sql-connection-alist))))
    (let ((connection (assoc name sql-connection-alist)))
      (when connection
        (setq sql-connection-alist (cons connection (delete connection sql-connection-alist)))
        (let ((sql-product (cadr (assoc 'sql-product connection))))
          (sql-connect name)))))

  ;; Helper function to set dialect based on file extension or buffer name
  (defun efs/sql-set-dialect-from-file ()
    "Set SQL dialect based on file extension or buffer name."
    (let ((file-name (buffer-file-name))
          (buffer-name (buffer-name)))
      (cond
       ;; By file extension
       ((and file-name (string-match "\\.psql\\'" file-name)) (sql-set-product 'postgres))
       ((and file-name (string-match "\\.mysql\\'" file-name)) (sql-set-product 'mysql))
       ((and file-name (string-match "\\.sqlite\\'" file-name)) (sql-set-product 'sqlite))
       ;; By buffer naming conventions
       ((and buffer-name (string-match "postgres\\|pg_\\|pgsql" buffer-name)) (sql-set-product 'postgres))
       ((and buffer-name (string-match "mysql" buffer-name)) (sql-set-product 'mysql))
       ((and buffer-name (string-match "sqlite" buffer-name)) (sql-set-product 'sqlite))))))

;; SQLi history configuration
(use-package sql
  :straight (:type built-in)
  :custom
  (sql-input-ring-file-name (expand-file-name "sqli_history" no-littering-var-directory))
  (sql-input-ring-size 1000)
  :hook
  ;; Set dialect on file open
  (sql-mode . efs/sql-set-dialect-from-file)
  (sql-interactive-mode . (lambda ()
                            (toggle-truncate-lines t)
                            (sql-input-ring-load)
                            (add-hook 'kill-buffer-hook 'sql-input-ring-save nil t))))

;; SQL indentation
(use-package sql-indent
  :hook ((sql-mode sql-ts-mode) . sqlind-minor-mode)
  :custom
  (sqlind-basic-offset 2)
  (sqlind-indentation-offsets-alist
   '((select-clause 0)
     (insert-clause 0)
     (delete-clause 0)
     (update-clause 0)
     (select-column-continuation + sqlind-basic-offset)
     (select-join-condition + sqlind-basic-offset)
     (select-table (sqlind-lineup-joins-to-anchor sqlind-basic-offset 1))
     (in-select-clause sqlind-lineup-select-target)
     (in-select-join-condition sqlind-lineup-select-join)
     (in-select-column sqlind-lineup-list-item)
     (select-table-continuation + sqlind-basic-offset))))

;; Enable sqlup-mode for SQL keyword capitalization
(use-package sqlup-mode
  :hook ((sql-mode sql-interactive-mode sql-ts-mode) . sqlup-mode))

;; SQL Mode company integration
(with-eval-after-load 'company
  (add-hook 'sql-mode-hook
            (lambda ()
              (setq-local company-backends
                          (append '(company-keywords company-dabbrev-code)
                                  company-backends))))
  (add-hook 'sql-ts-mode-hook
            (lambda ()
              (setq-local company-backends
                          (append '(company-keywords company-dabbrev-code)
                                  company-backends)))))

;; Format SQL with sqlformat
(use-package sqlformat
  :custom
  (sqlformat-command 'pgformatter)    ; 'sqlformat, 'pgformatter, or 'sqlfluff
  (sqlformat-args '("-s2" "-g"))      ; Arguments for pgformatter
  :hook
  ((sql-mode sql-ts-mode) . (lambda ()
                            (add-hook 'before-save-hook 'sqlformat-buffer nil t))))

(use-package dotenv-mode
  :mode ("\\.env\\(\\..*\\)?\\'" . dotenv-mode))
