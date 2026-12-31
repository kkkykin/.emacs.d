;;; init.el --- Personal Settings -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(unless (bound-and-true-p user-lisp-directory)
  (add-to-list 'load-path (locate-user-emacs-file "user-lisp/")))

(defvar zr-dotfiles-dir (expand-file-name "~/.config"))
(defvar zr-secrets-dir (expand-file-name "~/secrets"))
(defvar zr-emacs-keystore-file (locate-user-emacs-file "modules/android/emacs-keystore"))
(defvar zr-dired-spc-prefix-map (make-sparse-keymap))

(defconst zr-sys-winnt-p (eq system-type 'windows-nt)
  "Windows System.")

(defconst zr-sys-linux-p (eq system-type 'gnu/linux)
  "Linux System.")

(defconst zr-sys-android-p (eq system-type 'android)
  "Android System.")

(defconst zr-sys-android-gui-p (and zr-sys-android-p (display-graphic-p))
  "Android System.")

(use-package emacs
  :hook
  ((text-mode . visual-line-mode)
   (next-error . recenter))
  :bind
  ([remap upcase-word] . upcase-dwim)
  ([remap downcase-word] . downcase-dwim)
  ([remap capitalize-word] . capitalize-dwim)
  :custom
  (elisp-fontify-semantically nil)
  (mode-line-compact t)
  (mode-line-collapse-minor-modes '(completion-preview-mode
                                    subword-mode
                                    whitespace-mode
                                    which-key-mode
                                    abbrev-mode
                                    hs-minor-mode
                                    visual-line-mode))
  (mode-line-frame-identification nil)
  (mode-line-client nil)
  (mode-line-front-space nil)
  (mode-line-end-spaces nil)
  (read-process-output-max (* 1024 1024))
  (inhibit-splash-screen t)
  (indicate-buffer-boundaries 'left)
  (initial-major-mode 'fundamental-mode)
  (disabled-command-function nil)
  (system-time-locale "C")
  (use-dialog-box nil)
  (use-package-enable-imenu-support t)
  (use-package-check-before-init t)
  (use-package-always-defer t)
  (truncate-lines t)
  (mark-ring-max 6)
  (global-mark-ring-max 8)
  (set-mark-command-repeat-pop t)
  (scroll-preserve-screen-position t)
  (scroll-margin 0)
  (scroll-conservatively 97)
  (make-cursor-line-fully-visible nil)
  (blink-matching-paren-highlight-offscreen t)
  (blink-cursor-mode nil)
  (column-number-mode t)
  (shift-select-mode nil)
  (global-prettify-symbols-mode t)
  (prettify-symbols-unprettify-at-point t)
  (use-short-answers t)
  (y-or-n-p-use-read-key t)
  (word-wrap-by-category t)
  (custom-file (expand-file-name "custom.el" user-emacs-directory))
  (what-cursor-show-names t)
  (redisplay-skip-fontification-on-input t)
  (kill-read-only-ok t)
  (kill-do-not-save-duplicates t)
  (duplicate-region-final-position 1)
  (indent-tabs-mode nil)
  (tab-always-indent 'complete)
  (tab-first-completion 'word-or-paren-or-punct)
  (delete-pair-blink-delay nil)
  (tab-width 4)
  (shell-command-dont-erase-buffer 'beg-last-out)
  (async-shell-command-buffer 'rename-buffer)
  (async-shell-command-display-buffer nil)
  (shell-command-default-error-buffer "*Shell Command Error*")
  (mail-user-agent 'gnus-user-agent)
  ;; (mouse-1-click-follows-link -450 "click set point, long press do action")

  ;; long line performance https://emacs-china.org/t/topic/25811/9
  (bidi-display-reordering nil)
  (bidi-inhibit-bpa t)
  (long-line-threshold 1000)
  (large-hscroll-threshold 1000)
  (syntax-wholeline-max 1000)
  :config
  (easy-menu-define zr-menu global-map
    "My useful menu."
    '("zr"
      ["scratch" scratch-buffer]))
  (put 'buffer-file-coding-system 'safe-local-variable 'symbolp)
  (put 'buffer-auto-save-file-name 'safe-local-variable 'null)
  (prefer-coding-system 'utf-8)
  (setenv "PYTHONIOENCODING" "utf-8")
  (set-charset-priority 'unicode))

(use-package zr-process-menu
  :hook (process-menu-mode . zr-process-menu-mode)
  :custom
  (zr-process-menu-omit-regexp "\\`\\(?:server\\|ispell\\)\\(?: <.*>\\)?\\'")
  :bind (:map process-menu-mode-map
              ("(" . zr-process-menu-mode)
              (")" . zr-process-menu-filter)
              ("k" . zr-process-menu-hide)
              ("/" . zr-process-menu-group)
              ("d" . zr-process-menu-delete)))

(use-package zr-data
  :commands (zr-data-read-json zr-data-merge-json-files zr-data-sops-json
                             zr-data-uuid zr-data-generate-password))

(use-package zr-elisp
  :bind (:map emacs-lisp-mode-map ("C-c RET" . zr-elisp-source-url)))

(use-package zr-windows
  :if zr-sys-winnt-p
  :demand t
  :hook (shell-mode . zr-windows-shell-setup)
  :config
  (zr-windows-encoding-mode 1)
  (setq tramp-default-method "sshx"
        grep-program "ug"
        grep-use-null-device nil
        grep-highlight-matches t
        ls-lisp-use-insert-directory-program t
        shr-use-fonts nil)
  (add-to-list 'exec-suffixes ".ps1")
  (when (eq locale-coding-system 'cp936)
    (setq process-coding-system-alist
          `(("cmdproxy" . ,locale-coding-system)
            ("ipconfig" . ,locale-coding-system)
            ("^pandoc$" . utf-8)
            ("findstr" . ,locale-coding-system)
            ("powershell" . (utf-8-with-signature . ,locale-coding-system))
            ("mysql" . utf-8))
          default-process-coding-system (cons 'utf-8-dos locale-coding-system)))
  (with-eval-after-load 'viper
    (add-hook 'viper-vi-state-hook
              (lambda () (when (fboundp 'w32-set-ime-open-status) (w32-set-ime-open-status nil))))))

(use-package zr-android
  :commands (zr-android-adb-activity zr-android-fooview)
  :init
  (when zr-sys-android-p
    (add-hook 'after-init-hook (lambda () (require 'zr-android))))
  :config
  (when zr-sys-android-gui-p
    (zr-android-toolbar-mode 1)
    (add-function :after after-focus-change-function #'zr-android-small-screen-setup)
    (setq select-enable-clipboard nil
          overriding-text-conversion-style nil
          android-pass-multimedia-buttons-to-system t)
    (keymap-set key-translation-map "<delete>" "<escape>")
    (keymap-set key-translation-map "<deletechar>" "<escape>")
    (keymap-global-set "H-x" #'clipboard-kill-region)
    (keymap-global-set "H-c" #'clipboard-kill-ring-save)
    (keymap-global-set "H-v" #'clipboard-yank))
  (when zr-sys-android-p
    (with-eval-after-load 'which-func (setq which-func-display 'header))
    (setq tramp-ssh-controlmaster-options
          (concat "-o ControlMaster=auto "
                  "-o ControlPath=" temporary-file-directory "t.%%C "
                  "-o ControlPersist=no"))
    (add-hook 'dired-mode-hook #'dired-hide-details-mode)))

(use-package zr-termux
  :after tramp :demand t
  :commands (zr-termux-battery zr-termux-notifications zr-termux-wifi-info
                              zr-termux-wifi-scan zr-termux-toast zr-termux-notify)
  :config
  (zr-termux-configure-tramp '(:application tramp :protocol "sshx" :user "t")))

;; [[https://github.com/yilkalargaw/emacs-native-snippets]]
(use-package tempo
  :bind
  ("M-g M-n" . 'tempo-forward-mark)
  ("M-g M-p" . 'tempo-backward-mark)
  (:repeat-map zr-tempo-repeat-map
               ("n" . tempo-forward-mark)
               ("p" . tempo-backward-mark)))

(use-package mode-local
  :autoload
  (mode-local-bind
   setq-mode-local))

(use-package multisession
  :init
  (when (and (sqlite-available-p)
             (version< "3.40" (sqlite-version)))
    (setq multisession-storage 'sqlite)))

(use-package zr-face
  :if (locate-library "zr-face")
  :demand t
  :config
  (dolist (m '(tsdh-light
               adwaita
               dichromacy))
    (push m zr-face-theme-disabled-list))
  (setq zr-face-fonts-list
        (cl-delete-if
         (lambda (font)
           (member (car font)
                   '("小赖字体 等宽 SC"
                     "小賴字體 等寬 SC"
                     "Maple Mono NF CN"
                     "UnifontExMono"
                     "Unifont-JP")))
         zr-face-fonts-list))
  (let ((func '(zr-face-font-find-available-font
                zr-face-theme-list-update)))
    (dolist (f func) (add-hook 'server-after-make-frame-hook f))
    (when (display-graphic-p)
      (dolist (f func) (add-hook 'window-setup-hook f))))

  (let ((hook (pcase system-type
                ('android 'window-setup-hook)
                (_ 'server-after-make-frame-hook))))
    (add-hook hook #'zr-face-appearance-setup 50)))

(use-package zr-proxy
  :if (locate-library "zr-proxy")
  :autoload zr-proxy-transform-url
  :config
  (let ((main-domain (auth-source-pick-first-password :host "mydomain" :user "main"))
        (siteproxy (car (auth-source-search :host "" :user "siteproxy"))))
    (setq zr-proxy-xget-base-url (concat "https://xget." main-domain)
          zr-proxy-transform-alist
          `(("^https?://github\\.com/.+"
             . ,(format "https://hub.%s/\\&" main-domain))
            ("^\\(https?\\)://\\(lite\\.duckduckgo\\.com/.*\\)"
             . ,(format "https://%s/%s/\\1/\\2"
                        (plist-get siteproxy :host)
                        (auth-info-password siteproxy)))))))

(use-package zr-http
  :if (locate-library "zr-http")
  :config
  (setq zr-http-default-options
        (lambda (url)
          (when-let* ((mydomain (auth-source-pick-first-password :host "mydomain" :user "main"))
                      ((string-suffix-p mydomain (url-host (url-generic-parse-url url))))
                      (domain-header-pass (split-string (auth-source-pick-first-password :host mydomain :user "header") ":")))
            `(:headers (,(cons (car domain-header-pass) (cadr domain-header-pass))))))))

(use-package zr-rclone
  :if (locate-library "zr-rclone")
  :commands
  (zr-rclone))

(use-package touch-screen
  :if zr-sys-android-gui-p)

(use-package minibuffer
  :custom
  (enable-recursive-minibuffers t)
  (resize-mini-windows t)
  (history-delete-duplicates t)
  (read-file-name-completion-ignore-case t)
  (completion-styles '(initials partial-completion flex))
  (completion-cycle-threshold 10)
  (completions-max-height 20)
  (completions-detailed t)
  (completions-group t)

  ;; ver 30
  (minibuffer-visible-completions t)
  (minibuffer-regexp-mode t)
  (completions-sort 'historical)

  ;; ver 31
  (completion-pcm-leading-wildcard nil)
  :hook
  ((emacs-startup . minibuffer-electric-default-mode)
   (emacs-startup . savehist-mode))
  :bind
  ( :map completion-in-region-mode-map
    ("M-n" . minibuffer-next-completion)
    ("M-p" . minibuffer-previous-completion))
  :config
  ;; Emacs 32 suppresses the extra Completions popup for icomplete-in-buffer.
  (when (< emacs-major-version 32)
    (advice-add 'completion-at-point :after #'minibuffer-hide-completions)))

(use-package icomplete
  :hook
  ((emacs-startup . fido-mode)
   (icomplete-minibuffer-setup
    . (lambda () (kill-local-variable 'completion-styles))))
  :custom
  (icomplete-in-buffer t))

(use-package completion-preview
  :bind
  ( :map completion-preview-active-mode-map
    ("M-n" . completion-preview-next-candidate)
    ("M-p" . completion-preview-prev-candidate)
    ([remap forward-word] . completion-preview-insert-word)
    ([remap forward-sexp] . completion-preview-insert-sexp))
  :hook (prog-mode inferior-emacs-lisp-mode)
  :config
  (add-hook 'completion-preview-inhibit-functions
            (lambda (&rest _) (and (featurep 'repeat) repeat-in-progress)))
  (unless zr-sys-winnt-p
    (add-hook 'eshell-mode-hook #'completion-preview-mode)))

(use-package pp
  :bind
  ("M-ESC :" . pp-eval-expression)
  ([remap eval-last-sexp] . pp-eval-last-sexp))

(use-package replace
  :custom
  (query-replace-show-preview 'both))

(use-package viper
  :init
  (setq viper-custom-file-name (locate-user-emacs-file "user-lisp/zr-viper.el")
        viper-inhibit-startup-message t
        viper-expert-level 5
        viper-vi-style-in-minibuffer nil
        viper-vi-state-cursor-color nil
        viper-buffer-search-char ?*
        viper-case-fold-search t
        viper-shift-width 2
        viper-auto-indent t
        viper-electric-mode t
        viper-ex-style-motion nil
        viper-ex-style-editing nil
        viper-ESC-moves-cursor-back nil
        viper-mode t)
  :hook (window-setup
         (( calc-embedded-mode
            change-log-mode
            gnus-article-mode
            edebug-mode
            org-mode
            org-capture-mode
            log-edit-mode)
          . viper-change-state-to-insert))
  :bind
  ( :map viper-insert-global-user-map
    ("C-t" . viper-exec-key-in-emacs)
    ("C-d" . viper-exec-key-in-emacs)
    ("C-v" . viper-exec-key-in-emacs)
    ("C-w" . viper-exec-key-in-emacs)
    ("C-\\" . viper-exec-key-in-emacs)
    ("DEL" . viper-exec-key-in-emacs)
    ("<backspace>" . viper-exec-key-in-emacs)
    ("RET" . viper-exec-key-in-emacs))
  ( :map viper-vi-global-user-map
    ("C-u" . viper-exec-key-in-emacs)
    ("C-v" . viper-exec-key-in-emacs)
    ("C-\\" . viper-exec-key-in-emacs)
    ("C-f" . follow-scroll-up)
    ("C-b" . follow-scroll-down)
    :prefix "C-w"
    :prefix-map zr-viper-cw-prefix-map
    ("h" . windmove-left)
    ("l" . windmove-right)
    ("k" . windmove-up)
    ("j" . windmove-down)
    :prefix "g"
    :prefix-map zr-viper-vi-g-prefix-map
    ("g" . beginning-of-buffer)
    ("cc" . comment-line)
    ("t" . tab-line-switch-to-next-tab)
    ("T" . tab-line-switch-to-prev-tab)
    :prefix "SPC"
    :prefix-map zr-viper-vi-spc-prefix-map
    ("d" . duplicate-dwim)
    ("f" . org-open-at-point-global)
    ("L" . org-insert-link-global)
    ("r" . re-builder)
    ("R" . rename-visited-file)
    ("t" . transpose-sentences)
    ("T" . transpose-paragraphs)
    ("p" . viper-prev-destructive-command)
    ("n" . viper-next-destructive-command)
    :prefix "z"
    :prefix-map zr-viper-vi-z-prefix-map
    ("z" . recenter)
    ("T" . transpose-regions))
  ( :map viper-dired-modifier-map
    ("/" . (lambda (&rest args)
             (interactive "P")
             (apply (if (eq major-mode 'wdired-mode)
                        #'viper-exec-key-in-emacs #'viper-search-forward)
                    args)))
    (":" . nil))
  (:repeat-map zr-viper-insert-repeat-map
               ("p" . viper-insert-prev-from-insertion-ring)
               ("n" . viper-insert-next-from-insertion-ring))
  (:repeat-map zr-viper-vi-repeat-map
               ("p" . viper-prev-destructive-command)
               ("n" . viper-next-destructive-command))
  :custom
  (viper-want-ctl-h-help t)
  (viper-no-multiple-ESC nil)
  (ex-cycle-other-window nil)
  (viper-syntax-preference 'emacs)
  :custom-face
  (viper-minibuffer-emacs ((t (:background nil :foreground nil))))
  :config
  (setq viper-vi-state-id nil))

(use-package zr-viper
  :after viper :demand t
  :custom
  (zr-viper-ex-commands '(("tabe" (tab-new)) ("tabc" (tab-close)) ("w" (zr-viper-save))))
  :bind (:map viper-vi-global-user-map
              (":" . zr-viper-ex)
              ([remap org-open-at-point-global] . zr-org-babel-execute-nearby))
  :config
  (setopt viper-major-mode-modifier-list
          (append '((sql-interactive-mode insert-state viper-comint-mode-modifier-map)
                    (sql-interactive-mode vi-state viper-comint-mode-modifier-map)
                    (eshell-mode insert-state viper-comint-mode-modifier-map)
                    (eshell-mode vi-state viper-comint-mode-modifier-map)
                    (inferior-python-mode insert-state viper-comint-mode-modifier-map)
                    (inferior-python-mode vi-state viper-comint-mode-modifier-map))
                  viper-major-mode-modifier-list))
  (setq viper-insert-state-mode-list
        (append viper-insert-state-mode-list '(apropos-mode log-view-mode vc-dir-mode)
                viper-emacs-state-mode-list)
        viper-emacs-state-mode-list nil)
  (dolist (mode '(diff-mode dun-mode outline-mode reb-mode sql-interactive-mode))
    (setq viper-vi-state-mode-list (delq mode viper-vi-state-mode-list))
    (add-to-list 'viper-insert-state-mode-list mode)))

(use-package help
  :custom
  (help-window-select t "Switch to help buffers automatically")
  (help-window-keep-selected t)
  (help-enable-symbol-autoload t)
  (help-enable-variable-value-editing t)
  (three-step-help t)
  (apropos-sort-by-scores t)
  :bind
  (:map help-map
        ("A" . 'apropos-user-option)
        ("V" . 'apropos-value)
        ("D" . 'info-apropos)
        ("M" . 'describe-keymap)
        ("z" . 'shortdoc)
        ("Z" . 'apropos-library))
  :config
  (temp-buffer-resize-mode))

(use-package eldoc
  :custom
  (eldoc-minor-mode-string nil)
  (eldoc-echo-area-prefer-doc-buffer t)
  (eldoc-documentation-strategy 'eldoc-documentation-compose-eagerly))

(use-package man
  :custom
  (Man-support-remote-systems t)
  (Man-switches "-a"))

(use-package info
  :custom
  (Info-directory-list (cons (expand-file-name "info" user-emacs-directory)
                             Info-directory-list)))

(use-package bookmark
  :custom
  (bookmark-save-flag 1)
  :config
  (defun zr-bookmark-add-common ()
    (let (mb bookmark-save-flag)
      ;; eww
      (pcase-dolist (`(,name . ,loc)
                     '(("mpv" . "https://mpv.io/manual/master/")))
        (let ((name (concat "eww/" name)))
          (push (cons name `((location . ,loc)
                             (handler . eww-bookmark-jump)))
                mb)))
      ;; webdav
      (when (and (require 'zr-tramp-webdav nil t)
                 (require 'auth-source-pass nil t))
        (save-match-data
          (dolist (auth (auth-source-pass-entries))
            (when (string-match "^webdav/\\([^/]+\\)/\\([^/]+\\)$" auth)
              (let* ((host (match-string 1 auth))
                     (user (match-string 2 auth))
                     (filename
                      (format "/webdavs:%s@%s:%s"
                              user
                              host
                              (cond
                               ((member host '("cloud.disroot.org"))
                                (format "/remote.php/dav/files/%s/" user))
                               ((string= "app.koofr.net" host) "/dav/Koofr/")
                               (t "/dav/")))))
                (push (cons auth `((filename . ,filename)
                                   (position . 1)))
                      mb))))))
      (pcase-dolist (`(,name . ,prop) mb)
        (bookmark-store name prop nil))))
  (add-hook 'bookmark-after-load-file-hook #'zr-bookmark-add-common)
  (bookmark-maybe-load-default-file)
  (zr-bookmark-add-common))

(use-package cua-base
  :hook (emacs-startup . cua-mode)
  :custom
  (cua-enable-cua-keys nil "cua-selection-mode")
  (cua-rectangle-mark-key [(control ~)])
  (cua-prefix-override-inhibit-delay 0.3)
  (cua-delete-selection nil))

(use-package pixel-scroll
  :hook window-setup
  :custom
  (pixel-scroll-precision-large-scroll-height 60)
  (pixel-scroll-precision-interpolation-factor 8.0))

(use-package display-fill-column-indicator
  :unless zr-sys-android-p
  :hook prog-mode
  :custom
  (display-fill-column-indicator-character ?\u254e))

(use-package time :defer 9
  :unless zr-sys-android-p
  :custom
  (display-time-24hr-format t)
  (display-time-use-mail-icon t)
  (display-time-default-load-average nil)
  :config
  (display-time))

(use-package battery :defer 10
  :unless zr-sys-android-p
  :config
  (when (and battery-status-function
             (not (string= "N/A"
                           (battery-format "%B"
                                           (funcall battery-status-function)))))
    (display-battery-mode 1)))

(use-package hl-line
  ;; maybe break table.el based on text-mode
  ;; :hook (org-mode prog-mode comint-mode)
  :hook (emacs-startup . global-hl-line-mode)
  ;; :custom
  ;; (global-hl-line-sticky-flag t)
  )

(use-package display-line-numbers
  :unless zr-sys-android-p
  :custom
  (display-line-numbers-type 'relative))

(use-package subword
  :unless zr-sys-android-p
  :hook prog-mode)

(use-package glasses
  :unless zr-sys-android-p
  ;; :hook prog-mode
  :custom
  (glasses-uncapitalize-p t)
  (glasses-separate-parentheses-p nil))

(use-package re-builder
  :custom
  (reb-re-syntax 'string)
  :bind
  (:repeat-map zr-re-builder-repeat-mode
               ("s" . reb-next-match)
               ("r" . reb-prev-match)))

(use-package isearch
  :custom
  (search-ring-max 26)
  (regexp-search-ring-max 26)
  (isearch-lazy-count t)
  (isearch-allow-motion t)
  (isearch-allow-scroll t)
  (isearch-yank-on-move 'shift)
  (isearch-repeat-on-direction-change t))

;; https://github.com/VernonGrant/discovering-emacs/blob/main/show-notes/4-using-whitespace-mode.md
(use-package whitespace
  ;; :hook (emacs-startup . global-whitespace-mode)
  :custom
  (whitespace-style
   '(face empty spaces tabs newline trailing tab-mark newline-mark))
  (whitespace-space-regexp "\\(^ +\\| +$\\)")
  (whitespace-display-mappings
   '((space-mark ?\ [?·] [?.])
     (space-mark ?\  [?¤] [?_])
     (space-mark ?​ [?‸] [?.])
     (newline-mark ?\n [?¬ ?\n] [?$ ?\n])
     (newline-mark ?\r [?¶] [?#])
     (tab-mark ?\t [?» ?\t] [?> ?\t])))
  (whitespace-global-modes
   '(not shell-mode
         help-mode
         magit-mode
         magit-diff-mode
         ibuffer-mode
         dired-mode
         occur-mode))
  (whitespace-action '(report-on-bogus))
  :init
  (put 'whitespace-action 'safe-local-variable 'null))

(use-package files
  :custom
  (safe-local-variable-directories '())
  (save-abbrevs 'silently)
  (kept-new-versions 3)
  (kept-old-versions 1)
  (version-control t)
  (delete-old-versions t)
  (backup-directory-alist
   `((".*" . ,temporary-file-directory)))
  (auto-save-file-name-transforms
   `((".*" ,temporary-file-directory t)))
  :config
  (dolist (m '(("[^/]\\.dired\\'" . dired-virtual-mode)
               ("/hosts\\'" . conf-mode)))
    (add-to-list 'auto-mode-alist m)))

(use-package tmm
  :custom
  (tmm-shortcut-words nil)
  (tmm-shortcut-inside-entry t)
  (tmm-completion-prompt nil)
  :config
  (setf (alist-get 'eager-display (alist-get 'tmm completion-category-overrides)) nil))

(use-package tooltip
  :custom
  (tooltip-mode nil))

(use-package tool-bar
  :if zr-sys-android-gui-p
  :custom
  (tool-bar-button-margin 12)
  (tool-bar-position 'bottom)
  :config
  (modifier-bar-mode))

(use-package imenu
  :custom
  (imenu-flatten 'prefix))

(use-package speedbar
  :init
  (define-key zr-menu [speedbar]
              '(menu-item "speedbar" speedbar))
  :config
  (unless zr-sys-android-gui-p
    (setq speedbar-prefer-window t))
  (setopt speedbar-supported-extension-expressions
          (append '(".sql")
                  speedbar-supported-extension-expressions)))

(use-package zr-speedbar
  :after speedbar
  :bind (:map speedbar-file-key-map
              ("=" . zr-speedbar-diff) ("(" . zr-speedbar-show-all)))

(use-package electric
  :custom
  (electric-layout-rules '())
  :config
  (electric-layout-mode))

(use-package elec-pair
  :hook (after-init . electric-pair-mode)
  :custom
  (electric-pair-inhibit-predicate 'electric-pair-conservative-inhibit)
  :config
  (dolist (pair '((?’ . ?‘) (?” . ?“)))
    (add-to-list 'electric-pair-pairs pair))
  (define-advice electric-pair--insert
      (:around (orig-fn c &rest args) fix-curved-quotes)
    "ref: https://emacs-china.org/t/electric-pair/16403/7"
    (if-let* ((qpair (rassoc c electric-pair-pairs))
              ((> (car qpair) (cdr qpair))))
        (run-with-timer 0 nil `(lambda () (backward-char 1) (insert ,c)))
      (apply orig-fn c args))))

(use-package windmove
  :unless zr-sys-android-p
  :hook emacs-startup
  :custom
  (windmove-wrap-around t)
  (windmove-allow-all-windows t))

(use-package server
  :config
  (unless server-process
    (server-start)))

(use-package autorevert
  :custom
  (auto-revert-mode-text " AR")
  (auto-revert-remote-files nil))

(use-package diff
  :custom
  (diff-refine-nonmodified t)
  (diff-add-log-use-relative-names t))

(use-package grep
  :custom
  (grep-use-headings t)
  :config
  (when zr-sys-winnt-p
    (when-let* ((sys32-path "C:/WINDOWS/system32")
                (exec-path (cl-remove sys32-path exec-path
                                      :test #'string-equal-ignore-case))
                (find (executable-find "find")))
      (setq find-program find))))

(use-package xref
  :init
  (put 'tags-table-list 'safe-local-variable 'listp)
  (put 'xref-etags-mode 'safe-local-eval-function t)
  :custom
  (xref-history-storage 'xref-window-local-history)
  (xref-auto-jump-to-first-xref 'move)
  (tags-revert-without-query t)
  (tags-add-tables nil)
  :config
  (when (string= grep-program "ug")
    (setq xref-search-program 'ugrep)
    (when zr-sys-winnt-p
      (setf (alist-get 'ugrep xref-search-program-alist)
            "xargs -0 -s 10000 ugrep <C> -nsH -e <R>"))))

(use-package etags-regen
  :unless zr-sys-android-p
  :custom
  (etags-regen-tags-file "_tags")
  (etags-regen-regexp-alist
   '((("lisp")
      "/(use-package[ \t]+\\([a-zA-Z0-9\\-]+\\)/usep\\/\\1/")
     (("none")
      "/^\\*+ \\(.+\\)/oh\\/\\1/"
      "/^#\\+name: \\(.+\\)/ob\\/\\1/i")))
  :config
  (let ((options (seq-filter
                  (lambda (s) (string-prefix-p "-" s))
                  (process-lines etags-regen-program "--help"))))
    (dolist (option '("--no-fallback-lang"))
      (when (member option options)
        (add-to-list 'etags-regen-program-options option)))))

(use-package quickurl)

(use-package abbrev
  :custom
  (abbrev-suggest t)
  :config
  (setf (cadr (assq 'abbrev-mode minor-mode-alist)) " A"))

(use-package skeleton
  :custom
  (skeleton-further-elements '((abbrev-mode nil)))
  (skeleton-pair t))

;; [[info:autotype]]
(use-package auto-insert
  :unless zr-sys-android-p
  :hook emacs-startup
  :custom
  (auto-insert-directory (file-name-concat user-emacs-directory "insert/"))
  :config
  (dolist (template
           '(((makefile-mode . "cmake_launcher") . "cmake.make")
             (("\\.bash\\'" . "trap error") . "trap.bash")))
    (add-to-list 'auto-insert-alist template)))

(use-package auth-source
  :custom
  (auth-source-cache-expiry (* 60 60 24))
  (auth-source-pass-extra-query-keywords t)
  (auth-source-pass-port-separator "#")
  :config
  (when (executable-find "gopass")
    (auth-source-pass-enable)

    (define-advice auth-source-pass-entries (:around (orig-fn &rest args) symlink)
      "Follow-symlinks."
      (let ((orig-dfr (symbol-function #'directory-files-recursively)))
        (cl-letf (((symbol-function #'directory-files-recursively)
                   (lambda (dir regexp &optional include predicate _follow)
                     (funcall orig-dfr dir regexp include predicate t))))
          (apply orig-fn args))))

    (defun zr-auth-source-pass-entry-info (entry)
      "Extract host/user/port from auth-source-pass ENTRY without decrypting."
      (let* ((parts (split-string entry "/"))
             (host-port (nth 1 parts))
             (user (car (last parts)))
             host port)
        (when host-port
          (if-let* ((pos (string-match
                          (regexp-quote auth-source-pass-port-separator)
                          host-port)))
              (setq host (substring host-port 0 pos)
                    port (substring host-port
                                    (+ pos
                                       (length auth-source-pass-port-separator))))
            (setq host host-port)))
        (list host user port)))

    (define-advice auth-source-pass--find-match-many
        (:around (orig-fn hosts users ports &rest args)
                 fix-host-match)
      "Normalize HOSTS and optimize empty HOSTS lookup."
      (let (norm-hosts url-users url-ports)

        (if (equal hosts '(""))
            ;; 无 hosts 时，从文件名索引 host/user/port
            (dolist (entry (auth-source-pass-entries))
              (pcase-let ((`(,host ,user ,port)
                           (zr-auth-source-pass-entry-info entry)))

                (when (and host
                           ;; user 过滤
                           (or (null users)
                               (member user users))
                           ;; port 过滤
                           (or (null ports)
                               (member port ports)))
                  (push host norm-hosts))))

          ;; 有 hosts 时，保留原来的 URL disambiguation 行为
          (dolist (h hosts)
            (pcase-let ((`(,nh ,u ,p)
                         (auth-source-pass--disambiguate h)))
              (push nh norm-hosts)
              (when u
                (push u url-users))
              (when (and p (not (equal "443" p)))
                (push p url-ports)))))

        ;; 保持原来的优先级：
        ;; 显式 users/ports > URL 中解析出的 users/ports
        (apply orig-fn
               (delete-dups (nreverse norm-hosts))
               (or users (delete-dups (nreverse url-users)))
               (or ports (delete-dups (nreverse url-ports)))
               args)))

    (setopt auth-source-pass-filename
            (car (process-lines "gopass" "config" "mounts.path")))))

(use-package copyright)
(use-package executable)
(use-package time-stamp)

(use-package happie-exp
  :bind
  ([remap dabbrev-expand] . hippie-expand))

(use-package desktop
  :hook (emacs-startup . desktop-save-mode)
  :custom
  (desktop-restore-frames nil)
  (desktop-restore-eager nil)
  (desktop-auto-save-timeout 600))

;; https://karthinks.com/software/a-consistent-structural-editing-interface/
;; https://karthinks.com/software/persistent-prefix-keymaps-in-emacs/
(use-package repeat
  :hook emacs-startup
  :custom
  (repeat-exit-key "RET")
  (repeat-exit-timeout 10)
  (repeat-echo-function #'repeat-echo-mode-line)
  :bind
  (:repeat-map page-navigation-repeat-map
               :exit
               ("n" . narrow-to-page))
  (:repeat-map comint-repeat-map
               ("n" . comint-next-prompt)
               ("p" . comint-previous-prompt)
               :exit
               ("m" . comint-copy-old-input))
  (:repeat-map other-window-repeat-map
               ("<backspace>" . kill-buffer)
               ("S-<backspace>" . kill-buffer-and-window)
               ("<left>" . windmove-delete-left)
               ("<right>" . windmove-delete-right)
               ("<up>" . windmove-delete-up)
               ("<down>" . windmove-delete-down)
               ("C-<left>" . windmove-swap-states-left)
               ("C-<right>" . windmove-swap-states-right)
               ("C-<up>" . windmove-swap-states-up)
               ("C-<down>" . windmove-swap-states-down)
               ("h" . windmove-display-left)
               ("l" . windmove-display-right)
               ("k" . windmove-display-up)
               ("j" . windmove-display-down)
               ("f" . windmove-display-new-frame)
               ("t" . windmove-display-new-tab)
               ("0" . delete-window)
               ("<" . scroll-left)
               (">" . scroll-right)
               ("v" . scroll-other-window)
               ("V" . scroll-other-window-down)
               :exit
               ("1" . delete-other-windows)
               ("b" . switch-to-buffer))
  :config
  (defvar-keymap zr-structure-repeat-map
    :repeat (:enter ( treesit-beginning-of-defun beginning-of-defun
                      treesit-end-of-defun end-of-defun
                      indent-pp-sexp prog-indent-sexp
                      c-beginning-of-defun c-end-of-defun
                      c-awk-beginning-of-defun c-awk-end-of-defun
                      python-nav-backward-up-list backward-up-list
                      python-shell-send-defun eval-defun))
    "r" #'raise-sexp
    "i" (lambda ()
          (interactive)
          (setq repeat-map 'zr-structure-repeat-map)
          (pcase major-mode
            ('emacs-lisp-mode (indent-pp-sexp))
            (_ (prog-indent-sexp))))
    "k" #'kill-sexp
    "<backspace>" #'backward-kill-sexp
    "DEL" #'backward-kill-sexp
    "SPC" #'mark-sexp
    "@" #'mark-sexp
    "t" #'transpose-sexps
    "s" #'delete-pair
    "(" #'insert-parentheses
    "'" (lambda ()
          (interactive)
          (setq repeat-map 'zr-structure-repeat-map)
          (insert-pair nil ?\' ?\'))
    "\"" (lambda ()
           (interactive)
           (setq repeat-map 'zr-structure-repeat-map)
           (insert-pair nil ?\" ?\"))
    "<" (lambda ()
          (interactive)
          (setq repeat-map 'zr-structure-repeat-map)
          (insert-pair nil ?\< ?\>))
    "[" (lambda ()
          (interactive)
          (setq repeat-map 'zr-structure-repeat-map)
          (insert-pair nil ?\[ ?\]))
    "{" (lambda ()
          (interactive)
          (setq repeat-map 'zr-structure-repeat-map)
          (insert-pair nil ?\{ ?\}))
    "/" #'undo
    "w" #'hs-show-all
    "z" #'hs-hide-all
    "c" #'hs-toggle-hiding
    "u" (lambda ()
          (interactive)
          (setq repeat-map 'zr-structure-repeat-map)
          (pcase major-mode
            ((guard (memq major-mode '(python-ts-mode)))
             (python-nav-backward-up-list))
            (_ (backward-up-list))))
    "d" #'down-list
    "n" #'forward-list
    "p" #'backward-list
    "f" #'forward-sexp
    "b" #'backward-sexp
    "a" (lambda ()
          (interactive)
          (setq repeat-map 'zr-structure-repeat-map)
          (pcase major-mode
            ((guard (memq major-mode '(python-ts-mode)))
             (treesit-beginning-of-defun))
            ((guard (memq major-mode '(c++-mode c-mode)))
             (c-beginning-of-defun))
            ('awk-mode
             (c-awk-beginning-of-defun))
            (_ (beginning-of-defun))))
    "e" (lambda ()
          (interactive)
          (setq repeat-map 'zr-structure-repeat-map)
          (pcase major-mode
            ((guard (memq major-mode '(python-ts-mode)))
             (treesit-end-of-defun))
            ((guard (memq major-mode '(c++-mode c-mode)))
             (c-end-of-defun))
            ('awk-mode
             (c-awk-end-of-defun))
            (_ (end-of-defun))))
    "x" (lambda ()
          (interactive)
          (setq repeat-map 'zr-structure-repeat-map)
          (pcase major-mode
            ((guard (memq major-mode '(python-ts-mode)))
             (python-shell-send-defun))
            (_ (call-interactively #'eval-defun)))))
  (keymap-unset comint-repeat-map "C-n")
  (keymap-unset comint-repeat-map "C-p")
  )

(use-package elide-head
  :unless zr-sys-android-p
  :hook prog-mode)

;; https://karthinks.com/software/simple-folding-with-hideshow/
(use-package hideshow
  :custom
  (hs-show-indicators t)
  (hs-display-lines-hidden t)
  :hook ((prog-mode . hs-minor-mode)
         ((ediff-prepare-buffer vc-before-checkin) . turn-off-hideshow)))

(use-package paren
  :custom
  (show-paren-predicate '(or (not (derived-mode . special-mode))
                             (major-mode . Info-mode)))
  (show-paren-when-point-in-periphery t)
  (show-paren-context-when-offscreen 'child-frame))

(use-package which-func :defer 5
  :autoload which-function
  :unless zr-sys-android-p
  :config
  (which-function-mode))

(use-package midnight :defer 60
  :custom
  (midnight-delay 14400)
  (clean-buffer-list-kill-buffer-names
   '("*Help*" "*Apropos*" "*Completions*"
     "*Ibuffer*" "*Buffer List*" "*buffer-selection*" "*timer-list*"
     "*Compile-Log*" "*Pp Eval Output*" "*Async-native-compile-log*"
     "*Async Shell Command*" "*Shell Command Output*"
     "*Directory*" "*Calculator*" "*Calc Trail*"
     "*vc*" "*vc-diff*" "*diff*" "*xref*"))
  (clean-buffer-list-kill-regexps
   '("\\`\\*Man " "\\`\\*Shortdoc "
     "\\`\\*Newsticker " "\\`\\*newsticker-wget-image-"))
  :config
  (midnight-mode))

(use-package project
  :custom
  (project-vc-extra-root-markers '())
  (project-mode-line 'non-remote)
  (project-files-relative-names nil)    ;break `C-x p r'
  (project-vc-include-untracked nil)
  (project-kill-buffers-display-buffer-list t))

(use-package editorconfig
  :after project :defer 1
  :config
  (editorconfig-mode))

(use-package vc
  :custom
  (vc-dir-show-key-binding-hints nil)
  (vc-git-diff-switches '("--textconv"))
  (vc-async-checkin t)
  (vc-display-status 'no-backend)
  (vc-handled-backends '(Git SVN))
  (vc-command-messages 'log)
  :config
  (with-eval-after-load 'vc-dit
    (bind-keys
     :map vc-dir-mode-map
     ("b m" . vc-merge)))
  (with-eval-after-load 'vc-git
    (bind-keys
     :map vc-prefix-map
     :prefix "t"
     :prefix-map zr-vc-git-map
     ("s" . vc-git-stash-snapshot)
     ("c" . vc-git-stash)
     ("d" . vc-git-stash-delete)
     ("v" . vc-git-stash-show)
     ("a" . vc-git-stash-apply)
     ("p" . vc-git-stash-pop)
     ("g" . vc-git-grep)))
  (with-eval-after-load 'log-view
    (bind-keys
     :map log-view-mode-map
     ("P" . vc-push))))

(use-package zr-vc
  :if (locate-library "zr-vc")
  :after vc :defer 1
  :hook ((log-edit . zr-vc-commit-setup)
         (server-switch
          . (lambda ()
              (when (and buffer-file-name
                         (string-suffix-p "/.git/COMMIT_EDITMSG" buffer-file-name))
                (when (bound-and-true-p viper-mode)
                  (viper-change-state-to-insert)
                  (viper-add-local-keys
                   'insert-state
                   '(("\C-c\C-c" . server-edit)
                     ("\C-c\C-k" . zr-vc-abort-server-edit))))
                (zr-vc-server-commit-setup)))))
  :bind
  ( :map vc-dir-mode-map
    ("w" . zr-vc-copy-filenames)))

(use-package add-log
  :custom
  (add-log-keep-changes-together t)
  :config
  (modify-syntax-entry ?' "\"" change-log-mode-syntax-table))

(use-package log-edit
  :config
  (modify-syntax-entry ?' "\"" log-edit-mode-syntax-table))

(use-package python
  :custom
  (python-indent-offset 2)
  (python-indent-block-paren-deeper t)
  (python-shell-dedicated t)
  :init
  (setenv "PYTHON_BASIC_REPL" "1")      ; https://einar.codeberg.page/fix-python-mode-repl-problem.html
  (when (executable-find "uv")
    (setenv "UV_DEFAULT_INDEX" "https://mirrors.cloud.tencent.com/pypi/simple/")
    (setq python-interpreter "uv"
          python-interpreter-args "run --with isort --with pyflakes python")
    (when zr-sys-winnt-p
      (setq python-shell-prompt-detect-failure-warning nil
            python-shell-interpreter "uv"
            python-shell-interpreter-args "run --with pyreadline3 python -i -X utf8")))
  :config
  (modify-syntax-entry ?' "\"" inferior-python-mode-syntax-table))

(use-package flymake
  :hook sh-mode
  :bind
  (:map flymake-mode-map
        ("C-x `" . flymake-goto-next-error))
  (:repeat-map zr-flymake-repeat-map
               ("n" . flymake-goto-next-error)
               ("p" . flymake-goto-prev-error))
  :custom
  (flymake-mode-line-lighter "F")
  (flymake-show-diagnostics-at-end-of-line 'fancy))

(use-package gud
  :custom
  (gud-highlight-current-line t)
  ;; (gud-pdb-command-name "python -X utf8 -m pdb")
  :config
  (modify-syntax-entry ?' "\"" gud-mode-syntax-table))

(use-package bs
  :bind
  ("C-x C-b" . bs-show)
  ("C-x <up>" . bs-cycle-previous)
  ("C-x <down>" . bs-cycle-next)
  (:repeat-map zr-bs-repeat-map
               ("<up>" . bs-cycle-previous)
               ("<down>" . bs-cycle-next))
  :config
  (keymap-set bs-mode-map "i"
              (lambda () (interactive)
                (bs-kill)
                (ibuffer)
                (ibuffer-switch-to-saved-filter-groups "default")))
  (dolist (conf '(("tab-line" nil nil nil
                   (lambda (buf)
                     (let ((gp (funcall tab-line-tabs-buffer-group-function
                                        (current-buffer))))
                       (not (equal gp (funcall tab-line-tabs-buffer-group-function
                                               buf)))))
                   bs--sort-by-name)
                  ("remote" nil nil nil
                   (lambda (b)
                     (not (file-remote-p (buffer-local-value
                                          'default-directory b))))
                   bs--sort-by-name)
                  ("project" nil nil nil
                   (lambda (buf)
                     "ref: `project-buffers'"
                     (let ((root
                            (expand-file-name
                             (file-name-as-directory
                              (project-root (project-current nil))))))
                       (not (string-prefix-p
                             root
                             (expand-file-name
                              (buffer-local-value
                               'default-directory buf))))))
                   bs--sort-by-mode)))
    (add-to-list 'bs-configurations conf t))
  (setq bs-default-configuration "tab-line"
        bs-cycle-configuration-name "project"))

(use-package ibuffer
  :custom
  (ibuffer-show-empty-filter-groups nil)
  :config
  (setq ibuffer-saved-filter-groups
        '(("default"
           ("dired"
            (mode . dired-mode))
           ("perl"
            (mode . cperl-mode))
           ("planner"
            (or
             (name . "^\\*Calendar\\*$")
             (name . "^diary$")
             (mode . org-journal-mode)
             (mode . muse-mode)))
           ("emacs"
            (or
             (name . "^\\*scratch\\*$")
             (name . "^\\*Messages\\*$")))
           ("gnus"
            (or
             (mode . message-mode)
             (mode . bbdb-mode)
             (mode . mail-mode)
             (mode . gnus-group-mode)
             (mode . gnus-summary-mode)
             (mode . gnus-article-mode)
             (name . "^\\.bbdb$")
             (name . "^\\.newsrc-dribble")))
           ("newsticker"
            (name . "^\\*Newsticker"))))))

(use-package buff-menu
  :custom
  (Buffer-menu-group-by nil))

(use-package shr
  :custom
  (shr-cookie-policy nil)
  (shr-inhibit-images t)
  (shr-use-xwidgets-for-media t))

(use-package eww
  :bind
  ( :map eww-bookmark-mode-map
    ("n" . next-line)
    ("p" . previous-line)
    ("M-RET" . eww-open-in-new-buffer)
    ("M-n" . eww-next-bookmark)
    ("M-p" . eww-previous-bookmark))
  :custom
  (eww-search-prefix "https://quackquackgo.net/?q=" "https://lite.duckduckgo.com/lite/?q=" "https://wiby.org/?q=")
  (eww-auto-rename-buffer 'title)
  (eww-readable-adds-to-history nil)
  :config
  (add-to-list 'eww-url-transformers 'zr-proxy-transform-url)
  (define-advice eww--dwim-expand-url
      (:before-until (&rest args) other-search-prefix)
    "Expand URL with custom prefixes before falling back to original function.

This advice intercepts calls to `eww--dwim-expand-url' and checks
if the URL starts with certain prefixes. For example, if a match is found, it
expands the URL according to predefined rules:

If no custom prefix matches, it calls the original function."
    (let ((url (string-trim-right (car args))))
      (pcase url
        ((rx bos " m " (+ (in alnum "\\-_")) eos)
         (replace-regexp-in-string "\\` m " "https://manned.org/man/" url))
        ((rx bos " n " (+ (in alnum ".-_")) eos)
         (replace-regexp-in-string "\\` n " "https://crt.name/v1/search?apex=" url))
        ((rx bos " c " (+ (in alnum)) eos)
         (replace-regexp-in-string "\\` c " "https://learn.microsoft.com/en-us/windows-server/administration/windows-commands/" url)))))
  (setq-mode-local eww-bookmark-mode
                   goal-column (1+ (/ (window-width) 2))))

(use-package zr-eww
  :after eww
  :custom
  (zr-eww-url-rules
   '(("\\`https://github.com/\\(.+\\)/commit/\\([^/]+\\)\\'"
      . "https://github.com/\\1/commit/\\2.patch")
     ("\\`https://github.com/\\(.+\\)/pull/\\([0-9]+\\)\\'"
      . "https://github.com/\\1/pull/\\2.patch")
     ("\\`https://github.com/\\(.+\\)/blob/\\(.+\\)"
      . "https://github.com/\\1/raw/\\2")
     ("\\`https://www.reddit.com"
      . "https://old.reddit.com")))
  (zr-eww-readable-patterns
   '("\\`https?://manned.org/man/"
     "\\`https?://nixos.org/manual/nix/"
     "\\`https?://www.mojeek.com/search?"
     "\\`https?://www.wireshark.org/docs/wsug_html_chunked/"
     "\\`https?://nginx.org/en/docs/"
     "\\`https?://learn.microsoft.com/en-us/windows-server/administration/windows-commands/"))
  (zr-eww-content-modes
   '(("\\.patch\\'" . diff-mode)
     ("\\.el\\'" . emacs-lisp-mode)
     ("\\.md\\'" . markdown-ts-mode)
     ("\\.rs\\'" . rust-ts-mode)
     ("\\.go\\'" . go-ts-mode)))
  :config (zr-eww-mode 1))

(use-package webjump
  :init
  (define-key zr-menu [webjump]
              '(menu-item "webjump" webjump))
  :config
  (dolist (web '(("Mojeek" .
                  [simple-query "https://www.mojeek.com"
                                "https://www.mojeek.com/search?newtab=1&cdate=1&qss=Brave,DuckDuckGo,Google,Metager,Swisscows,Yandex,Yep&date=1&sst=1&arc=none&q=" ""])
                 ("game-nite07" .
                  [simple-query "https://game.nite07.com"
                                "https://game.nite07.com/search?key=" ""])
                 ("Yandex" .
                  [simple-query "https://yandex.com"
                                "https://yandex.com/search/?text=" ""])
                 ("Swisscows" .
                  [simple-query "https://swisscows.com/"
                                "https://swisscows.com/en/web?query=" ""])
                 ("Bing" .
                  [simple-query "https://www.bing.com"
                                "https://www.bing.com/search?q=" ""])
                 ("Bili" .
                  [simple-query "https://www.bilibili.com"
                                "https://search.bilibili.com/all?keyword=" ""])
                 ("Galgame" .
                  [simple-query "https://www.searchgal.top"
                                "https://www.searchgal.top/?s=" ""])
                 ("NixHome" .
                  [simple-query "https://home-manager-options.extranix.com"
                                "https://home-manager-options.extranix.com/?query=" ""])
                 ("NixPackage" .
                  [simple-query "https://search.nixos.org/packages"
                                "https://search.nixos.org/packages?from=0&size=50&sort=relevance&type=packages&query=" ""])
                 ("NurPackage" .
                  [simple-query "https://nur.nix-community.org/"
                                "https://nur.nix-community.org/?query=" ""])
                 ("NixOption" .
                  [simple-query "https://search.nixos.org/options"
                                "https://search.nixos.org/options?from=0&size=50&sort=relevance&type=packages&query=" ""])))
    (add-to-list 'webjump-sites web)))

(use-package browse-url
  :hook ((text-mode . goto-address-mode)
         (prog-mode . goto-address-prog-mode))
  :config
  (if (and zr-sys-android-p
           (not zr-sys-android-gui-p))
      (setq browse-url-browser-function #'zr-termux-browse-url)
    (setq browse-url-handlers '(("\\`file:" . browse-url-default-browser)))))

(use-package tramp
  :init
  (defvar zr-tramp-menu (make-sparse-keymap "tramp"))
  (define-key zr-menu [tramp-menu]
              (list 'menu-item "tramp-menu" zr-tramp-menu))
  (define-key zr-tramp-menu [tramp-cleanup-connection]
              '(menu-item "cleanup-connection" tramp-cleanup-connection))
  (define-key zr-tramp-menu [tramp-cleanup-bufferless-connections]
              '(menu-item "cleanup-bufferless-connections"
                          tramp-cleanup-bufferless-connections))
  (define-key zr-tramp-menu [tramp-cleanup-some-buffers]
              '(menu-item "cleanup-some-buffers" tramp-cleanup-some-buffers))
  :custom
  (tramp-verbose 0)
  (tramp-use-scp-direct-remote-copying t)
  (remote-file-name-inhibit-locks t)
  (remote-file-name-inhibit-auto-save t)
  (remote-file-name-inhibit-auto-save-visited t)
  (debug-ignored-errors (cons 'remote-file-error debug-ignored-errors))
  :config
  (connection-local-set-profile-variables
   'remote-direct-async-process
   '((tramp-direct-async-process . t)))
  (connection-local-set-profiles
   '(:application tramp :protocol "scp")
   'remote-direct-async-process))

(use-package nxml-mode
  :mode "\\.wsb\\'")

(use-package cc-mode
  :config
  (define-abbrev-table 'c++-mode-abbrev-table
    '(("mun" "[[maybe_unused]]")
      ("fall" "[[fallthrough]]"))))

(use-package sh-script
  :custom
  (sh-basic-offset 2)
  (sh-shellcheck-arguments '("-e" "SC1017"))
  :config
  (setq-mode-local sh-base-mode
                   buffer-file-coding-system 'prefer-utf-8-unix))

(use-package shell
  :custom
  (shell-completion-execonly nil)
  (shell-completion-fignore '("~" "#" "%"))
  (shell-get-old-input-include-continuation-lines t)
  (shell-kill-buffer-on-exit t)
  :config
  (modify-syntax-entry ?' "\"" shell-mode-syntax-table))

(use-package sql
  :bind
  ( :map sql-mode-map
    ("C-c C-p" . sql-connect)
    :prefix "C-c C-k"
    :prefix-map zr-sql-cc-ck-prefix-map
    ("a" . sql-list-all)
    ("t" . sql-list-table))
  ( :map sql-interactive-mode-map
    :prefix "C-c"
    :prefix-map zr-sqli-cc-prefix-map
    ("C-y" . sql-copy-column)
    ("C-w" . backward-kill-word)
    ("C-l" . comint-dynamic-list-input-ring)
    :prefix "C-c C-k"
    :prefix-map zr-sql-cc-ck-prefix-map)
  :hook
  (((sql-mode sql-interactive-mode)
    . (lambda ()
        (setq-local comment-start "-- ")))
   ((sql-mode sql-interactive-mode) . sql-indent-enable))
  :custom
  (sql-input-ring-file-name (locate-user-emacs-file "sql-history.eld"))
  :config
  (when zr-sys-winnt-p
    (setq sql-mysql-options '("-tfn" "--compression-algorithms=zstd"))))

(use-package js
  :custom
  (js-indent-level 4)
  :init
  (with-eval-after-load 'autoinsert
    (add-to-list 'auto-insert-alist
                 '(("\\.js\\'" . "strict mode")
                   nil "\"use strict\"" n "(() => {" n > _ 10 "})();"))))

(use-package json-ts-mode
  :custom
  (json-ts-indent-offset 4))

(use-package dired
  :custom
  (dired-movement-style 'cycle)
  (dired-maybe-use-globstar t)
  (dired-dwim-target t)
  (dired-use-ls-dired t)
  ;; don't use `-F`, which conflict with `uutils`
  (dired-listing-switches "-lHogvh")
  ;; (dired-ls-F-marks-symlinks t)
  (dired-mouse-drag-files t)
  ;; (delete-by-moving-to-trash t)
  (dired-hide-details-hide-absolute-location t)
  (dired-guess-shell-alist-user
   `(("\\.cb7\\'"
      (format "ebook-convert ? %s --no-process"
              (shell-quote-argument (file-name-with-extension file "zip"))))
     (,(rx ?. (| "rar" "zip" "7z" "iso" "cab" "apks" "cb7" "cbz" "cbr") (? ".001") eos)
      #1=(format "%s x -spe -o\"%s\" -aou -p\"%s\""
                 archive-7z-program (file-name-sans-extension file)
                 (if zr-sys-winnt-p zr-archive-pwd
                   (format "$(printf '%s' | iconv -f utf-8 -t gbk)"
                           zr-archive-pwd))))
     ("\\.docx?\\'"
      (format "pandoc -o \"%s.org\""
              (file-name-sans-extension file)))
     ("\\.exe\\'" "innounp -x -q -o -b -u -pixyg688.com")
     ("\\.apk\\'"
      (format "adb %s install --bypass-low-target-sdk-block --user 0"
              (let ((devices
                     (mapcar
                      (lambda (a) (replace-regexp-in-string
                               "[[:blank:]]+device$" "" a))
                      (cl-delete-if-not
                       (lambda (a) (string-suffix-p "device" a))
                       (process-lines "adb" "devices")))))
                (if (> 2 (length devices))
                    "-e"
                  (format "-s \"%s\""
                          (completing-read "Device: " devices))))))
     ("\\.apk\\'"
      (format "%s sign --ks \"%s\" --ks-pass \"pass:emacs1\" --ks-key-alias \"Emacs keystore\""
              (if-let* ((base-name "apksigner")
                        (apksigner (executable-find base-name)))
                  apksigner
                (if-let* ((adb (executable-find "adb"))
                          (build-path (locate-dominating-file adb "build-tools"))
                          (exe (car (directory-files-recursively
                                     build-path
                                     (format "^%s%s$" base-name
                                             (regexp-opt exec-suffixes))))))
                    exe
                  base-name))
              zr-emacs-keystore-file))
     (,(rx ?. (| "tzst" "tar.zst") eos)
      "zstd -dc ? | tar -xf -")
     (,(rx ?. (| "srt" "ass") eos)
      (apply #'format
             "ffmpeg -hide_banner -itsoffset 0 -i ? -i %s -c copy -disposition:s:0 default -c:s mov_text %s"
             (mapcar #'shell-quote-argument
                     (if-let* ((f (car kill-ring))
                               ((file-exists-p f)))
                         (list f (concat "ff-" (file-name-nondirectory f)))
                       (make-vector 2 (file-name-with-extension file "mp4"))))))
     (,(rx ?. (| "mp4" "mkv" "avi" "webm" "flv" "m4v" "mov") eos)
      ;; https://docs.nvidia.com/video-technologies/video-codec-sdk/12.0/ffmpeg-with-nvidia-gpu/index.html#command-line-for-latency-tolerant-high-quality-transcoding
      "ffmpeg -hide_banner -y -i ? -c:a libopus -b:a 128k -c:v hevc_nvenc -vf \"scale='min(2560,iw):-1\" -rc vbr -cq 28 -b:v 0 -bufsize 15M -maxrate 15M -g 250 -bf 3 -b_ref_mode 2 -temporal-aq 1 -rc-lookahead 20 -i_qfactor 0.75 -b_qfactor 1.1 -fps_mode passthrough ff-`?`")
     (,(rx ?. (| "png" "jpeg" "jpg" "gif" "webp" "bmp") eos)
      "ffmpeg -hide_banner -y -i ? -vf \"scale='min(4096,iw)':-1\" -c:v libaom-av1 -cpu-used 6 -row-mt 1 -tiles 2x2 -still-picture 1 -crf 20 -f avif ff-`?`")
     (".*" (format "tar -cf - ? | zstd -o %s --long --ultra -9 ;"
                   (if (file-directory-p file) "`?`.tzst"
                     (shell-quote-argument
                      (file-name-with-extension file "tzst")))))
     (".*" (format "ls -lSR ? > %s ;"
                   (if (file-directory-p file) "`?`.dired"
                     (shell-quote-argument
                      (file-name-with-extension file "dired")))))
     (".*" #1#)))
  (wdired-allow-to-change-permissions 'advanced)
  (wdired-use-interactive-rename t)
  :bind
  ( :map dired-mode-map
    ("<mouse-2>" . dired-mouse-find-file)
    ("C-p" . viper-previous-line)
    ("C-n" . viper-next-line)
    :prefix "SPC"
    :prefix-map zr-dired-spc-prefix-map
    ("a" . org-attach-dired-to-subtree))
  :config
  (defvar zr-archive-pwd "⑨"
    "Default archive passwd.")
  (defvar zr-bsdtar-program (or (executable-find "bsdtar") "tar")
    "Default bsdtar program.")
  (when-let* ((7z (or (executable-find "7z")
                     (executable-find "7zz")
                     (executable-find "7za"))))
    (setq archive-7z-program (file-name-base 7z))))

(use-package zr-dired
  :after dired :demand t
  :custom (dired-dwim-target #'zr-dired-targets)
  :bind (:map zr-dired-spc-prefix-map
              ("d" . zr-dired-duplicate) ("o" . zr-dired-pandoc)
              ("s" . zr-dired-random-file) ("t" . zr-dired-mark-target)
              ("T" . zr-dired-unmark-target) (":" . zr-viper-dired-ex)))

(use-package dired-aux
  :custom
  (dired-create-destination-dirs 'ask)
  (dired-create-destination-dirs-on-trailing-dirsep 't)
  (dired-vc-rename-file t)
  (dired-isearch-filenames 'dwim)
  (dired-compress-file-default-suffix ".zst")
  (dired-compress-directory-default-suffix ".tar.zst")
  :config
  (dolist (item `(("\\.\\(tar\\.zst\\)\\'" . "tar -cf - %i | zstd -T0 --fast=2 -o %o")
                  ("\\.7z\\'" . ,(format "%s a -mqs=on -mx3 %%o %%i" archive-7z-program))
                  ("\\.zip\\'" . ,(format "%s a -mx3 %%o %%i" archive-7z-program))))
    (add-to-list 'dired-compress-files-alist item))

  (dolist (item `(("\\.\\(zip\\|rar\\)\\'" #1=""
                   ,(format "%s x -aoa -o%%o %%i" archive-7z-program))
                  ("\\.t\\(ar\\.\\)?\\(gz\\|xz\\|bz\\)\\'" #1#
                   ,(format "%s x %%i -so | %s x -aoa -si -ttar -o%%o"
                            archive-7z-program archive-7z-program ))
                  ("\\.t\\(ar\\.\\)?zst\\'" #1# "zstd -dc %i | tar -xf -")
                  ("\\.zst\\'" #1# "zstd -d --rm %i")))
    (add-to-list 'dired-compress-file-suffixes item)))

(use-package dired-x :defer 1
  :after dired
  :autoload dired-virtual-mode
  :custom
  (dired-find-subdir t)
  (dired-x-hands-off-my-keys nil))

(use-package arc-mode
  :config
  ;; use 7z manipulate rar archive
  (advice-add 'archive-rar-summarize :before-until #'archive-7z-summarize)
  (advice-add 'archive-rar-extract :before-until #'archive-7z-extract))

(use-package find-dired
  :config
  (unless zr-sys-winnt-p
    (setq find-ls-option '("-exec ls -ldh --quoting-style=literal {} +" . "-ldh"))))

(use-package ffap
  :custom
  (ffap-prefer-remote-file t))

(use-package zr-mpv
  :bind
  ( :map zr-dired-spc-prefix-map
    ("m" . zr-mpv-play-dwim))
  :config
  (when zr-sys-winnt-p
    (setq zr-mpv-backend 'local)))

(use-package hexl)

(use-package dictionary
  :init
  (define-key zr-menu [dictionary-search]
              '(menu-item "dictionary-search" dictionary-search))
  :custom
  (dictionary-use-single-buffer t)
  :config
  (if-let* ((s (auth-source-pick-first-password
                :host "dico-server" :user "default")))
      (setq dictionary-server s
            dictionary-port (+ 10000 (% dictionary-port 10000)))
    (setq dictionary-server "dict.dyslexicfish.net")))

(use-package zr-dictionary
  :if (locate-library "zr-dictionary")
  :autoload zr-dictionary-dictionaries-p
  :init
  (put 'zr-dictionary-dictionaries 'safe-local-variable #'zr-dictionary-dictionaries-p)
  (define-key zr-menu [dictionary-search]
              '(menu-item "dictionary-search" zr-dictionary-search)))

(use-package epg
  :config
  (unless zr-sys-linux-p
    (setq epg-pinentry-mode 'loopback)))

(use-package plstore
  :init
  (defcustom zr-local-pls nil
    "Temp local plstore."
    :safe t
    :local 'permanent-only))

(use-package mpc
  :bind
  ( :prefix "C-x c"
    :prefix-map zr-mpc-prefix-map
    ("s" . mpc-toggle-play)
    ("n" . mpc-next)
    ("p" . mpc-prev)
    ("b" . mpc-status-buffer-show)
    ("g" . mpc-seek-current)
    ("r" . mpc-toggle-repeat)
    ("z" . mpc-toggle-shuffle)
    ("a" . mpc-toggle-single)
    ("u" . mpc-update))
  :custom
  (mpc-host "127.0.0.1"))

(use-package avoid :defer 15
  :when zr-sys-winnt-p
  :config
  (mouse-avoidance-mode 'exile))

(use-package chart
  :commands
  (chart-file-count
   chart-space-usage
   chart-emacs-storage
   chart-emacs-lists
   chart-rmail-from))

;; https://karthinks.com/software/different-strokes-for-different-folks/
(use-package strokes
  :unless zr-sys-android-p
  :custom
  (strokes-lighter nil)
  :bind ("<down-mouse-3>" . 'strokes-do-stroke))

(use-package master
  :bind
  (:repeat-map zr-master-repeat-map
               ("n" . master-says-scroll-up)
               ("p" . master-says-scroll-down)
               ("z" . master-says-recenter)
               ("<" . master-says-beginning-of-buffer)
               (">" . master-says-end-of-buffer)))

(use-package scroll-all
  :config
  (define-advice scroll-all-check-to-scroll
      (:before-while () support-other-scroll-command)
    "Cua.."
    (pcase this-command
      ('cua-scroll-up (call-interactively 'scroll-all-page-down-all))
      ('cua-scroll-down (call-interactively 'scroll-all-page-up-all))
      (_ t))))

(use-package follow
  :custom
  (follow-mode-line-text " Fl")
  :bind
  ( :repeat-map zr-follow-repeat-map
    ("n" . follow-next-window)
    ("p" . follow-previous-window)
    ("z" . follow-recenter)))

(use-package ispell
  :custom
  (ispell-personal-dictionary (locate-user-emacs-file "_dict.txt")))

(use-package flyspell
  :hook (text-mode
         (prog-mode . flyspell-prog-mode))
  :bind
  ( :map flyspell-mode-map
    ("C-." . nil)
    ("C-," . nil)
    ("C-c $" . nil)
    ("C-'" . flyspell-auto-correct-word)
    ("C-\\" . flyspell-goto-next-error))
  :custom
  (flyspell-mode-line-string nil)
  (flyspell-use-meta-tab nil)
  (flyspell-issue-message-flag nil)
  (ispell-personal-dictionary (expand-file-name "dict.txt" user-emacs-directory)))

(use-package calendar
  :custom
  (diary-file (locate-user-emacs-file "_diary"))
  (calendar-date-style 'iso)
  (calendar-latitude 30.6)
  (calendar-longitude 114.3)
  (calendar-chinese-all-holidays-flag t))

(use-package todo-mode
  :custom
  (todo-directory (locate-user-emacs-file "_todo/")))

(use-package diary-lib
  :custom
  (diary-number-of-entries 7)
  :init
  (add-hook 'diary-list-entries-hook #'diary-sort-entries 50)
  :hook
  ((diary-list-entries . diary-include-other-diary-files)
   (diary-mark-entries . diary-mark-included-diary-files)))

(use-package doc-view
  :custom
  ;; (doc-view-scale-internally nil)
  (doc-view-resolution 300))

(use-package image
  :config
  (when (executable-find "ffmpeg")
    (setq image-dired-external-viewer "ffplay -fs -an -noborder"
          image-use-external-converter t))
  (add-to-list 'image-file-name-extensions "avif"))

(use-package image-mode
  :bind
  ( :map image-mode-map
    ("k" . image-kill-buffer)))

(use-package eglot
  ;; :bind
  ;; ( :map eglot-mode-map
  ;;   ([remap indent-region] . eglot-format))
  :custom
  (eglot-menu-string "")
  (eglot-autoshutdown t)
  (eglot-report-progress nil)
  (eglot-send-changes-idle-time 0.1)
  (eglot-events-buffer-config '(:size 0 :format full))
  :config
  ;; (when (executable-find "deno")
  ;;   ;; https://docs.deno.com/runtime/getting_started/setup_your_environment/#eglot
  ;;   ;; https://docs.deno.com/runtime/reference/lsp_integration/#language-ids
  ;;   (add-to-list 'eglot-server-programs
  ;;                '(((js-mode :language-id "javascript")
  ;;                   (js-ts-mode :language-id "javascript")
  ;;                   (tsx-ts-mode :language-id "typescriptreact")
  ;;                   (typescript-ts-mode :language-id "typescript")
  ;;                   (js-json-mode :language-id "json")
  ;;                   (json-ts-mode :language-id "json")
  ;;                   (markdown-ts-mode :language-id "markdown"))
  ;;                  . ("deno" "lsp"
  ;;                     :initializationOptions
  ;;                     ( :enable t
  ;;                       :codeLens.implementations t
  ;;                       :codeLens.references t
  ;;                       :codeLens.referencesAllFunctions t
  ;;                       :codeLens.test t
  ;;                       :suggest.completeFunctionCalls t
  ;;                       :suggest.names t
  ;;                       :suggest.paths t
  ;;                       :suggest.autoImports t
  ;;                       :suggest.imports.autoDiscover t
  ;;                       :suggest.imports.hosts t
  ;;                       :lint t
  ;;                       :unstable t)))))
  (add-hook 'eglot-managed-mode-hook
            (lambda () (setq-local project-mode-line (not (eglot-managed-p))))))

(use-package refactor
  :custom
  (refactor-confirmation 'diff))

(use-package smerge-mode
  :config
  (bind-keys
   :repeat-map smerge-repeat-map
   ("E" . smerge-ediff)))

(use-package ediff
  :custom
  (ediff-use-last-dir t)
  (ediff-use-long-help-message t)
  (ediff-show-clashes-only t)
  (ediff-make-buffers-readonly-at-startup t)
  (ediff-keep-variants nil)
  (ediff-window-setup-function 'ediff-setup-windows-plain)
  :config
  (unless zr-sys-android-gui-p
    (setq ediff-split-window-function 'split-window-horizontally))
  (add-hook 'ediff-before-setup-hook #'tab-bar-new-tab)
  ;; close tab after 'ediff-cleanup-mess
  (add-hook 'ediff-quit-hook #'tab-bar-close-tab 1))

(use-package smtpmail
  :custom
  (smtpmail-stream-type 'starttls)
  (smtpmail-store-queue-variables t))

(use-package message
  :hook (message-send . ispell-message)
  :custom
  (message-server-alist
   '(((lambda () (zr-message-from-matches-p "@\\(qq\\|foxmail\\)\\.com>?\\'" t))
      . "smtp smtp.qq.com 587")))
  (message-kill-buffer-on-exit t)
  (message-confirm-send t)
  (message-signature nil)
  (message-subscribed-address-functions '(gnus-find-subscribed-addresses))
  (message-mail-alias-type 'ecomplete)
  (ecomplete-auto-select t)
  (ecomplete-database-file (locate-user-emacs-file "_ecompleterc"))
  :config
  (defun zr-message-from-matches-p (regexp &optional set-user-p)
    (when-let* ((from (cadr (mail-extract-address-components
                             (message-fetch-field "From" t))))
                ((string-match-p regexp (string-trim from))))
      (if set-user-p
          (setq smtpmail-smtp-user from)
        t))))

(use-package rmail
  :custom
  (rmail-remote-password-required t))

(use-package gnus
  :hook ((gnus-select-group . gnus-group-set-timestamp)
         (gnus-group-mode . gnus-topic-mode)
         (gnus-after-getting-new-news . gnus-notifications)
         (gnus-summary-exit . gnus-summary-bubble-group))
  :init
  (add-to-list 'display-buffer-alist
               '("\\`\\*Group\\*\\'" .
                 (display-buffer-in-tab
                  (tab-name . "Gnus"))))
  :custom
  ;; (gnus-home-directory (expand-file-name "gnus/" user-emacs-directory))
  ;; (gnus-directory (expand-file-name "News/" gnus-home-directory))
  (gnus-init-file (locate-user-emacs-file "gnus/.gnus.gpg"))
  (gnus-select-method '(nntp "news.gmane.io"))
  ;; (gnus-sieve-file (expand-file-name ".sieve" gnus-home-directory))
  ;; (gnus-use-full-window nil)
  (gnus-check-new-newsgroups nil)
  (gnus-save-killed-list nil)
  (gnus-use-dribble-file nil)
  (gnus-keep-same-level t)
  (gnus-group-sort-function #'gnus-group-sort-by-level)
  (gnus-view-pseudo-asynchronously t)
  (gnus-inhibit-images t)
  (gnus-large-newsgroup 10)
  (gnus-save-newsrc-file nil)
  (gnus-read-newsrc-file nil)
  ;; (gnus-use-trees t)
  (gnus-asynchronous t)
  (gnus-use-article-prefetch 5)
  ;; (gnus-use-adaptive-scoring t)
  ;; (gnus-async-post-fetch-function #'gnus-html-prefetch-images)
  (gnus-thread-sort-functions '((not gnus-thread-sort-by-number)))
  (gnus-refer-article-method '(current (nnweb "google" (nnweb-type google))))
  (gnus-single-article-buffer t)
  (gnus-message-archive-group nil)
  (gnus-suppress-duplicates t)
  (gnus-save-duplicate-list t)
  (gnus-blocked-images "ads")
  (nnmail-expiry-wait 'never)
  (nnmail-expiry-target "Deleted Messages")
  (gnus-widen-article-window t)
  (gnus-notifications-use-google-contacts nil)
  (gnus-notifications-use-gravatar nil)
  (gnus-search-use-parsed-queries t)
  (gnus-topic-display-empty-topics nil)
  (gnus-cloud-synced-files
   `((:directory ,gnus-directory :match ".*.SCORE\\'")))
  ;; (mm-inline-large-images t)
  (mm-file-name-rewrite-functions
   '(mm-file-name-trim-whitespace
     mm-file-name-collapse-whitespace
     mm-file-name-replace-whitespace))
  :config
  (add-to-list 'gnus-parameters
               '("\\`nntp[:+]"
                 (gnus-fetch-old-headers 1000)
                 (gnus-build-sparse-threads 'some)))
  (with-eval-after-load 'nndoc
    (require 'zr-nndoc-epub nil t))
  (with-eval-after-load 'nnopds
    (add-to-list 'gnus-parameters
                 '("\\`nnopds[:+]"
                   (display . all)
                   (gnus-summary-line-format "%U%R%z%N%I %s\n")
                   (gnus-visible-headers nil)
                   (gnus-ignored-headers ".*")
                   (gnus-article-sort-functions '(gnus-article-sort-by-number))))
    (setq nnopds-request-timeout (* 60 10)))
  (with-eval-after-load 'mm-archive
    (setf (alist-get "application/zip" mm-archive-decoders nil nil #'string=)
          `(nil ,zr-bsdtar-program "-xf" "-" "-C")))
  (add-hook 'gnus-started-hook #'gnus-demon-add-rescan)
  (auto-image-file-mode)
  (spam-initialize)
  (gnus-delay-initialize))

(use-package erc
  :bind
  ( :map erc-mode-map
    ("C-c C-v" . zr-erc-link-open))
  :custom
  (erc-sasl-auth-source-function #'erc-auth-source-search)
  (erc-sasl-mechanism 'plain)
  (erc-sasl-user :nick)
  (erc-server-reconnect-attempts t)
  (erc-server-reconnect-function
   (lambda (buffer)
     (when (buffer-live-p buffer)
       (with-current-buffer buffer
         ;; DNS failures can signal `error'; ERC only catches `file-error',
         ;; leaving its reconnect timer expired.
         (condition-case err
             (erc-server-prefer-check-reconnect buffer)
           (error
            (erc-display-message nil '(notice error) buffer
                                 (error-message-string err))
            (erc--recon-probe-reschedule nil)))))))
  (erc-prompt-for-password nil)
  (erc-track-shorten-aggressively 'max)
  (erc-fill-wrap-merge nil)
  :config
  (let* ((mods `(sasl
                 notifications          ; zr-notifications
                 fill-wrap              ; needed by zr-display
                 zr-display
                 zr-notifications
                 zr-multiline
                 zr-media
                 zr-reply
                 zr-stitch
                 zr-link
                 zr-views
                 zr-completion
                 ,@erc-modules))
         (domain (auth-source-pick-first-password :host "mydomain" :user "main"))
         (mb-domain (concat "mb." domain))
         (mb-webdav (format "/webdavs:matterbridge@%s:/dav" mb-domain))
         (mb-webdav-persist (concat mb-webdav "/persist/"))
         (libera-svr "irc.libera.chat")
         (libera-usr (plist-get (car (auth-source-search :host libera-svr)) :user))
         (upload-token (auth-source-pick-first-password
                        :host mb-domain
                        :user "upload-token"))
         (upload-link-regexp (rx (| "https://litter.catbox.moe/"
                                    "https://tempfile.org/"
                                    "https://tmp0.cc/"
                                    (: "https://" (+ (not ?.)) ".beacon.host/"))
                                 (+ (not (in ")\n\s<>")))))
         (upload-regexp
          (rx "[" (literal upload-token)
              (? (| ?: (: ?: (group-n 1 (+ (not "]"))))))
              "](" (group-n 2 (regexp upload-link-regexp)) ")"))
         (base-link-rules `(( :type file
                              :selector (:body ,(regexp-quote upload-token))
                              :headers (("user-agent" . "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/159.0.0.0 Safari/537.36 Edg/159.0.0.0"))
                              :regexp ,upload-regexp
                              :replace "\\2")
                            ( :type file
                              :selector (:body "http")
                              :regexp ,upload-link-regexp)))
         (erc-sets
          `(((and (id . dadada) (not erc-server-process-alive))
             (erc-server ,(concat "icu." domain))
             (erc-port 6697))
            ((and (id . Libera.Chat) (not erc-server-process-alive))
             (erc-server ,libera-svr)
             (erc-nick ,libera-usr)
             (erc-port 6697))
            ((and (network . dadada)
                  ,(rx bos ?#
                       (| "catcat"
                          "brmk"
                          "bridge-test")
                       eos)
                  erc-channel-buffer-p)
             (zr-erc-media-directory ,mb-webdav-persist)
             (zr-erc-media-link-format
              (lambda (url file)
                (if (string-prefix-p ,mb-webdav-persist url)
                    (format "[](%s)" (string-replace ,mb-webdav-persist "media://" url))
                  (format "[%s](%s)" ,upload-token url))))
             (zr-erc-display-rules
              (( :selector (:sender "^mb-bot$")
                 :source body
                 :regexp #1="\\`\\[\\(.+\\)-\\([0-9A-Z]+\\)/qqofficial] "
                 :replace-sender "\\1"
                 :replace-text "")
               ( :source input
                 :regexp "{[0-9A-Z]+}"
                 :replace-text (lambda (ctx) (plist-get ctx :label)))
               ( :selector (:body #6=,(rx "[" (| "图片" "视频") " "
                                          (+ (in alnum ?.))
                                          "] "))
                 :regexp #2=,(rx (| "https://multimedia.nt.qq.com.cn/download?"
                                    "https://gchat.qpic.cn/gchatpic_new/"
                                    "https://gchat.gpic.cn/gchatpic_new/")
                                 (+ (not (in "\n\s<>"))))
                 :replace-text "[看看]")
               ( :source body
                 :regexp "https://.+?/qq_forward\\.md"
                 :replace-text "[合并聊天记录]")
               ( :selector (:body ,(regexp-quote upload-token))
                 :regexp ,upload-regexp
                 :replace-text "[看看 \\1]")))
             (zr-erc-completion-rules
              (( :selector (:sender "^mb-bot$")
                 :source body
                 :regexp #1#
                 :insert "{\\2}"
                 :label "\\1"
                 :groups (1 2))))
             (zr-erc-stitch-rules
              (( :selector (:sender "^mb-bot$")
                 :end " <clipped message>\\'")))
             (zr-erc-link-rules
              (,@base-link-rules
               ( :selector (:body #6#)
                 :regexp #2#
                 :type file)
               ( :selector (:body ,mb-domain)
                 :regexp ,(format "https://\\(%s\\)/\\([^\n ]+\\)" mb-domain)
                 :replace ,(format "[[file:%s/media/\\2]]" mb-webdav) 
                 :type org)
               ( :selector (:body "](media://")
                 :regexp "\\[.*\\](media://\\(.+\\))"
                 :replace ,(format "[[file:%s\\1]]" mb-webdav-persist) 
                 :type org)
               ( :type file
                 :selector (:body ,(regexp-quote upload-token))
                 :regexp ,upload-regexp
                 :replace "\\2"))))
            ((and (network . Libera.Chat)
                  ,(rx bos "#archlinux-cn")
                  erc-channel-buffer-p)
             (zr-erc-display-rules
              (( :selector (:sender ,(rx bos "nichi_bot" eos))
                 :source body
                 :regexp #4=,(rx "[" (group (+ (or (not (any "[]"))
                                                   (seq "[" (* (not (any "]"))) "]"))))
                                 "]" (* (any " \t")))
                 :replace-sender "\\1"
                 :replace-text "")
               ( :selector (:sender ,(rx bos "nichi_bot" eos))
                 :source body
                 :regexp #5="\\`https://matrix\\.nichi\\.co/_matrix/media/v1/download/nichi\\.co/.+"
                 :replace-text "[图片]")))
             (zr-erc-completion-rules
              (( :selector (:sender ,(rx bos "nichi_bot" eos))
                 :source body
                 :regexp #4#
                 :groups (1))))
             (zr-erc-stitch-rules
              (( :selector (:sender ,(rx bos "nichi_bot" eos))
                 :end " <clipped message>\\'")))
             (zr-erc-link-rules
              (,@base-link-rules
               ( :regexp #5#
                 :type file)))))))
    (if (require 'erc-settings nil t)
        (progn
          (setopt erc-modules (cons 'settings mods))
          (setq erc-settings erc-sets))
      (setopt erc-modules mods))
    (define-key zr-menu [erc] '(menu-item "chat" zr-erc-views))
    (setq zr-erc-multiline-compose-method #'zr-erc-multiline-compose-markdown
          zr-erc-views-rules
          '((:selector (:sender "\\`mb-bot\\'")))
          zr-erc-views-scroll-to-selection nil
          zr-erc-views-context-when-offscreen 'overlay
          zr-erc-reply-context-when-offscreen 'overlay
          zr-erc-reply-region-quote "{{quote}}")
    (dolist (type '("JOIN"
                    "221"               ;user mode
                    "324"               ;channel mode
                    "329"               ;channel create time
                    "PART"))
      (add-to-list 'erc-track-exclude-types type))))

(use-package remember
  :custom
  (remember-diary-file (file-name-concat org-directory "remember"))
  :custom
  (add-to-list 'remember-handler-functions 'remember-diary-extract-entries))

(use-package proced
  :init
  (define-key zr-menu [proced]
              '(menu-item "proced" proced))
  :custom
  (proced-goal-attribute nil)
  (proced-show-remote-processes t)
  (proced-enable-color-flag t))

(use-package pcomplete
  :custom
  (pcomplete-autolist t)
  (pcomplete-recexact t)
  (pcomplete-termination-string ""))

(use-package zr-pcmpl
  :after pcomplete
  :config
  (setq zr-pcmpl-archive-program (or (executable-find "7z") (executable-find "7zz") "7z"))
  (zr-pcmpl-mode 1))

(use-package forms)
(use-package ses)

(use-package tab-bar
  :hook emacs-startup
  :bind
  ( :map tab-bar-history-mode-map
    ("C-x <left>" . tab-bar-history-back)
    ("C-x <right>" . tab-bar-history-forward)
    ("C-c <left>" . nil)
    ("C-c <right>" . nil))
  (:repeat-map tab-bar-move-repeat-map
               ("G" . tab-group)
               ("0" . tab-close)
               ("r" . tab-rename)
               ("u" . tab-undo))
  (:repeat-map zr-tab-bar-history-repeat-map
               ("<right>" . tab-bar-history-forward)
               ("<left>" . tab-bar-history-back))
  :custom
  (tab-bar-select-restore-windows nil)
  (tab-bar-format '(tab-bar-format-tabs-groups))
  (tab-bar-define-keys 'numeric)
  (tab-bar-select-tab-modifiers '(control))
  (tab-bar-tab-hints t)
  (tab-bar-new-tab-to 'rightmost)
  (tab-bar-history-limit 100)
  :custom-face
  (tab-bar ((t (:inherit mode-line :box nil))))
  (tab-bar-tab ((t (:inherit mode-line :box t))))
  (tab-bar-tab-inactive ((t (:inherit mode-line-inactive :box nil))))
  :config
  (defun zr-tab-bar-format-setup ()
    (if (eq t (framep (selected-frame)))
        (setopt tab-bar-show 1
                tab-bar-format
                (remove 'tab-bar-format-global tab-bar-format))
      (add-to-list 'tab-bar-format 'tab-bar-format-global)
      (setq mode-line-misc-info
            (remove '(global-mode-string ("" global-mode-string))
                    mode-line-misc-info))
      (setopt tab-bar-show t)))
  (zr-tab-bar-format-setup)
  (add-hook 'server-after-make-frame-hook #'zr-tab-bar-format-setup)
  (unless zr-sys-android-gui-p
    (setq tab-bar-close-button-show nil))
  (tab-bar-history-mode))

(use-package tab-line
  :hook ((emacs-startup . global-tab-line-mode)
         (global-tab-line-mode
          . (lambda ()
              (if global-tab-line-mode
                  (delete 'mode-line-buffer-identification
                          mode-line-format)
                (setcdr (cdddr mode-line-format)
                        (cons 'mode-line-buffer-identification
                              (cddddr mode-line-format)))))))
  :bind
  ( :map ctl-x-map
    ("C-<left>" . tab-line-switch-to-prev-tab)
    ("M-<left>" . tab-line-move-tab-backward)
    ("C-<right>" . tab-line-switch-to-next-tab)
    ("M-<right>" . tab-line-move-tab-forward))
  :custom
  (tab-line-define-keys nil)
  (tab-line-tabs-function 'tab-line-tabs-buffer-groups)
  (tab-line-exclude-modes
   '(completion-list-mode
     reb-mode
     special-mode
     gnus-server-mode
     gnus-group-mode
     gnus-summary-mode
     gnus-tree-mode
     gnus-article-mode
     calendar-mode
     calc-mode
     calc-trail-mode
     newsticker-treeview-item-mode
     newsticker-treeview-list-mode
     newsticker-treeview-mode))
  :config
  (unless zr-sys-android-gui-p
    (setq tab-line-new-button-show nil
          tab-line-close-button-show nil)))

(use-package zr-window
  :after tab-line :demand t
  :commands zr-window-follow-columns
  :custom
  (zr-window-excluded-buffers '("\\`\\*Async-native-compile-log\\*" "\\`\\*Pp Eval Output\\*"))
  (tab-line-tabs-buffer-group-function #'zr-window-tab-group)
  :config
  (define-key zr-menu [follow-columns] '(menu-item "Follow columns" zr-window-follow-columns)))

(use-package mouse
  :config
  (dolist (gp `((,(rx bos (| "news" "dictionary" "shortdoc") eos) . "Help")
                (,(rx (| (: "shell" eos) "IELM")) . "repl")
                (,(rx bos "sql") . "SQL")
                (,(rx bos "Dired") . "Dired")
                (,(rx (| (: "buffer" (| ?  "-selection-") "menu") "ibuffer") eos) . "BS")))
    (add-to-list 'mouse-buffer-menu-mode-groups gp))
  (setq tab-line-tabs-buffer-groups mouse-buffer-menu-mode-groups))

(use-package window
  :custom
  (kill-buffer-quit-windows t)
  (even-window-sizes nil)
  (fit-window-to-buffer-horizontally t)
  (window-sides-slots '(1 2 1 2))
  (switch-to-buffer-in-dedicated-window 'pop)
  ;; (display-buffer-alist
  ;;  `(("^\\*eldoc for"
  ;;     #1=(display-buffer-reuse-window
  ;;         display-buffer-below-selected)
  ;;     #11=(window-height . shrink-window-if-larger-than-buffer))
  ;;    ((or (major-mode . bs-mode)
  ;;         "^\\*Buffer List\\*\\'")
  ;;     #1# #11#)
  ;;    ((or ,(regexp-quote shell-command-buffer-name)
  ;;         ,(regexp-quote shell-command-buffer-name-async)
  ;;         ,(regexp-quote shell-command-default-error-buffer))
  ;;     (display-buffer-reuse-window
  ;;      display-buffer-reuse-mode-window
  ;;      display-buffer-in-previous-window
  ;;      display-buffer-below-selected)
  ;;     (mode . (fundamental-mode shell-mode))
  ;;     #11# #21=(inhibit-same-window . nil)
  ;;     #41=(window-parameters . ((no-other-window . t))))
  ;;    ((major-mode . completion-list-mode)
  ;;     #3=display-buffer-at-bottom #11#)))
  ;; :config
  ;; (if zr-sys-android-gui-p
  ;;     (setq window-sides-slots '(0 0 0 0))
  ;;   (dolist (v `(((or (major-mode . Info-mode)
  ;;                     (major-mode . help-mode)
  ;;                     (major-mode . apropos-mode)
  ;;                     (major-mode . emacs-news-mode)
  ;;                     (major-mode . emacs-news-view-mode)
  ;;                     ,(rx bos ?* (| (: (? "Wo") "Man") "Dictionary" "Shortdoc")))
  ;;                 #2=display-buffer-in-side-window
  ;;                 (side . right)
  ;;                 #41=(window-parameters . ((no-other-window . t)))
  ;;                 #21=(window-width . 80))
  ;;                ((or (major-mode . proced-mode)
  ;;                     (major-mode . inferior-emacs-lisp-mode)
  ;;                     ,(rx (| "diff" "xref" "grep" "Occur") ?* eos))
  ;;                 (display-buffer-reuse-mode-window
  ;;                  display-buffer-in-previous-window
  ;;                  display-buffer-in-direction)
  ;;                 #21# (direction . leftmost)
  ;;                 (mode . ( proced-mode xref--xref-buffer-mode
  ;;                           diff-mode grep-mode occur-mode))
  ;;                 #31=(inhibit-same-window . nil))
  ;;                ("\\e?shell\\*\\'"
  ;;                 #2# (side . top)
  ;;                 #12=(window-height . 0.5))))
  ;;     (add-to-list 'display-buffer-alist v)))
  )

(use-package saveplace :hook (emacs-startup . save-place-mode))

(use-package recentf
  :hook emacs-startup
  :init
  (define-key zr-menu [recentf]
              '(menu-item "recentf" recentf))
  :config
  (recentf-mode)
  :custom
  (recentf-max-saved-items 1000)
  (recentf-exclude `("/data/data/com\\.termux/files/usr/tmp" "/tmp/" "/ssh:"
                     "/sshx:" ,(file-name-concat package-user-dir ".*-autoloads\\.el\\'"))))

(use-package term
  :hook
  ((term-mode . (lambda ()
                  (tab-line-mode -1)
                  (mode-line-invisible-mode 1)))))

(use-package esh-mode
  :init
  (define-key zr-menu [eshell]
              '(menu-item "eshell" eshell))
  :bind
  ( :map eshell-proc-mode-map
    ;; Kill eshell buffer if no process, like `comint-send-eof'
    ("C-c C-d" . (lambda () (interactive)
                   (or (eshell-send-eof-to-process)
                       (kill-current-buffer)))))
  ( :repeat-map eshell-command-repeat-map
    ("C-b" . nil)
    ("C-f" . nil)
    ("b" . eshell-backward-argument)
    ("f" . eshell-forward-argument))
  ( :repeat-map eshell-prompt-repeat-map
    ("C-n" . nil)
    ("C-p" . nil)
    ("n" . eshell-next-prompt)
    ("p" . eshell-previous-prompt)
    :exit
    ("m" . eshell-copy-old-input))
  :custom
  (eshell-lexical-binding t)
  (eshell-aliases-file nil)
  (eshell-pushd-dunique t)
  (eshell-pushd-dextract t)
  (eshell-scroll-to-bottom-on-output 'others)
  (eshell-history-size 1000)
  (eshell-hist-ignoredups 'erase)
  (eshell-history-isearch 'dwim)
  (eshell-visual-options '(("nix" "--help")
                           ("hermes" "--tui")
                           ("nixos-rebuild" "--help")))
  :config
  (modify-syntax-entry ?' "\"" eshell-mode-syntax-table)
  (add-hook 'eshell-expand-input-functions #'eshell-expand-history-references)
  (dolist (mod '(eshell-smart eshell-elecslash eshell-tramp eshell-xtra))
    (add-to-list 'eshell-modules-list mod)))

(use-package zr-eshell
  :bind (:map eshell-mode-map ("C-c C-v" . zr-eshell-pop-output))
  :custom
  (zr-eshell-interpreters '(("ps1" "powershell" "-NoLogo" "-NoProfile" "-NonInteractive" "-File")
                            ("py" "uv" "run" "-s")))
  :config
  (defalias 'eshell/import-bookmark #'zr-eshell-import-bookmarks)
  (defalias 'eshell/with-editor-maybe #'zr-eshell-set-editor)
  (require 'em-term)
  (dolist (command '("ssh"
                     "usql"
                     "gopass"))
    (add-to-list 'eshell-visual-commands command))
  (add-to-list 'eshell-visual-subcommands '("xpra" "attach"))
  (when zr-sys-winnt-p
    (add-to-list 'eshell-visual-subcommands '("scoop.cmd" "update" "install"))
    (add-to-list 'eshell-interpreter-alist
                 (cons "\\.\\(?:py\\|ps1\\)\\'" #'zr-eshell-script-interpreter))))

(use-package comint
  :bind
  (:map comint-mode-map
        ("SPC" . comint-magic-space))
  :custom
  (comint-input-autoexpand 'input)
  (comint-insert-previous-argument-from-end t)
  (comint-prompt-read-only t)
  (comint-input-ignoredups t)
  (comint-completion-recexact t)
  (comint-completion-autolist t)
  (comint-scroll-to-bottom-on-output 'others)
  :config
  (dolist (hook '(comint-strip-ctrl-m
                  comint-truncate-buffer
                  comint-osc-process-output))
      (add-hook 'comint-output-filter-functions hook)))

(use-package zr-comint
  :hook ((comint-mode . zr-comint-history-mode) (shell-mode . zr-comint-shell-setup))
  :custom (zr-comint-kill-buffer-on-exit t))

(use-package compile
  :custom
  (compilation-environment '("TERM=xterm-256color"))
  (ansi-osc-for-compilation-buffer t)
  :config
  (unless zr-sys-winnt-p
    (with-eval-after-load 'tramp
      (remove-hook 'compilation-mode-hook
                   #'tramp-compile-disable-ssh-controlmaster-options)))
  (add-hook 'compilation-filter-hook #'ansi-color-compilation-filter)
  (add-hook 'compilation-filter-hook #'ansi-osc-compilation-filter))

(use-package gdb-mi
  :custom
  (gdb-many-windows t)
  (gdb-show-main t))

(use-package outline
  :custom
  (outline-minor-mode-use-buttons 'in-margins)
  (outline-minor-mode-cycle t)
  (outline-use-comment-regexp t)
  :bind
  ( :repeat-map outline-mode-repeat-map
    ("n" . outline-next-visible-heading)
    ("p" . outline-previous-visible-heading))
  :config
  (require 'foldout))

(use-package url
  :custom
  (url-privacy-level 'high)
  (url-mime-language-string "zh-CN,zh;q=0.9,en;q=0.8,en-GB;q=0.7,en-US;q=0.6")
  (url-cookie-trusted-urls '())
  (url-cookie-untrusted-urls '(".*"))
  (url-gateway-local-host-regexp (rx (| (group (| ?. bos)
                                               (| "mshome.net"
                                                  "localhost"
                                                  "local"))
                                        (group bos (| "127.0.0.1")))
                                     eos)))

(use-package filesets :defer 10
  :unless zr-sys-android-p
  :config
  (filesets-init))

(use-package filecache
  :config
  (setq file-cache-alist '(("init.el" "~/.emacs.d/")
                           ("default.el" "~/.emacs.d/user-lisp/"))))

(use-package zr-shadowfile
  :if (locate-library "zr-shadowfile")
  :custom
  (zr-shadowfile-noquery t))

(use-package treesit :defer 1
  :after prog-mode
  :custom
  (treesit-font-lock-level 4)
  (treesit-enabled-modes t)
  :config
  (pcase system-type
    ((and 'windows-nt
          (let ts-extra (substitute-in-file-name
                         "$USERPROFILE/scoop/apps/treesit-langs/current"))
          (guard (file-directory-p ts-extra)))
     (add-to-list 'treesit-extra-load-path ts-extra)))
  (pcase-dolist (`(,lang . ,src)
                 '((bash "https://github.com/tree-sitter/tree-sitter-bash")
                   (go "https://github.com/tree-sitter/tree-sitter-go")
                   (python "https://github.com/tree-sitter/tree-sitter-python")
                   (lua "https://github.com/tree-sitter-grammars/tree-sitter-lua")
                   (sql "https://github.com/DerekStride/tree-sitter-sql" "gh-pages")
                   (gdscript "https://github.com/PrestonKnopp/tree-sitter-gdscript")
                   (rust "https://github.com/tree-sitter/tree-sitter-rust")
                   ;; ini
                   (cmake "https://github.com/uyha/tree-sitter-cmake")
                   (dockerfile "https://github.com/camdencheek/tree-sitter-dockerfile")
                   (nix "https://github.com/nix-community/tree-sitter-nix")
                   (yaml "https://github.com/tree-sitter-grammars/tree-sitter-yaml")
                   (toml "https://github.com/tree-sitter-grammars/tree-sitter-toml")
                   (json "https://github.com/tree-sitter/tree-sitter-json")
                   ;; frontend
                   (html "https://github.com/tree-sitter/tree-sitter-html")
                   (css "https://github.com/tree-sitter/tree-sitter-css")
                   (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "master" "src")
                   (jsdoc "https://github.com/tree-sitter/tree-sitter-jsdoc")
                   (tsx . ("https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src"))
                   ;; doc
                   (markdown-inline "https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown-inline/src")
                   (markdown . ("https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown/src"))))
    (unless (assoc lang treesit-language-source-alist)
      (push (cons lang src) treesit-language-source-alist))))

(use-package markdown-ts-mode
  :if (treesit-language-available-p 'markdown)
  :mode "\\.md\\'"
  :custom
  (markdown-ts-display-remote-inline-images 'download)
  :config
  (when (require 'markdown-ts-mode-x nil t)
    (bind-keys
     :map markdown-ts-mode-map
     ("C-c C-e" . markdown-ts-convert))
    (let* ((pandoc-data-dir (expand-file-name "pandoc/_tangle"
                                              zr-dotfiles-dir))
           (pandoc-args `("-d" ,(expand-file-name "common" pandoc-data-dir)))
           (docx-pandoc (list :command "pandoc"
                              :input '(file stdin)
                              :output '(file)
                              :arguments-function
                              (lambda (input-file output-file)
                                (append
                                 pandoc-args
                                 (list "-f" "gfm"
                                       "-t" "docx"
                                       "-o" output-file)
                                 (when input-file
                                   (list input-file))))))
           (pdf-pandoc (alist-get 'pandoc
                                  (alist-get 'pdf markdown-ts-converters))))
      
      (setf (alist-get 'docx markdown-ts-converters)
            (list (cons 'pandoc docx-pandoc)))
      (setf (plist-get pdf-pandoc :arguments-function)
            (lambda (input-file output-file)
              (append (list "-f" "gfm"
                            "-t" "pdf"
                            "-o" output-file)
                      pandoc-args
                      (when input-file
                        (list input-file))))))
    (if (display-graphic-p)
        (setq markdown-ts-default-converter '(docx . pandoc)
              markdown-ts-convert-display-function 'browse-url-of-file)
      (setq markdown-ts-default-converter '(html . pandoc)))))

(use-package cmake-ts-mode
  :if (treesit-language-available-p 'cmake)
  :mode "\\(?:CMakeLists\\.txt\\|\\.cmake\\)\\'"
  :init
  ;; https://www.internalpointers.com/post/modern-cmake-beginner-introduction
  ;; https://cliutils.gitlab.io/modern-cmake/README.html
  (with-eval-after-load 'autoinsert
    (add-to-list 'auto-insert-alist
                 '("CMakeLists\\.txt\\'" "Project: "
                   "cmake_minimum_required(VERSION 3.20)" n
                   "project(" str n
                   "        VERSION 0.1" n
                   "        LANGUAGES "
                   (setq v1 (completing-read "language: " '("CXX" "C"))) n
                   ")" n n
                   "set(CMAKE_EXPORT_COMPILE_COMMANDS ON)" n n
                   "add_executable(" str ?\  _ ")" n n
                   (when (string= v1 "CXX")
                     (setq v1 "default_compiler_flags"
                           v2 "cxx_std_23")
                     (insert
                      "add_library(" v1 " INTERFACE)\n"
                      "set(gcc_like_cxx \"$<COMPILE_LANG_AND_ID:CXX,ARMClang,AppleClang,Clang,GNU,LCC>\")\n"
                      "set(msvc_cxx \"$<COMPILE_LANG_AND_ID:CXX,MSVC>\")\n"
                      "target_compile_features(" v1 " INTERFACE " v2 ")\n"
                      "target_compile_options(" v1 " INTERFACE\n"
                      "  \"$<${gcc_like_cxx}:$<BUILD_INTERFACE:-Wall;-Wextra;-Wshadow;-Wformat=2;-Wunused>>\"\n"
                      "  \"$<${msvc_cxx}:$<BUILD_INTERFACE:-W3>>\"\n"
                      ")\n\n"
                      "target_compile_features(" str " PRIVATE " v2 ")\n"
                      "target_link_libraries(" str " PUBLIC " v1 ")"))
                   n))))

(use-package custom
  :custom
  (custom-buffer-done-kill t))

(use-package table
  :custom-face
  (table-cell ((t (:inherit highlight :foreground nil :background nil)))))

(use-package calc
  :config
  (setq math-additional-units
        '((bit "b" "bit")
          (byte "8 b" "byte")
          (KB "1024 byte" "KB")
          (MB "1024 KB" "MB")
          (GB "1024 MB" "GB")
          (TB "1024 GB" "TB")
          (PB "1024 TB" "PB")
          (EB "1024 PB" "EB")
          (kb "1000 byte" "kb")
          (mb "1000 kb" "mb")
          (gb "1000 mb" "gb")
          (tb "1000 gb" "tb")
          (pb "1000 tb" "pb")
          (eb "1000 pb" "eb"))
        math-units-table nil
        calc-display-trail nil))

(use-package appt :defer 2
  ;; :custom
  ;; (appt-message-warning-time 60)
  ;; (appt-display-interval 5)
  :config
  (appt-activate 1))

(use-package zr-notify
  :after appt :demand t
  :custom (appt-disp-window-function #'zr-notify-appointment)
  :config
  (when (and (getenv "SSH_CONNECTION")
             (equal (getenv "TERM_PROGRAM") "WezTerm"))
    (setq zr-notify-function #'zr-notify-terminal))
  (let ((notice '(("20:00" "Check out agenda" 0))))
    (zr-notify-add-reminders notice))
  (zr-notify-mode 1))

(use-package org
  :init
  (setq org-directory "~/org")
  (put 'org-reverse-note-order 'safe-local-variable 'booleanp)
  (defvar zr-org-menu (make-sparse-keymap "org-menu")
    "My useful org menu in `zr-menu'.")
  (define-key zr-menu [org-menu]
              (list 'menu-item "org-menu" zr-org-menu))
  :hook
  (org-mode . (lambda ()
                (modify-syntax-entry ?< "." org-mode-syntax-table)
                (modify-syntax-entry ?> "." org-mode-syntax-table)))
  :bind
  ( :map org-mode-map
    ("C-," . nil)
    ("C-'" . nil)
    ("C-c $" . org-cycle-agenda-files))
  ( :repeat-map zr-org-cycle-repeat-map
    ("$" . org-cycle-agenda-files))
  ( :repeat-map zr-org-block-repeat-map
    ("f" . org-next-block)
    ("b" . org-previous-block)
    ("c" . org-fold-hide-block-toggle)
    :exit
    ("u" . org-up-element))
  :custom
  (org-odd-levels-only t)
  (org-read-date-popup-calendar nil)
  (org-fontify-done-headline nil)
  ;; (org-replace-disputed-keys t "see `'org-disputed-keys'")
  (org-special-ctrl-a/e t)
  (org-special-ctrl-k t)
  (org-cycle-emulate-tab 'whitestart)
  (org-use-speed-commands t)
  (org-goto-auto-isearch nil)
  (org-goto-interface 'outline-path-completion)
  (org-default-notes-file (file-name-concat org-directory "inbox.org"))
  (org-use-sub-superscripts '{})
  (org-startup-folded t)
  (org-cycle-hide-block-startup t)
  (org-archive-mark-done t)
  (org-archive-location "archive/%s::datetree/")
  (org-use-fast-todo-selection 'expert)
  (org-treat-S-cursor-todo-selection-as-state-change nil)
  ;; (org-todo-keywords
  ;;  '((sequence "TODO(t)" "WAIT(w@/!)" "DOING(i!)" "|" "DONE(d!)" "OBSOLETE(o@)")))
  (org-fast-tag-selection-include-todo t)
  (org-track-ordered-property-with-tag t)
  (org-tag-alist '(;; locale
                   (:startgroup)
                   ("home" . ?h)
                   ("work" . ?w)
                   (:endgroup)
                   (:newline)
                   ;; scale
                   (:startgroup)
                   ("one-shot" . ?o)
                   ("project" . ?j)
                   ("tiny" . ?t)
                   (:endgroup)
                   ;; misc
                   ("norefile")
                   ("noexport")
                   ("meta")
                   ("review")
                   ("reading")))
  (org-log-done 'time)
  (org-log-into-drawer t)
  :config
  (org-babel-do-load-languages
   'org-babel-load-languages
   (cl-delete-if-not
    (lambda (pair)
      (locate-library (concat "ob-" (symbol-name (car pair)))))
    '((C . t)
      (R . nil)
      (awk . t)
      (calc . t)
      (ditaa . nil)
      (dot . nil)
      (emacs-lisp . t)
      (eshell . t)
      (gnuplot . t)
      (haskell . nil)
      (jq . t)
      (js . t)
      (latex . nil)
      (ledger . nil)
      (lua . t)
      (makefile . t)
      (ocaml . nil)
      (octave . nil)
      (org . t)
      (plantuml . t)
      (python . t)
      (ruby . nil)
      (screen . nil)
      (sed . t)
      (shell . t)
      (sql . t)
      (sqlite . t))))
  (dolist (mod '(org-tempo
                 org-crypt
                 org-habit
                 org-protocol))
    (add-to-list 'org-modules mod)))

(use-package zr-org
  :hook (org-mode . zr-org-mode)
  :commands (zr-org-table-select org-dblock-write:zr-file-finder)
  :bind (:map org-mode-map ("C-c i n" . zr-org-insert-noweb) ("C-c i c" . zr-org-insert-call))
  :config
  (with-eval-after-load 'org-tempo
    (dolist (entry '(("d" . "header") ("n" . "name")))
      (setf (alist-get (car entry) org-tempo-keywords-alist nil nil #'equal) (cdr entry)))
    (org-tempo-add-templates)
    (tempo-define-template "zr-org-noweb"
                           '((call-interactively #'zr-org-insert-noweb))
                           "<N" "Insert a noweb reference" 'org-tempo-tags)
    (tempo-define-template "zr-org-call"
                           '((call-interactively #'zr-org-insert-call))
                           "<x" "Insert a Babel call" 'org-tempo-tags)))

(use-package org-attach
  :custom
  (org-attach-archive-delete 'ask)
  :config
  (require 'org-attach-git))

(use-package org-clock
  :init
  (define-key zr-org-menu [org-clock-in]
              '(menu-item "clock-in" org-clock-in))
  (define-key zr-org-menu [org-clock-in-last]
              '(menu-item "clock-in-last" org-clock-in-last))
  (define-key zr-org-menu [org-clock-out]
              '(menu-item "clock-out" org-clock-out))
  (define-key zr-org-menu [org-clock-goto]
              '(menu-item "clock-goto" org-clock-goto))
  :custom
  (org-clock-out-remove-zero-time-clocks t)
  (org-clock-persist 'history)
  (org-clock-in-resume t)
  (org-timer-default-timer 5)
  (org-clock-clocked-in-display 'frame-title)
  ;; (org-clock-in-switch-to-state "DOING")
  :init
  (put 'org-timer-default-timer 'safe-local-variable #'natnump)
  :config
  (org-clock-persistence-insinuate))

(use-package org-crypt
  :config
  (org-crypt-use-before-save-magic)
  (add-to-list 'org-tag-alist (cons org-crypt-tag-matcher ?c) t)
  (add-to-list 'org-tags-exclude-from-inheritance org-crypt-tag-matcher))

(use-package org-list
  :custom
  (org-list-demote-modify-bullet '(("+" . "-") ("-" . "+")))
  (org-list-use-circular-motion t))

(use-package org-table
  ;; :hook (text-mode . turn-on-orgtbl)
  :custom
  ;; (org-table-header-line-p t)
  (org-table-use-standard-references t)
  (org-table-automatic-realign nil))

(use-package org-agenda
  :bind
  (:map global-map
        ("C-c a" . org-agenda))
  :custom
  (org-agenda-files (mapcar (apply-partially #'file-name-concat org-directory)
                            '("work.org"
                              "personal.org")))
  (org-agenda-compact-blocks t)
  (org-agenda-sticky t)
  (org-agenda-start-on-weekday nil)
  (org-agenda-span 'day)
  ;; (org-agenda-sorting-strategy
  ;;  '((agenda habit-down time-up user-defined-up effort-up category-keep)
  ;;    (todo category-up effort-up)
  ;;    (tags category-up effort-up)
  ;;    (search category-up)))
  (org-agenda-window-setup 'current-window)
  (org-agenda-clockreport-parameter-plist '(:link t :maxlevel 3))
  (org-agenda-dim-blocked-tasks nil)
  (org-agenda-inhibit-startup t)
  ;; (org-agenda-use-tag-inheritance nil)
  ;; (org-agenda-ignore-properties '(effort appt stats category))
  (org-agenda-custom-commands
   `(("w" "Work"
      ((agenda "")
       (todo "TODO")
       ;; (todo "DOING")
       )
      ((org-agenda-files (list (expand-file-name "work.org" org-directory)))))
     ("p" "Personal"
      ((agenda "")
       (todo "TODO")
       ;; (todo "DOING")
       )
      ((org-agenda-files (list (expand-file-name "personal.org" org-directory)))))))
  :config
  (add-hook 'org-agenda-finalize-hook #'org-agenda-to-appt)
  (org-agenda-to-appt t))

(use-package org-capture
  :bind
  (:map global-map
        ("C-c c" . org-capture))
  :custom
  (org-protocol-default-template-key "c")
  (org-capture-templates
   `(("j" "Journal" entry
      (file+olp+datetree ,(expand-file-name "journal.org" org-directory))
      "* %?\n%U\n%a\n")

     ("s" "scratch" plain
      (file+olp+datetree ,(expand-file-name "_scratch.org" org-directory))
      "%a")

     ("c"
      "org protocol"
      entry
      (file+headline ,(expand-file-name "protocol.org" org-directory) "Inbox")
      ,(string-join
        '("* %:description"
          ":PROPERTIES:"
          ":CREATED: %U"
          ":END:"
          "%:annotation"
          "%i"
          ""
          "%?")
        "\n")
      :prepend t
      :empty-lines 1)

     ("p" "Personal" entry
      (file+headline ,(expand-file-name "personal.org" org-directory) "Inbox")
      "* TODO %?\n%U\n%a\n")

     ("w" "Work" entry
      (file+headline ,(expand-file-name "work.org" org-directory) "Inbox")
      "* TODO %?\n%U\n%a\n"))))

(use-package org-refile
  :custom
  (org-log-refile 'time)
  (org-refile-use-cache t)
  (org-refile-active-region-within-subtree t)
  (org-outline-path-complete-in-steps nil)
  (org-refile-targets '((org-agenda-files . (:maxlevel 1))))
  (org-refile-use-outline-path 'file)
  (org-refile-allow-creating-parent-nodes 'confirm)
  (org-refile-target-verify-function
   (lambda ()
     (not (member "norefile" (org-element-property :tags (org-element-at-point)))))))

(use-package org-src
  :custom
  (org-src-preserve-indentation t)
  :config
  (dolist (l '(("json" . json-ts)
               ("caddy" . caddyfile)
               ("lua" . lua-ts)
               ("py" . python-ts)
               ("yml" . yaml-ts)))
    (add-to-list 'org-src-lang-modes l)))

(use-package org-protocol
  :config
  (when zr-sys-android-gui-p
    (define-advice org-protocol-check-filename-for-protocol
        (:filter-args (args) compat-android-gui)
      "Remove prefix when called by intent."
      (let ((h (getenv "HOME"))
            (f (car args)))
        (when (string-prefix-p (format "%s/%s:/" h org-protocol-the-protocol) f)
          (setcar args (substring f (1+ (length h)))))
        args))))

(use-package zr-org-protocol
  :after org-protocol :demand t
  :commands zr-org-protocol-register-windows
  :config (zr-org-protocol-mode 1))

(use-package ol
  :commands org-insert-link-global
  :init
  (define-key zr-org-menu [org-store-link]
              '(menu-item "store-link" org-store-link))
  :bind
  ( :repeat-map zr-org-link-repeat-map
    ("n" . org-next-link)
    ("p" . org-previous-link)
    ("o" . org-open-at-point))
  :custom
  (org-id-link-to-org-use-id 'create-if-interactive)
  (org-link-use-indirect-buffer-for-internals t)
  :config
  (setcdr (assoc 'file org-link-frame-setup) 'find-file))

(use-package zr-org-link
  :after ol :demand t
  :commands zr-org-link-open-wezterm
  :config
  (zr-org-link-mode 1)
  (add-hook 'org-open-at-point-functions #'zr-org-link-open-at-point))

(use-package ob
  :bind
  (:repeat-map zr-ob-repeat-map
               ("Z" . org-babel-switch-to-session)
               ("a" . org-babel-sha1-hash)
               ("c" . org-babel-check-src-block)
               ("d" . org-babel-demarcate-block)
               ("e" . org-babel-execute-maybe)
               ("f" . org-babel-tangle-file)
               ("g" . org-babel-goto-named-src-block)
               ("i" . org-babel-lob-ingest)
               ("j" . org-babel-insert-header-arg)
               ("k" . org-babel-remove-result-one-or-many)
               ("l" . org-babel-load-in-session)
               ("m" . org-babel-mark-block)
               ("n" . org-babel-next-src-block)
               ("o" . org-babel-open-src-block-result)
               ("p" . org-babel-previous-src-block)
               ("r" . org-babel-goto-named-result)
               ("t" . org-babel-tangle)
               ("u" . org-babel-goto-src-block-head)
               ("x" . org-babel-do-key-sequence-in-edit-buffer)
               ("z" . org-babel-switch-to-session-with-code)
               :exit
               ("E" . org-edit-special)
               ("I" . org-babel-view-src-block-info)
               ("N" . org-narrow-to-block)
               ("v" . org-babel-expand-src-block))
  :custom
  (org-plantuml-exec-mode 'plantuml)
  (org-babel-lua-mode 'lua-ts-mode)
  :config
  ;; (add-to-list 'display-buffer-alist
  ;;              `(,(regexp-quote org-babel-error-buffer-name)
  ;;                display-buffer-no-window
  ;;                (allow-no-window . t)))
  (put 'org-babel-tangle-use-relative-file-links 'safe-local-variable 'null)
  (setq org-babel-default-header-args
        (append '((:noweb . "yes")
                  (:comments . "link")
                  (:eval . "never-export")
                  (:results . "silent"))
                (cl-delete-if (lambda (a) (memq a '( :noweb :results
                                                :comments :eval)))
                              org-babel-default-header-args :key #'car)))
  (setq org-babel-default-header-args:diff '((:comments . "no")))
  (with-eval-after-load 'ob-org
    (defalias #'org-babel-expand-body:jq #'org-babel-expand-body:org)
    (dolist (l '("conf"
                 "conf-space"
                 "conf-unix"
                 "conf-windows"
                 "diff"
                 "json"
                 "caddy"
                 "text"
                 "toml"
                 "yml"))
      (dolist (f '("org-babel-expand-body"
                   "org-babel-execute"))
        (defalias (intern (format "%s:%s" f l))
          (intern (concat f ":org"))))))
  (with-eval-after-load 'ob-plantuml
    (define-advice org-babel-plantuml-make-body (:filter-return (body) start-at-begin)
      "Move `@start' to first line, avoid define variable before start."
      (replace-regexp-in-string "\\([^z-a]+\\)\\(^@start.+\\)" "\\2\n\\1" body))
    (setq org-babel-default-header-args:plantuml
          (cons '(:results . "replace verbatim")
                (assq-delete-all :results org-babel-default-header-args:plantuml)))))

(use-package zr-org-babel
  :hook (org-mode . zr-org-babel-mode)
  :commands zr-org-babel-execute-nearby
  :bind (:map org-babel-map ("v" . zr-org-babel-expand)
              ("q" . zr-org-babel-display-result) ("m" . zr-org-babel-execute-named))
  :config
  (setq org-babel-default-header-args:ahk '((:shebang . "#Requires AutoHotkey 2.0+"))
        org-babel-default-header-args:bat '((:prologue . "SETLOCAL") (:epilogue . "ENDLOCAL")))
  (zr-org-babel-bat-mode 1)
  (keymap-set org-src-mode-map "C-x C-s" #'zr-org-babel-save-source)
  (add-hook 'org-src-mode-hook #'smerge-start-session))

(use-package zr-org-tangle
  :after ob-tangle :demand t
  :commands (zr-org-tangle-path zr-org-tangle-detangle)
  :config (zr-org-tangle-id-mode 1))

(use-package ox
  :custom
  (org-export-dispatch-use-expert-ui t)
  (org-export-coding-system 'utf-8)
  (org-export-with-author nil)
  (org-export-with-smart-quotes t)
  (org-export-with-sub-superscripts nil)
  (org-export-backends '(org html latex md ascii icalendar))
  (org-html-table-default-attributes '(:border "2" :cellspacing "0" :cellpadding "6" :rules "all" :frame "border"))
  (org-html-postamble nil)
  (org-latex-pdf-process '("tectonic %f"))
  (org-latex-default-class "ctexart")
  (org-latex-hyperref-template "\\hypersetup{
 pdfborder={0 0 0},
 pdfauthor={%a},
 pdftitle={%t},
 pdfkeywords={%k},
 pdfsubject={%d},
 pdfcreator={%c}, 
 pdflang={%L}}
")
  (org-latex-packages-alist '(("margin=1in,a4paper" "geometry" nil)
                              ("" "fvextra" nil)))
  :config
  (with-eval-after-load 'ox-latex
    (add-to-list 'org-latex-classes
                 '("ctexart" "\\documentclass[utf8]{ctexart}"
                   ("\\section{%s}" . "\\section*{%s}")
                   ("\\subsection{%s}" . "\\subsection*{%s}")
                   ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                   ("\\paragraph{%s}" . "\\paragraph*{%s}")
                   ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))
    (add-to-list 'org-latex-classes
                 '("ctexbook" "\\documentclass[utf8]{ctexbook}"
                   ("\\part{%s}" . "\\part*{%s}")
                   ("\\chapter{%s}" . "\\chapter*{%s}")
                   ("\\section{%s}" . "\\section*{%s}")
                   ("\\subsection{%s}" . "\\subsection*{%s}")
                   ("\\subsubsection{%s}" . "\\subsubsection*{%s}")))))

(use-package zr-org-export
  :after ox :demand t
  :config (zr-org-export-mode 1))

(use-package zr-ffmpeg
  :commands zr-ffmpeg)

(use-package package
  :custom
  ;; (package-install-upgrade-built-in t)
  ;; (package-pinned-packages nil)
  (package-review-policy t)
  (package-review-diff-command '("git" "diff" "--no-index" "--color=never" "--diff-filter=d"))
  (package-quickstart t)
  (package-quickstart-file (locate-user-emacs-file "_package-quickstart.el"))
  (package-archives '(("gnu" . "https://mirrors.ustc.edu.cn/elpa/gnu/")
                      ("nongnu" . "https://mirrors.ustc.edu.cn/elpa/nongnu/")
                      ("melpa" . "https://mirrors.ustc.edu.cn/elpa/melpa/")))
  :init
  (package-initialize)
  :config
  (add-hook 'kill-emacs-hook
            (lambda ()
              (when package-selected-packages
                (package-autoremove)))))

(use-package engrave-faces :defer nil
  :if (package-installed-p 'engrave-faces)
  :after org
  :config
  (setq org-latex-src-block-backend 'engraved))

(use-package htmlize
  :if (package-installed-p 'htmlize))

(use-package auth-source-xoauth2-plugin
  :if (package-installed-p 'auth-source-xoauth2-plugin)
  :custom
  (auth-source-xoauth2-plugin-mode t))

(use-package caddyfile-mode
  :if (package-installed-p 'caddyfile-mode)
  :mode (("Caddyfile\\'" . caddyfile-mode)
         ("caddy\\.conf\\'" . caddyfile-mode))
  :hook
  (caddyfile-mode . (lambda ()
                      (kill-local-variable 'tab-width)
                      (kill-local-variable 'indent-tabs-mode))))

(use-package ahk-mode
  :if (package-installed-p 'ahk-mode)
  :mode "\\.ahk\\'"
  ;; [[elisp:(package-generate-autoloads "ahk-mode" (expand-file-name "ahk-mode" package-user-dir))]]
  :vc ( :url "https://github.com/zyt-zsn/ahk-mode"
        :lisp-dir "."
        :rev "9e293237eab1626f7c539dec8fd878a0308a96f2")
  :custom
  (ahk-chm-path (substitute-in-file-name "$USERPROFILE/scoop/apps/autohotkey/current/v2/AutoHotkey.chm"))
  (ahk-indent-offset 2))

(use-package html-ts-mode
  :init
  (put 'html-ts-indent-offset 'safe-local-variable #'natnump))

(use-package lua-ts-mode
  :mode "\\.lua\\'"
  :custom
  (lua-ts-indent-offset 2))

(use-package nix-ts-mode
  :if (package-installed-p 'nix-ts-mode)
  :mode "\\.nix\\'"
  :config
  (setq-mode-local nix-ts-mode
                   buffer-file-coding-system 'prefer-utf-8-unix)
  (with-eval-after-load 'org-src
    (add-to-list 'org-src-lang-modes '("nix" . nix-ts))))

(use-package gdscript-mode
  :if (package-installed-p 'gdscript-mode)
  :custom
  (gdscript-debug-port 6006)
  (gdscript-use-tab-indents t)
  (gdscript-indent-offset 4)
  (gdscript-godot-executable "godot-mono")
  (gdscript-gdformat-save-and-format t)
  :config
  (when (treesit-language-available-p 'gdscript)
    (with-eval-after-load 'eglot
      (setq eglot-server-programs
            (cons '((gdscript-mode gdscript-ts-mode) "127.0.0.1" 6005)
                  (assq-delete-all 'gdscript-mode eglot-server-programs))))
    (add-to-list 'major-mode-remap-alist
                 '(gdscript-mode . gdscript-ts-mode))))

(use-package magit
  :if (package-installed-p 'magit)
  :custom
  (magit-commit-show-diff nil)
  (magit-branch-direct-configure nil)
  (magit-refresh-status-buffer nil)
  (magit-tramp-pipe-stty-settings 'pty)
  (magit-wip-mode-lighter nil))

(use-package with-editor
  :if (and (not (eq system-type 'windows-nt))
           (package-installed-p 'with-editor))
  :custom
  (shell-command-with-editor-mode t)
  :hook
  ((#1=( shell-mode
         eshell-mode
         term-exec-hook)
       . with-editor-export-editor)
   (#1# . with-editor-export-git-editor)))

(use-package dape
  :if (package-installed-p 'dape)
  :custom
  (dape-buffer-window-arrangement 'gud)
  :config
  (add-hook 'dape-compile-hook 'kill-buffer))

(use-package combobulate
  :if (package-installed-p 'combobulate)
  :vc (:url "https://github.com/mickeynp/combobulate")
  :preface
  (setq combobulate-key-prefix "C-c j")
  :hook
  ((tsx-ts-mode typescript-ts-mode json-ts-mode yaml-ts-mode css-ts-mode js-ts-mode python-ts-mode) . combobulate-mode)
  :init
  (when (package-installed-p 'html-ts-mode)
    (add-hook 'html-ts-mode-hook 'combobulate-mode)))

(use-package anki-editor
  :if (package-installed-p 'anki-editor)
  :vc (:url "https://github.com/anki-editor/anki-editor" :rev :newest))

(use-package plantuml-mode
  :if (package-installed-p 'plantuml-mode)
  :custom
  (plantuml-default-exec-mode 'executable)
  (plantuml-indent-level 2))

(use-package gnuplot
  :if (package-installed-p 'gnuplot)
  :mode ("\\.gp\\'" . gnuplot-mode))

;; https://karthinks.com/software/avy-can-do-anything/
(use-package avy
  :if (package-installed-p 'avy)
  :bind
  (("M-g M-g" . avy-goto-line)
   ("C-," . avy-goto-char-timer))
  ( :map isearch-mode-map
    ("M-j" . avy-isearch))
  :config
  (defun zr-avy-action-comment (pt)
    (if (> pt (point))
        (comment-or-uncomment-region (point) pt)
      (comment-or-uncomment-region pt (point))))
  (setf (alist-get ?\; avy-dispatch-alist) 'zr-avy-action-comment)
  (defun avy-action-embark (pt)
    (unwind-protect
        (save-excursion
          (goto-char pt)
          (embark-act))
      (select-window
       (cdr (ring-ref avy-ring 0))))
    t)
  (setf (alist-get ?. avy-dispatch-alist) 'avy-action-embark))

(use-package marginalia :after embark :defer 0
  :if (package-installed-p 'marginalia)
  :bind
  ( :map minibuffer-local-map
    ("M-A" . marginalia-cycle))
  :config
  (marginalia-mode))

;; https://karthinks.com/software/fifteen-ways-to-use-embark/
(use-package embark :after minibuffer :defer 1
  :if (package-installed-p 'embark)
  :bind
  (("C-." . embark-act)
   ("M-." . embark-dwim)
   ("C-h B" . embark-bindings))
  ( :map icomplete-fido-mode-map
    ("C-." . nil)
    :map icomplete-minibuffer-map
    ("C-." . nil))
  :custom
  (embark-quit-after-action nil)
  :config
  (setq prefix-help-command #'embark-prefix-help-command)
  ;; impact performance
  ;; (add-hook 'eldoc-documentation-functions #'embark-eldoc-first-target)
  (when-let* ((mixed (memq 'embark-mixed-indicator embark-indicators)))
    (setcar mixed 'embark-minimal-indicator))
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

(use-package denote
  :if (package-installed-p 'denote)
  :init
  (put 'denote-directory 'safe-local-variable 'stringp)
  (with-eval-after-load 'dired
    (bind-keys
     :map zr-dired-spc-prefix-map
     ("r" . denote-dired-rename-files)
     ("R" . denote-dired-rename-marked-files-with-keywords)))
  :custom
  (denote-backlinks-show-context t)
  (denote-date-prompt-use-org-read-date t)
  (denote-infer-keywords t)
  (denote-sort-keywords t)
  (denote-prompts '(title keywords))
  (denote-date-format nil)
  (denote-excluded-directories-regexp (rx bos (| "archive" "local") eos))
  :hook
  ((dired-mode . denote-dired-mode)
   (find-file . denote-fontify-links-mode))
  :config
  (setq denote-directory org-directory)
  (define-advice denote-rename-file-and-buffer (:before-while (old new) rename-dir)
    "Rename directory in dired."
    (if (and (file-directory-p old)
             (derived-mode-p 'dired-mode))
        (dired-rename-file old new nil)
      t))
  (unless (file-exists-p denote-directory)
    (make-directory denote-directory))
  (defun zr-denote-region-org-structure-template (_beg _end)
    (when (derived-mode-p 'org-mode)
      (activate-mark)
      (call-interactively 'org-insert-structure-template)))
  (add-hook 'denote-region-after-new-note-functions #'zr-denote-region-org-structure-template)
  (denote-rename-buffer-mode 1))

;; Popup completion-at-point
(use-package corfu
  :if (package-installed-p 'corfu)
  :hook prog-mode
  :bind
  (:map corfu-map
        ("SPC" . corfu-insert-separator)
        ("C-n" . corfu-next)
        ("C-p" . corfu-previous)))

;; Part of corfu
(use-package corfu-popupinfo
  :after corfu
  :hook corfu-mode
  :custom
  (corfu-popupinfo-delay '(0.25 . 0.1))
  (corfu-popupinfo-hide nil))

(use-package separedit
  :if (package-installed-p 'separedit)
  :hook (separedit-buffer-creation . auto-fill-mode)
  :bind ("C-c '" . separedit)
  :custom
  (separedit-default-mode 'org-mode)
  (separedit-preserve-string-indentation t)
  (separedit-continue-fill-column t)
  (separedit-remove-trailing-spaces-in-comment t)
  :config
  (with-eval-after-load 'viper
    (add-hook 'separedit-buffer-creation-hook
              #'viper-change-state-to-insert)))

(use-package lentic
  :if (package-installed-p 'lentic))

(use-package powershell
  :if (package-installed-p 'powershell)
  :bind
  ( :map powershell-mode-map
    ("M-`" . nil)
    ("C-`" . powershell-escape-selection))
  :config
  ;; powershell 5.1
  (setq-mode-local powershell-mode
                   buffer-file-coding-system 'utf-8-with-signature))

(use-package clutch
  :if (package-installed-p 'clutch)
  :vc (:url "https://github.com/LuciusChen/clutch" :rev :newest)
  :config
  (when sql-connection-alist
    (dolist (con sql-connection-alist)
      (let ((name (car con))
            (prop (cdr con)))
        (add-to-list
         'clutch-connection-alist
         (cons name
               `( :backend ,(eval (car-safe (alist-get 'sql-product prop)))
                  :host ,(car-safe (alist-get 'sql-server prop))
                  :port ,(car-safe (alist-get 'sql-port prop))
                  :user ,(car-safe (alist-get 'sql-user prop))
                  :password ,(car-safe (alist-get 'sql-password prop))
                  :database ,(car-safe (alist-get 'sql-database prop)))))))))

(use-package sqlformat
  :if (package-installed-p 'sqlformat)
  :init
  (put 'sqlformat-args 'safe-local-variable 'listp)
  :bind
  (:map sql-mode-map
        ("C-c C-f" . sqlformat))
  :custom
  (sqlformat-command 'sqlfluff))

(use-package flymake-sqlfluff
  :if (and (package-installed-p 'flymake-sqlfluff)
           (executable-find "sqlfluff"))
  :hook (sql-mode . flymake-sqlfluff-load))

(use-package envrc
  :if (package-installed-p 'envrc)
  :bind
  (:map envrc-mode-map
        ("C-c e" . envrc-command-map)))

(use-package buffer-env
  :if (package-installed-p 'buffer-env)
  :hook
  (((hack-local-variables
     comint-mode)
    . buffer-env-update)))

(use-package simple-httpd
  :if (package-installed-p 'simple-httpd)
  :custom
  (httpd-host "127.0.0.1")
  (httpd-serve-files nil)
  :config
  ;; Maybe adb proxy
  ;; adb shell settings put global http_proxy 192.168.xx.xxx:8888
  ;; adb shell settings delete global http_proxy

  ;; (defservlet* exec text/plain (cmd)
  ;;              (insert (string-trim-right
  ;;                       (shell-command-to-string cmd))))
  (httpd-start))

(use-package verb
  :if (package-installed-p 'verb)
  :bind
  ( :map org-mode-map
    ("C-c C-/" . verb-command-map)))

(use-package emms
  :if (package-installed-p 'emms)
  :custom
  (emms-directory (locate-user-emacs-file "_emms"))
  (emms-info-functions '(emms-info-native))
  (emms-info-asynchronously t)
  (emms-browser-covers #'emms-browser-cache-thumbnail-async)
  (emms-browser-thumbnail-small-size 64)
  (emms-browser-thumbnail-medium-size 128)
  (emms-source-playlist-default-format 'm3u)
  :config
  (emms-minimalistic)
  (require 'emms-history)
  (emms-history-load)
  (unless zr-sys-android-p
    (setq emms-player-list '(emms-player-mpv)))
  (add-to-list 'emms-track-initialize-functions #'emms-info-initialize-track)
  (setq emms-track-description-function #'emms-info-track-description)
  (require 'emms-cache)
  (emms-cache 1))

(use-package mpvi :after emms
  :if (package-installed-p 'mpvi))

(use-package plz
  :if (package-installed-p 'plz)
  :custom
  (plz-connect-timeout 10))

(use-package taxy
  :if (package-installed-p 'taxy)
  :init
  (with-eval-after-load 'shortdoc
    (define-advice shortdoc-add-function (:filter-args (args) fix-nil-section)
      "https://github.com/alphapapa/taxy.el/issues/19"
      (when-let* ((section-nil-p (not (cadr args)))
                  (group (car args)))
        (setcdr args `(,(symbol-name group) ,@(last args))))
      args)))

(use-package telega
  :custom
  (telega-use-images nil))

(use-package ement
  :if (package-installed-p 'ement)
  :vc ( :url "https://github.com/Thaodan/ement.el.git"
        :branch "personal_merger"
        :rev :newest)
  :bind
  ( :repeat-map ement-room-repeat-map
    ("z" . recenter)
    ("n" . ement-room-goto-next)
    ("p" . ement-room-goto-prev))
  :custom
  (ement-room-send-message-filter #'ement-room-send-org-filter) ; enable @
  (ement-room-send-typing nil)
  :config
  (ement-room-self-insert-mode))

(use-package devdocs-browser
  :if (package-installed-p 'devdocs-browser)
  :bind
  (:map help-map
        ("u" . devdocs-browser-open)
        ("U" . devdocs-browser-open-in))
  :config
  (add-to-list 'browse-url-handlers
               `(,(concat "\\`file://"
                          (when (memq system-type '(windows-nt ms-dos))
                            "/")
                          (regexp-quote devdocs-browser-data-directory))
                 . eww-browse-url)))

(use-package devdocs
  :if (package-installed-p 'devdocs)
  :bind
  (:map help-map
        ("u" . 'devdocs-lookup))
  ( :map devdocs-mode-map
    ("TAB" . shr-next-link)
    ("M-TAB" . shr-previous-link))
  :init
  (put 'devdocs-current-docs 'safe-local-variable 'listp)
  (cl-loop
   for (langs . docs)
   in '(((c-mode c-ts-mode) "c")
        ((c++-mode c++-ts-mode) "cpp")
        ((python-base-mode) "python")
        ((html-mode html-ts-mode css-base-mode js-base-mode)
         "html" "css" "javascript"))
   do (dolist (lang langs)
        (mode-local-bind (list (cons 'devdocs-current-docs docs))
                         '(mode-variable-flag t)
                         lang))))

(use-package xeft
  :if (package-installed-p 'xeft))

(use-package khoj
  :if (package-installed-p 'khoj))

(use-package dired-duplicates
  :if (package-installed-p 'dired-duplicates))

(use-package disk-usage
  :if (package-installed-p 'disk-usage)
  :config
  (when (executable-find "du")
    (setq disk-usage-du-command "du")
    (custom-reevaluate-setting 'disk-usage-directory-size-function)))

(use-package aria2
  :if (package-installed-p 'aria2)
  :config
  (let ((auth (car (auth-source-search :host "aria2.localhost"))))
    (setq aria2-rcp-secret (auth-info-password auth)
          aria2-rcp-listen-port (string-to-number (plist-get auth :port)))))

(use-package org-srs
  :if (package-installed-p 'org-srs)
  :hook (org-mode . org-srs-embed-overlay-mode)
  :custom
  (org-srs-review-cache-p t)
  (org-srs-review-cram-strategy
   '(sort (ahead (+ due reviewing) (495966 52223)) interval))
  (org-srs-item-confirm #'org-srs-item-confirm-command)
  :config
  (add-hook 'org-srs-review-continue-hook #'save-buffer)
  (add-hook 'org-srs-review-finish-hook
            (lambda ()
              (call-interactively #'org-srs-stats-history-due-items)))
  (when (require 'zr-org-srs-review nil t)
    (add-hook 'org-srs-review-start-hook #'zr-org-srs-review-mode))
  (if zr-sys-android-gui-p
      (org-srs-ui-mode +1)
    (when (featurep 'zr-org-srs-review)
      (add-hook 'org-ctrl-c-ctrl-c-hook
                (lambda ()
                  (when (org-srs-reviewing-p)
                    (zr-org-srs-review-menu)
                    t)))
      (add-hook 'org-srs-review-start-hook #'zr-org-srs-review-menu))
    (org-srs-ui-header-line-mode +1)))

(use-package zr-org-srs
  :if (locate-library "zr-org-srs")
  :custom
  (zr-org-srs-directory (expand-file-name "~/srs")))

(use-package ox-pandoc :defer 2
  :if (package-installed-p 'ox-pandoc)
  :after org
  :custom
  (org-pandoc-options-for-latex-pdf '((pdf-engine . "tectonic")))
  :config
  (let ((pandoc-data-dir (expand-file-name "pandoc/_tangle" zr-dotfiles-dir)))
    (add-to-list 'org-pandoc-options
                 (cons 'defaults
                       (expand-file-name "org.yaml" pandoc-data-dir))))
  (when zr-sys-winnt-p
    (setq org-pandoc-command "pandoc.exe")))

;; [[elisp:(custom-reevaluate-setting 'org-pandoc-options)]]

(use-package nov
  ;; https://emacs-china.org/t/emacs-epub/4713/12
  :if (package-installed-p 'nov)
  :mode ("\\.epub\\'" . nov-mode)
  :custom
  (nov-unzip-program archive-7z-program)
  (nov-variable-pitch nil)
  (nov-unzip-args '("x" filename))
  :bind
  ( :map nov-mode-map
    ("<left>" . nov-scroll-down)
    ("<right>" . nov-scroll-up)
    ("k" . kill-current-buffer)
    ("&" . zr-dired-open-externally))
  :config
  (defun zr-nov-toggle-header-line ()
    (interactive)
    (let ((v 'nov-header-line-format))
      (if (local-variable-p v)
          (kill-local-variable v)
        (setq-local nov-header-line-format nil))
      (nov-render-document)))
  (defun zr-nov-goto-toc ()
    "Go to the TOC index and render the TOC document."
    (interactive)
    (let ((id nov-documents-index)
          (cnt 1)
          (match 1))
      (nov-goto-toc)
      (while (and match (< cnt id))
        (setq match (text-property-search-forward 'shr-tab-stop nil nil t)
              cnt (1+ cnt)))
      (goto-char (prop-match-beginning match))))
  (bind-keys
   :map nov-mode-map
   ("T" . zr-nov-goto-toc)
   ("i" . zr-nov-toggle-header-line))
  (with-eval-after-load 'tab-line
    (push 'nov-mode tab-line-exclude-modes))
  ;; advice for 7z cli cannot split "-o" and `direcotry'
  (define-advice nov-unzip-epub (:around (orig-fun &rest args) extract-with-7z)
    (let ((nov-unzip-args
           (append nov-unzip-args
                   (list (format "-o%s" (car args))))))
      (apply orig-fun args))))

(use-package fdroid
  :if (package-installed-p 'fdroid)
  :vc (:url "https://github.com/migalmoreno/fdroid.el"))

(use-package ghostel
  :if (package-installed-p 'ghostel)
  :bind
  ( :map project-prefix-map
    ("m" . ghostel-project)
    ("M" . ghostel-project-list-buffers))
  :custom
  (ghostel-module-directory (expand-file-name "~/.config/emacs/ghostel/"))
  (ghostel-enable-osc52 t)
  :config
  (with-eval-after-load 'eshell
    (ghostel-eshell-visual-command-mode))
  (unless (display-graphic-p)
    (xterm-mouse-mode))
  (setq ghostel-github-release-url (zr-proxy-transform-url ghostel-github-release-url))
  (if (require 'zr-notify nil t)
      (setq ghostel-notification-functions '(zr-notify-send))
    (setq ghostel-notification-functions '(ghostel-tty-forward-notify)))
  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
  (add-to-list 'project-switch-commands '(ghostel-project-list-buffers "Ghostel buffers") t))

(use-package agent-shell
  :if (package-installed-p 'agent-shell)
  :config
  (let ((codex-host "www.88code.ai"))
    (setq agent-shell-openai-codex-environment
          (agent-shell-make-environment-variables
           "OPENAI_BASE_URL" (format "https://%s/openai/v1" codex-host))
          agent-shell-openai-authentication
          (agent-shell-openai-make-authentication
           :codex-api-key (lambda () (auth-source-pass-get "emacs_api" (format "websites/%s/linuxdo" codex-host)))))))

(use-package claude-code-ide
  :if (package-installed-p 'claude-code-ide)
  :vc (:url "https://github.com/manzaltu/claude-code-ide.el" :rev :newest)
  :custom
  (claude-code-ide-terminal-backend 'eat))

(use-package gptel
  :if (package-installed-p 'gptel)
  :init
  (define-multisession-variable zr-gptel-cpa-info nil
    "CPA infomation for gptel."
    :package "init")
  (defun zr-gptel-update-info ()
    (interactive)
    (let* ((host (concat "cpa." (auth-source-pick-first-password :host "mydomain" :user "main")))
           (key (auth-source-pick-first-password :host host :user "apikey"))
           (url-request-method "GET")
           (url-request-extra-headers
            `(("Content-Type" . "application/json")
              ("Authorization" . ,(concat "Bearer " key)))))
      ;; ref: https://github.com/karthink/gptel/issues/1330
      (url-retrieve
       (format "https://%s/v1/models" host)
       (lambda (status)
		 (let ((http-code (url-http-parse-response)))
           (cond
            ((plist-get status :error)
             (user-error "Model update Error: connection failed"))
            ((not (eq http-code 200))
             (user-error "Model update Error: %d %s"
                         http-code
                         (caddr (assoc http-code url-http-codes))))
            (t
             (with-current-buffer (current-buffer)
               (goto-char url-http-end-of-headers)
               (let* ((res (condition-case nil
                               (json-parse-buffer)
                             (error (warn "Model update Error: Could not parse JSON"))))
                      (data (gethash "data" res))
                      (main-model "el/default")
                      models)
                 (mapc
                  (lambda (m)
                    (when (string= "model" (gethash "object" m))
                      (let ((id (gethash "id" m)))
                        (push id models))))
                  data)
                 (add-to-list 'models main-model)
                 (setf (multisession-value zr-gptel-cpa-info)
                       `((host . ,host)
                         (main-model . ,main-model)
                         (models . ,models)))
                 (message "Model update successed."))))))))))
  ;; (run-with-idle-timer 3 nil #'zr-gptel-update-models)
  :custom
  (gptel-curl-extra-args '("--compressed"))
  (gptel-default-mode 'org-mode)
  (gptel-org-branching-context t)
  :config
  (let ((prompt "@user\n")
        (response "@assistant\n"))
    (setf (alist-get 'org-mode gptel-prompt-prefix-alist) prompt)
    (setf (alist-get 'org-mode gptel-response-prefix-alist) response)
    (add-hook 'gptel-mode-hook
              (lambda ()
                (gptel-highlight-mode 1)
                (when (eq major-mode 'org-mode)
                  (if gptel-mode
                      (setq
                       imenu-create-index-function
                       #'imenu-default-create-index-function
                       imenu-generic-expression
                       `(("p" ,(rx bol (literal prompt) (group (1+ any))) 1)
                         ("r" ,(rx bol (literal response) (group (1+ any))) 1)))
                    (setq imenu-create-index-function #'org-imenu-get-tree))))))
  (when-let* ((cpa (multisession-value zr-gptel-cpa-info))
              (host (concat "cpa." (auth-source-pick-first-password :host "mydomain" :user "main"))))
    (setq gptel-model (intern (alist-get 'main-model cpa))
          gptel-backend
          (gptel-make-openai-responses "cpa"
            :host host
            :key #'gptel-api-key
            :models (mapcar #'intern (alist-get 'models cpa))
            :header (lambda (info)
                      (append
                       (when-let* ((key (gptel--get-api-key)))
                         `(("Authorization" . ,(concat "Bearer " key))))
                       `(("session-id"
                          . ,(secure-hash
                              'md5
                              (if-let* ((buf (plist-get info :buffer))
                                        ((eq (buffer-local-value 'major-mode buf) 'org-mode))
                                        (topic (org-entry-get (plist-get info :position)
                                                              "GPTEL_TOPIC" t)))
                                  topic
                                (buffer-name buf)))))))
            :stream t))))

(use-package ledger-mode
  :if (package-installed-p 'ledger-mode)
  :bind
  ( :repeat-map ledger-mode-repeat-map
    ("<up>" . ledger-date-up)
    ("<down>" . ledger-date-down))
  :hook
  ((ledger-mode
    . (lambda ()
        (add-hook 'before-save-hook
                  (lambda ()
                    (ledger-post-align-postings (point-min) (point-max)))
                  nil t))))
  :mode ("\\.h?ledger\\'")
  :config
  (when (executable-find "hledger")
    (define-advice ledger-exec-ledger
        (:override (input-buffer &optional output-buffer &rest args)
                   compat-hledger)
      (let ((input (or input-buffer
                       (find-file-noselect (ledger-master-file))))
            (output (or output-buffer (generate-new-buffer " *hledger*")))
            (errfile (make-temp-file "hledger-errors-"))
            date)
        (unwind-protect
            (progn
              (pcase (car args)
                ("cleared"
                 (setq args (append '("balance" "-N" "-C") (cdr args))))
                ("xact"
                 (setq date (cadr args)
                       args (list "print" "--match"
                                  (mapconcat #'identity (cddr args) " ")))))
              (let ((status
                     (with-current-buffer input
                       (apply #'call-process-region
                              (point-min) (point-max) ledger-binary-path
                              nil (list output errfile) nil "-f" "-" args))))
                (unless (and (integerp status) (zerop status))
                  (display-buffer (ledger-exec-handle-error errfile))
                  (error "hledger execution failed: %s" status)))
              (when date
                (with-current-buffer output
                  (save-excursion
                    (goto-char (point-min))
                    (when (looking-at "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}")
                      (replace-match date t t)))))
              output)
          (delete-file errfile))))
    (setq ledger-binary-path "hledger"
          ledger-mode-should-check-version nil
          ledger-report-auto-width nil
          ledger-report-links-in-register nil
          ledger-report-native-highlighting-arguments '("--color=always"))))

(use-package beancount
  :if (package-installed-p 'beancount)
  :hook (beancount-mode . outline-minor-mode)
  :bind
  ( :map beancount-mode-map
    ("C-c C-f"
     . (lambda ()
         (interactive)
         (call-process "uv" nil 0 nil "--no-config" "tool" "run"
                       "fava" buffer-file-name)
         (browse-url "http://127.0.0.1:5000"))))
  ( :repeat-map beancount-mode-repeat-map
    ("<left>" . beancount-date-down-day)
    ("<right>" . beancount-date-up-day))
  :hook
  ((beancount-mode
    . (lambda ()
        (add-hook 'before-save-hook
                  (lambda ()
                    (beancount-align-numbers (point-min) (point-max)))
                  nil t))))
  :config
  (when zr-sys-linux-p
    (add-hook 'beancount-mode-hook #'flymake-bean-check-enable))
  (setq-mode-local beancount-mode
                   electric-indent-chars nil))

(use-package keyfreq
  :if (package-installed-p 'keyfreq)
  :hook
  (emacs-startup
   (emacs-startup . keyfreq-autosave-mode))
  :custom
  ;; ref: https://github.com/redguardtoo/emacs.d/blob/master/lisp/init-keyfreq.el
  (keyfreq-excluded-regexp
   '("^abort-"
     "^cua-"
     "^describe-"
     "^dired"
     "^gnus-"
     "^icomplete-"
     "^ido-"
     "^isearch-"
     "^keyboard-"
     "^keyfreq-"
     "^org-"
     "^save-"
     "scroll-\\(up\\|down\\)"
     "^viper-"
     "^y-or-n-"
     "backward-"
     "emms-"
     "forward-"
     "next"
     "prev"
     "self-insert"))
  :config
  (setq keyfreq-excluded-commands
        '(clipboard-kill-ring-save
          comint-magic-space
          comint-send-input
          electric-newline-and-maybe-indent
          electric-pair-delete-pair
          eval-buffer
          exit-minibuffer
          ffip
          goto-line
          hippie-expand
          ignore
          indent-new-comment-line
          ispell-minor-check
          js-mode
          kill-sentence
          left-char
          minibuffer-complete
          minibuffer-complete-and-exit
          minibuffer-keyboard-quit
          move-beginning-of-line
          move-end-of-line
          mwheel-scroll
          newline-and-indent
          other-window
          package-menu-execute
          pcomplete
          push-button
          pwd
          quit-window
          recenter-top-bottom
          right-char
          suspend-frame
          term-send-raw
          undefined ;; lambda function
          undo
          undo-redo
          yank)))

;; https://www.ifarchive.org/indexes/if-archive/games/zcode/
;; https://ifdb.org/
(use-package malyon)

(use-package el-search :defer 1
  :if (package-installed-p 'el-search)
  :bind
  ( :repeat-map zr-el-search-repeat-map
    ("s" . el-search-pattern)
    ("r" . el-search-pattern-backward))
  :config
  (el-search-install-bindings-under-prefix [(meta ?s) ?e]))

(use-package ewv
  :if (package-installed-p 'ewv)
  :vc (:url "https://github.com/heartnheart/ewv" :rev :newest))

(use-package atomic-chrome
  :if (package-installed-p 'atomic-chrome)
  :vc (:url "https://github.com/KarimAziev/atomic-chrome" :rev :newest)
  :hook
  (atomic-chrome-edit-done #'iconify-frame)
  :custom
  (atomic-chrome-buffer-open-style 'full)
  (atomic-chrome-max-filename-size 120)
  (atomic-chrome-url-major-mode-alist
   '(("\\`https://www\\.freecodecamp\\.org/learn/javascript" . js-ts-mode)))
  :config
  (add-hook 'atomic-chrome-edit-mode-hook
            (lambda () (when viper-mode (viper-mode))) 1))

(use-package kitty-graphics
  :if (and (package-installed-p 'kitty-graphics)
           (equal (getenv "TERM_PROGRAM") "WezTerm"))
  :vc (:url "https://github.com/cashmeredev/kitty-graphics.el" :rev :newest)
  :defer 2
  :config
  (add-to-list 'mode-line-collapse-minor-modes 'kitty-graphics-mode)
  (kitty-graphics-mode 1))

(use-package jq-mode
  :if (package-installed-p 'jq-mode)
  :hook
  ((yaml-ts-mode
    . (lambda ()
        (setq-local jq-interactive-command "yq"
                    jq-interactive-font-lock-mode #'yaml-ts-mode
                    jq-interactive-default-options "--yaml-roundtrip"))))
  :custom
  (jq-interactive-font-lock-mode #'json-ts-mode)
  :config
  (with-eval-after-load 'json-ts-mode
    (bind-keys
     :map json-ts-mode-map
     ("C-c C-j" . jq-interactively)))
  (with-eval-after-load 'yaml-ts-mode
    (bind-keys
     :map yaml-ts-mode-map
     ("C-c C-j" . jq-interactively))))

;;; init.el ends here
