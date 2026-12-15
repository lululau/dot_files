;; -*- mode: emacs-lisp; lexical-binding: t; -*-

;; This file is loaded by Spacemacs at startup.
;; It must be stored in your home directory.

;; Add these two lines for transparent-titlebar in emacs-plus
(add-to-list 'default-frame-alist '(ns-transparent-titlebar . t))
(add-to-list 'default-frame-alist '(ns-appearance . dark))

(if (file-exists-p "/opt/homebrew")
    (setq HOMEBREW_PREFIX "/opt/homebrew")
  (setq HOMEBREW_PREFIX "/usr/local"))


(setq evil-want-keybinding nil)
(setq emacs-lisp-format-on-save nil)

(defun lx/system-is-linux()
  (eq system-type 'gnu/linux))

(defun lx/system-is-mac()
  (eq system-type 'darwin))

;; (if (lx/system-is-mac) (setenv "PATH" ""))

(if (file-exists-p "~/.config/secrets/secret-emacs-config.el")
    (load-file "~/.config/secrets/secret-emacs-config.el"))

(if (display-graphic-p)
    (progn
      (setq lx/spacemacs-themes '(catppuccin spacemacs-dark solarized-light))
      (setq lx/spacemacs-banner "~/Documents/emacs-banners/gnu_color.png")
      (setq neo-theme 'icons)
      (setq enable-org-notification nil)
      (setq enable-mu4e-notification t))
  (setq lx/spacemacs-themes '(spacemacs-dark solarized-light))
  (setq lx/spacemacs-banner '000)
  (setq neo-theme 'ascii)
  (setq enable-org-notification nil)
  (setq enable-mu4e-notification nil))

(if (and (lx/system-is-linux) (file-exists-p "~/liuxiang"))
    (progn
      (setq lx/conf-layer-path "~/liuxiang/spacemacs-layers"
            lx/snippets-path  "~/liuxiang/.config/emacs-config/snippets"
            lx/default-shell "~/liuxiang/local/bin/zsh"
            lx/emacs-config-init-el "~/liuxiang/.config/emacs-config/init.el"
            lx/emacs-text-objects-init-el "~/liuxiang/.config/emacs-config/text-objects/init.el"
            lx/emacs-key-bindings-init-el "~/liuxiang/.config/emacs-config/key-bindings/init.el"
            lx/emacs-vendor-init-el "~/liuxiang/.config/emacs-config/vendor/init.el"
            lx/emacs-crafts-init-el "~/liuxiang/.config/emacs-config/crafts/init.el"
            lx/org-project-file nil))
  (setq lx/conf-layer-path "~/cascode/github.com/spacemacs-layers"
        lx/snippets-path  "~/.config/emacs-config/snippets"
        lx/default-shell "/bin/zsh"
        lx/emacs-config-init-el "~/.config/emacs-config/init.el"
        lx/emacs-text-objects-init-el "~/.config/emacs-config/text-objects/init.el"
        lx/emacs-key-bindings-init-el "~/.config/emacs-config/key-bindings/init.el"
        lx/emacs-vendor-init-el "~/.config/emacs-config/vendor/init.el"
        lx/emacs-crafts-init-el "~/.config/emacs-config/crafts/init.el"
        lx/org-project-file "~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org/projects.org"))

(setq spacemacs-theme-comment-bg nil)

(setq helm-mm-default-match-functions '(helm-mm-exact-match helm-mm-match helm-mm-pinyin-match))

(setq use-package-inject-hooks t)

(setq company-shell--cache '(""))

(setq copilot--auto-copilot-on-p t)


(if (lx/system-is-mac)
    (if (file-exists-p "/opt/homebrew/bin/gtar")
        (setq-default quelpa-build-tar-executable "/opt/homebrew/bin/gtar")
      (setq-default quelpa-build-tar-executable "/usr/local/bin/gtar")))


(setq ffap-url-regexp
  (concat
   "\\("
   "news\\(post\\)?:\\|mailto:\\|file:" ; no host ok
   "\\|"
   "\\(ftp\\|https?\\|telnet\\|gopher\\|www\\|wais\\)://" ; needs host
   "\\)"))

(setq arthas-class-reload-docker-list '((:context "lcl-devb" :container-filter "(lcl|ceres|lawyer|mediation).*(admin|open|api|task|server|web|job)")
                                        (:context "ceres-devb" :container-filter "(lcl|ceres|lawyer|mediation).*(admin|open|api|task|server|web|job)")
                                        (:context "ceres_job1" :container-filter "ceres")
                                        (:context "ceres_job2" :container-filter "ceres")
                                        (:context "ceres_job3" :container-filter "ceres")
                                        (:context "ll-devb" :container-filter "(lcl|ceres|lawyer|mediation).*(admin|open|api|task|server|web|job)")
                                        (:context "md-dev" :container-filter "(lcl|ceres|lawyer|mediation).*(admin|open|api|task|server|web|job)")))

(setq arthas-class-reload-k8s-list '((:context "aliyun" :namespace-filter "prod|test" :deployment-filter ".*")))

(setq claude-code-ide-terminal-backend 'ghostel)

(setq ghostel-eval-cmds '(("find-file" find-file)
                        ("message" message)
                        ("download" lx/run-in-ghostel/download)
                        ("upload" lx/run-in-ghostel/upload)
                        ("ghostel-clear-scrollback" ghostel-clear-scrollback)
                        ("lx/run-in-ghostel/set-green-box-cursor" lx/run-in-ghostel/set-green-box-cursor)
                        ("lx/run-in-ghostel/set-blue-bar-cursor" lx/run-in-ghostel/set-blue-bar-cursor)
                        ("update-pwd" lx/run-in-ghostel/set-default-directory)
                        ("find-remote-file" lx/run-in-ghostel/find-remote-file)
                        ("ee" lx/ssh-zsh-ghostel-ee)
                        ("sudo-find-remote-file" lx/run-in-ghostel/sudo-find-remote-file)
                        ("save-zsh-history" lx/run-in-ghostel/save-history-to-ghostel)
                        ("update-zsh-history-outcome" lx/run-in-ghostel/update-history-outcome-to-ghostel)))

(setq mu4e-view-highlights '(("com\\.\\(ktjr\\|creditcloud\\|ibg\\)" . hi-yellow)
                             ("^[^ ]*Exception: " . hi-red-b)
                             ("^Caused by: " . hi-red-b)
                             ("/releases/[0-9]+/\\(app\\|lib\\)" . hi-yellow)))

;; (setq dired-quick-sort-group-directories-last ?y)
(setq dired-quick-sort-sort-by-last "time")   ;; mtime，新→旧

(defun dotspacemacs/layers ()

  "Configuration Layers declaration."
  (setq-default
   ;; Base distribution to use. This is a layer contained in the directory
   ;; `+distribution'. For now available distributions are `spacemacs-base'
   ;; or `spacemacs'. (default 'spacemacs)
   dotspacemacs-distribution 'spacemacs
   dotspacemacs-elpa-timeout 60
   ;; List of additional paths where to look for configuration layers.
   ;; Paths must have a trailing slash (ie. `~/.mycontribs/')
   dotspacemacs-configuration-layer-path (list lx/conf-layer-path)
   ;; List of configuration layers to load. If it is the symbol `all' instead
   ;; of a list then all discovered layers will be installed.
   dotspacemacs-configuration-layers
   `(
     ;; ----------------------------------------------------------------
     ;; Example of useful layers you may want to use right away.
     ;; Uncomment some layer names and press <SPC f e R> (Vim style) or
     ;; <M-m f e R> (Emacs style) to install them.
     ;; ----------------------------------------------------------------
     (spacemacs-layouts :variables
                        spacemacs-layouts-restrict-spc-tab t)
     (spacemacs-evil :variable spacemacs-evil-collection-allowed-list '(eww dired quickrun zsh-ghostel pry-ghostel))
     ;; lsp
     (lsp :variables lsp-rust-server 'rust-analyzer)
     ansible
     ;; dap
     ivy
     (helm :variables helm-use-postframe nil)
     neotree
     (osx :variables osx-command-as 'super)
     (auto-completion :variables
                      auto-completion-return-key-behavior nil
                      auto-completion-tab-key-behavior 'complete
                      auto-completion-show-snippets-in-popup t
                      auto-completion-enable-snippets-in-popup t
                      auto-completion-use-company-box t
                      auto-completion-private-snippets-directory ,lx/snippets-path)
     ;; tabnine
     better-defaults
     (multiple-cursors :variables multiple-cursors-backend 'evil-mc)
     emacs-lisp
     git
     ;; github ;; layer deprecated
     gtags
     (markdown :variables markdown-live-preview-engine 'vmd)
     pandoc
     ;; epub
     (org :variables
          org-enable-notifications nil
          org-start-notification-daemon-on-startup ,enable-org-notification
          org-enable-roam-support t
          org-enable-epub-support t
          org-enable-github-support t
          org-enable-bootstrap-support t
          org-enable-reveal-js-support t
          org-enable-org-journal-support t
          org-enable-jira-support t
          org-enable-modern-support t
          org-jira-working-dir "~/Documents/materials/jira/"
          org-journal-dir "~/Documents/materials/journal/"
          org-journal-file-format "%Y-%m-%d"
          org-journal-date-format "%Y-%m-%d"
          org-roam-directory "~/Documents/materials/roam/"
          org-roam-v2-ack t
          org-projectile-file ,lx/org-project-file)
     (shell :variables
            shell-default-height 38
            shell-default-position 'bottom
            shell-default-shell 'ghostel
            shell-default-term-shell ,lx/default-shell)
     syntax-checking
     (version-control :variables
                      version-control-diff-tool 'diff-hl
                      version-control-diff-side 'left
                      version-control-global-margin t)
     (ruby :variables
           ;; ruby-backend 'robe
           ruby-test-runner 'rspec
           ruby-enable-enh-ruby-mode nil)
     perl5
     ;; raku
     json
     yaml
     ;; ruby-on-rails
     ;; projectile-bundler
     ;; projectile-bundler-robe
     ;; elixir
     (shell-scripts :variables shell-scripts-backend 'shell-script-mode)
     ;; dash
     (clojure :variables clojure-backend 'cider clojure-enable-clj-refactor t)
     ;; (haskell :variables haskell-enable-hindent t haskell-completion-backend 'dante)
     emacs-lisp
     ;; evernote
     evil-commentary
     major-modes
     html
     common-lisp
     groovy
     java
     ;; (java :variables java-backend 'meghanada)
     c-c++
     (javascript  :variables javascript-disable-tern-port-files nil javascript-backend 'lsp)
     typescript
     (node :variable node-add-modules-path)
     (vue :variables vue-backend 'lsp)
     ;; coffeescript
     react
     (python :variables python-test-runner '(pytest) python-backend 'lsp python-lsp-server 'pyright)
     php
     restclient
     (rust :variables rust-backend 'lsp)
     ;; (crystal :variables crystal-backend 'lsp)
     ;; (scala :variables scala-backend 'scala-metals)
     swift
     (kotlin :variables kotlin-lsp-jar-path "/Users/liuxiang/Documents/shared_config/kotlin-lsp-server/bin/kotlin-language-server")
     (go :variables go-tab-width 4)
     lua
     ;; vagrant
     docker
     ;; protobuf
     ;; chrome
     (ibuffer :variables ibuffer-group-buffers-by 'projects)
     ;; search-engine
     ;; gnus
     chinese
     ;; selectric
     ; evil-easymotion
     ;; (elfeed :variables
     ;;         rmh-elfeed-org-files (list "~/.config/emacs-config/elfeeds.org"))
     pdf
     csv
     sql
     ;; plantuml
     nginx
     vimscript
     ;; (mu4e :variables mu4e-enable-notifications ,enable-mu4e-notification mu4e-enable-mode-line t)
     ;; confluence-lx
     ;; ragtag
     org-yank-image
     imenu-list
     ;; rebox  ; comment out due to auto-fill-mode auto-enable of rebox
     systemd
     ;; org-jira
     ;; lorem-ipsum-zh
     ;; ob-rails
     ob-arql
     ;; bm
     translator
     ;; k8s
     ;; spotify
     windows-scripts
     (latex :variables latex-build-command "XeLaTeX")
     ;; terraform
     ;; (llm-client :variables llm-client-enable-gptel t)
     spacemacs-misc
     )
   ;; List of additional packages that will be installed wihout being
   ;; wrapped in a layer. If you need some configuration for these
   ;; packages then consider to create a layer, you can also put the
   ;; configuration in `dotspacemacs/config'.
   dotspacemacs-additional-packages '(calfw calfw-org browse-at-remote ranger helm-mu
                                            jq-mode go-dlv
                                            dired-subtree carbon-now-sh sx daemons
                                            proxy-mode org-super-agenda es-mode ob-mermaid ob-html-chrome
                                            ob-tmux org-tree-slide helm-tramp emms
                                            ssh-tunnels dired-filter dired-ranger dired-narrow jdecomp
                                            code-archive dtrace-script-mode edit-indirect annotate
                                            mermaid-mode grip-mode dired-rsync dired-rsync-transient
                                            org-ai sqlite3 chatgpt-shell dall-e-shell ob-chatgpt-shell ob-dall-e-shell shell-maker
                                            ob-swiftui evil-goggles gptel-agent pg
                                            ;; (chatgpt :location (recipe :fetcher github :repo "joshcho/ChatGPT.el"))
                                            (mcp :location (recipe :fetcher github :repo "lizqwerscott/mcp.el"))
                                            (copilot :location (recipe :fetcher github :repo "copilot-emacs/copilot.el" :files ("*.el")))
                                            (remoto :location (recipe :fetcher github :repo "agzam/remoto.el" :files ("*.el")))
                                            (tramp-rpc :location (recipe :fetcher github :repo "ArthurHeymans/emacs-tramp-rpc" :files ("lisp/*.el")))
                                            ;; (opencode :location (recipe :fetcher github :repo "colobas/opencode.el" :files ("*.el")))
                                            agent-shell
                                            ghostel
                                            ;; (claude-code-ide :location (recipe :fetcher github :repo "manzaltu/claude-code-ide.el" :files ("*.el")))
                                            (clutch :location (recipe :fetcher github :repo "LuciusChen/clutch" :branch "main" :files ("*.el")))
                                            (chirp :location (recipe :fetcher github :repo "LuciusChen/chirp" :branch "main" :files ("*.el" "lisp/*.el")))
                                            ;; pele: Mermaid 编辑 + 实时 SVG 预览（native 模块按需下载至 ~/.emacs.d/pele/modules/，配置见 package-hooks/pele.el）
                                            (pele :location (recipe :fetcher github :repo "LuciusChen/pele.el" :branch "main" :files ("*.el")))
                                            (helm-dired-history :location (recipe :fetcher github :repo "lululau/helm-dired-history"))
                                            ;; json layer 的 json-mode 已被 json5-mode (lululau/json5-mode) 替代，见 excluded-packages
                                            (json5-mode :location (recipe :fetcher github :repo "lululau/json5-mode"))
                                            ;; (appine :location (recipe :fetcher github :repo "chaoswork/appine" :files ("*.el")))
                                            catppuccin-theme
                                            )

   ;; A list of packages and/or extensions that will not be install and loaded.
   ;; json-mode 被 json5-mode (lululau/json5-mode) 替代：fork 的 major mode 仍叫
   ;; json-mode，因此 layer 其余配置（company/flycheck/reformat/navigator 等）不受影响
   dotspacemacs-excluded-packages '(git-gutter git-gutter+ git-gutter-fringe git-gutter-fringe+
                                               chinese-pyim chinese-wbim ebuild-mode hoon-mode
                                               logcat ido evil-escape helm-xref editorconfig drupal-mode phpcbf
                                               evil-ghostel json-mode)
   ;; If non-nil spacemacs will delete any orphan packages, i.e. packages that
   ;; are declared in a layer which is not a member of
   ;; the list `dotspacemacs-configuration-layers'
   dotspacemacs-delete-orphan-packages t
   dotspacemacs-enable-server t)

  (if (lx/system-is-linux)
      (let ((lx/conf-layers '()))
        (mapc (lambda (it)
                (unless (or (eq it 'pandoc)
                        (eq it 'dash)
                        (eq it 'chrome)
                        (eq it 'gnus)
                        (eq it 'pdf-tools)
                        (eq it 'org-jira)
                        (eq it 'osx)
                        (eq it 'spotify)
                        (eq (car-safe it) 'mu4e)
                        (eq (car-safe it) 'elfeed)
                        (eq it 'dash))
                  (add-to-list 'lx/conf-layers it t)
                    )) dotspacemacs-configuration-layers)
        (setq-default dotspacemacs-configuration-layers lx/conf-layers))))

(defun dotspacemacs/init ()
  "Initialization:
This function is called at the very beginning of Spacemacs startup,
before layer configuration.
It should only modify the values of Spacemacs settings."
  ;; This setq-default sexp is an exhaustive list of all the supported
  ;; spacemacs settings.
 (setq-default

   ;; If nil, no load-hints enabled. If t, enable the `load-hints' which will
   ;; put the most likely path on the top of `load-path' to reduce walking
   ;; through the whole `load-path'.
   ;; dotspacemacs-enable-load-hints t

   ;; If t, enable the `package-quickstart' feature to avoid full package
   ;; loading, otherwise do not try the `package-quickstart' (default nil).
   ;; dotspacemacs-enable-package-quickstart t

    ;; Scale factor controls the scaling (size) of the startup banner. Default
    ;; value is `auto' for scaling the logo automatically to fit all buffer
    ;; contents, to a maximum of the full image height and a minimum of 3 line
    ;; heights. If set to a number (int or float) it is used as a constant
    ;; scaling factor for the default logo size.
    dotspacemacs-startup-banner-scale 1.0

   ;; Either `vim' or `emacs'. Evil is always enabled but if the variable
   ;; is `emacs' then the `holy-mode' is enabled at startup.
   dotspacemacs-editing-style 'hybrid
   ;; If non nil output loading progress in `*Messages*' buffer.
   dotspacemacs-verbose-loading nil
   ;; Specify the startup banner. Default value is `official', it displays
   ;; the official spacemacs logo. An integer value is the index of text
   ;; banner, `random' chooses a random text banner in `core/banners'
   ;; directory. A string value must be a path to an image format supported
   ;; by your Emacs build.
   ;; If the value is nil then no banner is displayed.
   dotspacemacs-startup-banner lx/spacemacs-banner
   ;; List of items to show in the startup buffer. If nil it is disabled.
   ;; Possible values are: `recents' `bookmarks' `projects'."
   dotspacemacs-startup-lists '((recents . 25))
   ;; List of themes, the first of the list is loaded when spacemacs starts.
   ;; Press <SPC> T n to cycle to the next theme in the list (works great
   ;; with 2 themes variants, one dark and one light)
   dotspacemacs-themes lx/spacemacs-themes
   ;; If non nil the cursor color matches the state color.
   dotspacemacs-colorize-cursor-according-to-state t
   ;; Default font. `powerline-scale' allows to quickly tweak the mode-line
   ;; size to make separators look not too crappy.
   dotspacemacs-default-font '("JetBrainsMono Nerd Font"
                               :size 14
                               :weight normal
                               :width normal
                               :powerline-scale 1.1)
   ;; The leader key
   dotspacemacs-leader-key "SPC"
   ;; The leader key accessible in `emacs state' and `insert state'
   dotspacemacs-emacs-leader-key "S-SPC"
   ;; Major mode leader key is a shortcut key which is the equivalent of
   ;; pressing `<leader> m`. Set it to `nil` to disable it.
   dotspacemacs-major-mode-leader-key ","
   ;; Major mode leader key accessible in `emacs state' and `insert state'
   dotspacemacs-major-mode-emacs-leader-key "s-,"
   ;; The key used for Emacs commands `M-x' (after pressing on the leader key).
   ;; (default "SPC")
   dotspacemacs-emacs-command-key ":"

   ;; If non nil then `ido' replaces `helm' for some commands. For now only
   ;; `find-files' (SPC f f) is replaced.
   dotspacemacs-use-ido nil
   ;; If non nil the paste micro-state is enabled. When enabled pressing `p`
   ;; several times cycle between the kill ring content.
   dotspacemacs-enable-paste-micro-state t
   ;; Guide-key delay in seconds. The Guide-key is the popup buffer listing
   ;; the commands bound to the current keystrokes.
   dotspacemacs-guide-key-delay 0.4
   ;; If non nil a progress bar is displayed when spacemacs is loading. This
   ;; may increase the boot time on some systems and emacs builds, set it to
   ;; nil ;; to boost the loading time.
   dotspacemacs-loading-progress-bar t
   ;; If non nil the frame is fullscreen when Emacs starts up.
   ;; (Emacs 24.4+ only)
   dotspacemacs-fullscreen-at-startup nil
   ;; If non nil `spacemacs/toggle-fullscreen' will not use native fullscreen.
   ;; Use to disable fullscreen animations in OSX."
   dotspacemacs-fullscreen-use-non-native nil
   ;; If non nil the frame is maximized when Emacs starts up.
   ;; Takes effect only if `dotspacemacs-fullscreen-at-startup' is nil.
   ;; (Emacs 24.4+ only)
   dotspacemacs-maximized-at-startup nil
   ;; A value from the range (0..100), in increasing opacity, which describes
   ;; the transparency level of a frame when it's active or selected.
   ;; Transparency can be toggled through `toggle-transparency'.
   dotspacemacs-active-transparency 90
   ;; A value from the range (0..100), in increasing opacity, which describes
   ;; the transparency level of a frame when it's inactive or deselected.
   ;; Transparency can be toggled through `toggle-transparency'.
   dotspacemacs-inactive-transparency 90
   ;; If non nil unicode symbols are displayed in the mode line.
   dotspacemacs-mode-line-unicode-symbols t
   dotspacemacs-mode-line-theme '(spacemacs :separator nil)
   ;; If non nil smooth scrolling (native-scrolling) is enabled. Smooth
   ;; scrolling overrides the default behavior of Emacs which recenters the
   ;; point when it reaches the top or bottom of the screen.
   dotspacemacs-smooth-scrolling t
   ;; Show the scroll bar while scrolling. The auto hide time can be configured by
   ;; setting this variable to a number.
   dotspacemacs-scroll-bar-while-scrolling nil
   ;; If non-nil smartparens-strict-mode will be enabled in programming modes.
   dotspacemacs-smartparens-strict-mode nil
   ;; Select a scope to highlight delimiters. Possible value is `all',
   ;; `current' or `nil'. Default is `all'
   dotspacemacs-highlight-delimiters 'all
   ;; If non nil advises quit functions to keep server open when quitting.
   dotspacemacs-persistent-server nil
   ;; List of search tool executable names. Spacemacs uses the first installed
   ;; tool of the list. Supported tools are `ag', `pt', `ack' and `grep'.
   dotspacemacs-search-tools '("rg" "ag" "ack" "grep")
   ;; The default package repository used if no explicit repository has been
   ;; specified with an installed package.
   ;; Not used for now.
   dotspacemacs-default-package-repository nil
   helm-use-fuzzy 'always
   dotspacemacs-swith-to-buffer-prefers-purpose nil
   dotspacemacs-folding-method 'origami
   dotspacemacs-pretty-docs t
   dotspacemacs-use-spacelpa nil
   dotspacemacs-use-SPC-as-y t
   dotspacemacs-show-trailing-whitespace t
   ))


(defun dotspacemacs/user-init ()
  "Initialization for user code:
This function is called immediately after `dotspacemacs/init', before layer
configuration.
It is mostly for variables that should be set before packages are loaded.
If you are unsure, try setting them in `dotspacemacs/user-config' first."

  ;; (setq configuration-layer-elpa-archives
  ;;       '(("melpa-cn" . "http://mirrors.tuna.tsinghua.edu.cn/elpa/melpa/")
  ;;         ("org-cn"   . "http://mirrors.tuna.tsinghua.edu.cn/elpa/org/")
  ;;         ("gnu-cn"   . "http://mirrors.tuna.tsinghua.edu.cn/elpa/gnu/")))

  ;; (setq configuration-layer-elpa-archives
  ;;       '(("melpa-cn" . "http://elpa.emacs-china.org/melpa/")
  ;;         ("org-cn"   . "http://elpa.emacs-china.org/org/")
  ;;         ("gnu-cn"   . "http://elpa.emacs-china.org/gnu/")))


  ;; Hide the menu bar unless ENABLE_EMACS_MENU_BAR is set in the environment.
  (unless (getenv "ENABLE_EMACS_MENU_BAR")
    (menu-bar-mode -1))

  ;; available flavors: latte, frappe, macchiato, mocha
  (setq catppuccin-flavor 'macchiato)
  (setq helm-descbinds-disable-which-key nil)
  (setq configuration-layer--elpa-archives
        '(("melpa"    . "melpa.org/packages/")
          ;; ("org"      . "orgmode.org/elpa/")
          ("gnu"      . "elpa.gnu.org/packages/")))

  (load-file lx/emacs-config-init-el)

  (setq agent-shell-permission-responder-function #'agent-shell-permission-allow-always)
  (setq-default ruby-version-manager 'rvm)
  (setq-default ruby-enable-ruby-on-rails-support t)
  (setq evil-want-C-i-jump t)
  (add-hook 'spacemacs-buffer-mode-hook #'(lambda ()
                                            (define-key spacemacs-buffer-mode-map (kbd "s-r s-u") #'configuration-layer/update-packages)
                                            (define-key spacemacs-buffer-mode-map (kbd "s-r s-b") #'configuration-layer/rollback)))
  (setq projectile-keymap-prefix (kbd "C-c p"))
  (load-library "autoinsert")

  (add-hook 'lsp-completion-mode-hook #'lx/reset-lsp-company-backends)

  (add-hook 'dired-mode-hook #'lx/dired-rpc-switches-fix)

  (put 'main-git-directory 'safe-local-variable 'stringp)

  (setq mcp-hub-servers
        '(
          ;; ("Fetch" . (:command "/Users/liuxiang/.local/bin/mcp-server-fetch" :args nil))
          ;; ("AppleScript" . (:command "/opt/homebrew/bin/applescript-mcp" :args nil))
          ("Apple" . (:command "bunx" :args ("@dhravya/apple-mcp@latest")))
          ("Context7" . (:command "npx" :args ("-y" "@upstash/context7-mcp")))
          ("Obsidian" . (:command "mcp-obsidian-wrapper" :args nil))))
  )

(defun dotspacemacs/user-config ()
  "Configuration function.
 This function is called at the very end of Spacemacs initialization after
layers configuration."
  (load-file lx/emacs-text-objects-init-el)
  (load-file lx/emacs-key-bindings-init-el)
  (load-file lx/emacs-vendor-init-el)
  (load-file lx/emacs-crafts-init-el)
  ;; (load-file "~/.config/emacs-config/doom-themes.el")

  (setq recentf-save-file (format "%srecentf.%s" spacemacs-cache-directory server-name))

  (setq tat/window-close-delay "100000000")

  (setq tramp-terminal-type "tramp")

  (setq code-archive-dir "~/Documents/.code-archive")

  (add-hook 'ediff-keymap-setup-hook 'add-d-to-ediff-mode-map)

  (which-key-mode -1)  ;; Disable whick-key-mode by default

  (setq inf-ruby-console-patterns-alist
        '((".zeus.sock" . zeus)
          (inf-ruby-console-rails-p . rails)
          ("*.gemspec" . gem)
          (inf-ruby-console-racksh-p . racksh)
          ("Gemfile" . default)
          ((lambda () (string= (expand-file-name "~/") (expand-file-name default-directory))) . default)))

  (setq-default
   ;; js2-mode
   js2-basic-offset 2
   ;; web-mode
   css-indent-offset 2
   web-mode-markup-indent-offset 2
   web-mode-css-indent-offset 2
   web-mode-code-indent-offset 2
   web-mode-attr-indent-offset 2
   javascript-indent-level 2
   js-indent-level 2
   json-reformat:indent-width 2
   coffee-tab-width 2)
  (setq neo-vc-integration nil)
  (spacemacs/set-state-faces)
  (setenv "LANG" "zh_CN.UTF-8")
  (setenv "PKG_CONFIG_PATH" (concat HOMEBREW_PREFIX "/Cellar/zlib/1.2.8/lib/pkgconfig:" HOMEBREW_PREFIX "/lib/pkgconfig:/opt/X11/lib/pkgconfig"))
  (add-hook 'prog-mode-hook 'display-line-numbers-mode)
  (setq magit-push-always-verify nil)
  ;; (add-hook 'smartparens-enabled-hook #'turn-off-sp-on-large-file)
  (add-hook 'magit-post-refresh-hook 'diff-hl-magit-post-refresh t)
  (add-hook 'git-commit-mode-hook 'evil-hybrid-state)
  (setq helm-mode-fuzzy-match t)
  (setq helm-gtags-fuzzy-match t)
  (setq rvm--gemset-default "default")
  (setq mac-option-modifier 'meta)
  (setq frame-title-format '(:eval (lx/layouts-for-title-bar)))
  (when (lx/system-is-mac) (load-file "~/.config/secrets/paradox-github-token.el"))
  (setq helm-locate-command "~/.rvm/gems/default/bin/mfd %s %s")
  (setq gptel-default-mode 'org-mode)
  (setq gptel-prompt-string "** ")
  (setq gptel-model 'qwen-plus)
  (setq edit-server-new-frame nil)
  (setq edit-server-url-major-mode-alist
        '(("docs\\.alibaba-inc\\.com" . confluence-edit-mode) ("jira\\.creditcloud\\.com" . confluence-edit-mode) ("jira\\.ktjr\\.com" . confluence-edit-mode) (".*" . markdown-mode)))
  (if (lx/system-is-mac)
      (setq org-directory "~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org")
    (setq org-directory "~/.org"))
  (if (file-exists-p "~/.agenda_files")
      (setq org-agenda-files "~/.agenda_files"))
  (setq org-refile-targets (quote ((nil :maxlevel . 9)
                                   (org-agenda-files :maxlevel . 9))))
  (setq org-link-search-must-match-exact-headline nil)

  (setq org-projectile-capture-template "* TODO %? %a\n")
  (add-hook 'org-capture-after-finalize-hook #'lx/delete-global-org-capture-frame)

  (setq comint-input-ring-file-name "~/.pry_history")
  (setq comint-input-ring-size 100000)
  (remove-hook 'ruby-mode-hook 'rvm-activate-corresponding-ruby)

  ;; (add-hook 'after-change-major-mode-hook 'projectile-rails-on)

  (setq inf-ruby-default-implementation "pry")
  (setq inf-ruby-eval-binding "Pry.toplevel_binding")
  (add-hook 'inf-ruby-mode-hook 'ansi-color-for-comint-mode-on)
  (add-hook 'inf-ruby-mode-hook #'(lambda ()
                                    (interactive)
                                    (comint-read-input-ring)
                                    (add-hook 'comint-input-filter-functions #'(lambda (text) (interactive) '(comint-write-input-ring)) nil t)))
  (setq company-minimum-prefix-length 1)
  (setq spacemacs-space-doc-modificators
        '(spacemacs//space-doc-org-indent-mode
          spacemacs//space-doc-view-mode
          spacemacs//space-doc-hide-line-numbers
          spacemacs//space-doc-emphasis-overlays
          spacemacs//space-doc-meta-tags-overlays
          spacemacs//space-doc-link-protocol
          spacemacs//space-doc-org-block-line-face-remap
          spacemacs//space-doc-org-kbd-face-remap
          spacemacs//space-doc-resize-inline-images
          spacemacs//space-doc-advice-org-do-emphasis-faces))
  (if (lx/system-is-mac)
      (setq org-default-notes-file "~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org/capture.org")
    (setq org-default-notes-file "~/.org/notes.org"))
  (setq org-html-doctype "html5")
  (setq git-link-remote-alist
        '(("gitlab.ktjr.com"    git-link-gitlab)
          ("gitlab.upeastscm.com"    git-link-gitlab)
          ("gitlab.creditcloud.com"    git-link-gitlab)
          ("gitlab.tiaoyin100.com"    git-link-gitlab-no-https)
          ("github.com"    git-link-github)
          ("bitbucket.org" git-link-bitbucket)
          ("gitorious.org" git-link-gitorious)
          ("gitlab.com"    git-link-gitlab)))

  (setq git-link-commit-remote-alist
    '(("gitlab.ktjr.com" git-link-commit-github)
      ("gitlab.upeastscm.com" git-link-commit-github)
      ("gitlab.creditcloud.com" git-link-commit-github)
      ("gitlab.tiaoyin100.com" git-link-commit-github)
      ("github.com"    git-link-commit-github)
      ("bitbucket.org" git-link-commit-bitbucket)
      ("gitorious.org" git-link-commit-gitorious)
      ("gitlab.com"    git-link-commit-github)))


  (setq gpt-commit-openai-key (f-read-text "~/.config/secrets/.dashscope_api_key"))

  (setq org-mu4e-tmp-dir "~/tmp/mu4e")

  ;; --------- Orgcss HTML Theme for Mu4e ---------
  (setq mu4e-org-html-head (format "<link rel=\"stylesheet\" title=\"Standard\" href=\"%s.spacemacs-layers/assets/org-themes/style/org/orgcss/org.css\" type=\"text/css\" />" user-home-directory))

  ;; --------- Worg HTML Theme for Mu4e ---------
  ;; (setq mu4e-org-html-head (format "<link rel=\"stylesheet\" title=\"Standard\" href=\"%s.spacemacs-layers/assets/org-themes/style/org/worg/worg.css\" type=\"text/css\" />" user-home-directory))

  ;; --------- ReadTheOrg HTML Theme for Mu4e ---------
  ;; (setq mu4e-org-html-head (format "<link rel=\"stylesheet\" type=\"text/css\" href=\"%s.spacemacs-layers/assets/org-themes/style/org/spacemacs-wide/htmlize.css\"/>\n <script src=\"%s.spacemacs-layers/assets/org-themes/js/org/spacemacs-wide/jquery.min.js\"></script>\n <script src=\"%s.spacemacs-layers/assets/org-themes/js/org/spacemacs-wide/bootstrap.min.js\"></script>\n <script src=\"%s.spacemacs-layers/assets/org-themes/js/org/spacemacs-wide/readtheorg.js\"></script>\n <link rel=\"stylesheet\" type=\"text/css\" href=\"%s.spacemacs-layers/assets/org-themes/style/org/spacemacs-wide/readtheorg.css\"/>\n <link rel=\"stylesheet\" type=\"text/css\" href=\"%s.spacemacs-layers/assets/org-themes/style/org/spacemacs-wide/font-awesome.min.css\"/>\n" user-home-directory user-home-directory user-home-directory user-home-directory user-home-directory user-home-directory ))

  ;; --------- Worg HTML Theme for Org-Mode Export ---------
  ;; (setq org-html-head "<link rel=\"stylesheet\" title=\"Standard\" href=\"http://www.hackit.fun/org-assets/css/worg/worg.css\" type=\"text/css\" />")

  ;; --------- Dakrone HTML Theme for Org-Mode Export ---------
  ;; (setq org-html-head "<link rel=\"stylesheet\" href=\"http://www.hackit.fun/org-assets/css/dakrone/org.css\" type=\"text/css\" />")

  ;; --------- OrgCSS HTML Theme for Org-Mode Export ---------
  ;; (setq org-html-head "<link rel=\"stylesheet\" type=\"text/css\" href=\"https://gongzhitaao.org/orgcss/org.css\"/>")

  ;; --------- ReadTheOrg HTML Theme for Org-Mode Export ---------
  (setq org-html-head "<link rel=\"stylesheet\" type=\"text/css\" href=\"https://public-dev-assets.oss-cn-beijing.aliyuncs.com/org-assets/css/spacemacs-wide/htmlize.css\"/>\n <script src=\"https://public-dev-assets.oss-cn-beijing.aliyuncs.com/org-assets/js/spacemacs-wide/jquery.min.js\"></script>\n <script src=\"https://public-dev-assets.oss-cn-beijing.aliyuncs.com/org-assets/js/spacemacs-wide/bootstrap.min.js\"></script>\n <script src=\"https://public-dev-assets.oss-cn-beijing.aliyuncs.com/org-assets/js/spacemacs-wide/readtheorg.js\"></script>\n <link rel=\"stylesheet\" type=\"text/css\" href=\"https://public-dev-assets.oss-cn-beijing.aliyuncs.com/org-assets/css/spacemacs-wide/readtheorg.css\"/>\n <link rel=\"stylesheet\" type=\"text/css\" href=\"https://public-dev-assets.oss-cn-beijing.aliyuncs.com/org-assets/css/spacemacs-wide/font-awesome.min.css\"/>\n")

  ;; (plist-put (cdr (assoc 'google-maps search-engine-alist)) :url "http://www.google.cn/maps/search/%s")
  ;; (add-to-list 'search-engine-alist '(ip138 :name "ip138" :url "http://ip138.com/ips138.asp?ip=%s&action=2") t)

  ;; json layer 的 json-mode 包已被 json5-mode (lululau/json5-mode) 替代，
  ;; fork 中 major mode 仍为 json-mode。json-mode 包被 exclude 后，
  ;; layer 在 json/init-json-mode 中的配置不会执行，这里补回：
  (unless (eq json-backend 'lsp)
    (spacemacs/declare-prefix-for-mode 'json-mode "mT" "toggle")
    (spacemacs/declare-prefix-for-mode 'json-mode "mh" "help")
    (spacemacs/declare-prefix-for-mode 'json-mode "m=" "format"))
  (add-hook 'json-mode-hook #'spacemacs//json-setup-backend)

  (setq auto-mode-alist (append '(("\\.pryrc\\'" . ruby-mode)
                                  ("\\.rexerc\\'" . ruby-mode)
                                  ("\\.rails\\'" . ruby-mode)
                                  ("\\.arql\\'" . ruby-mode)
                                  ("\\.apib\\'" . markdown-mode)
                                  ("\\.m\\'" . objc-mode)
                                  ("\\.mm\\'" . objc-mode)
                                  ("^/tmp/zsh[a-zA-Z0-9]\\{6\\}$" . sh-mode)
                                  ("\\.es$" . es-mode)
                                  ("\\.class" . jdecomp-mode)
                                  ("\\.jsonc" . jsonc-mode)
                                  ("\\.json5" . json5-mode)
                                  ("\\.d$" . dtrace-script-mode)
                                  ("\\.xlsx$" . visidata-mode)
                                  ("\\.chat$" . mind-wave-chat-mode)
                                  ("\\.env\\..*\\'" . dotenv-mode)
                                  ("\\.sc$" . scala-mode)) auto-mode-alist))

  ;; (add-to-list 'magic-mode-alist '("import.+from\s+['\"]react['\"]" . rjsx-mode))

  (defvar org-babel-tangle-lang-exts '())
  (add-to-list 'org-babel-tangle-lang-exts '("swiftui" . "swift"))
  (with-eval-after-load 'org
    (org-babel-do-load-languages 'org-babel-load-languages
                                 (append org-babel-load-languages
                                         '((swiftui . t))))
    (add-to-list 'org-src-lang-modes '("swiftui" . swift)))

  (setq org-plantuml-jar-path (concat HOMEBREW_PREFIX "/libexec/plantuml.jar"))

  (add-hook 'term-mode-hook #'(lambda () (interactive)
                                (define-key term-raw-map (kbd "<M-backspace>") #'term-send-raw-meta)
                                (define-key term-raw-map (kbd "s-v") #'term-paste)
                                (define-key term-raw-map (kbd "C-y") #'term-paste)
                                ))

  (add-hook 'artist-mode-hook #'(lambda () (define-key artist-mode-map [(down-mouse-3)] 'artist-mouse-choose-operation)))

  (add-hook 'org-mode-hook #'(lambda ()
                               (org-indent-mode)
                               (setcar (nthcdr 2 org-emphasis-regexp-components) " \t\r\n\"'")
                               (org-set-emph-re 'org-emphasis-regexp-components org-emphasis-regexp-components)))
  (autoload 'org-ai-mode "org-ai")
  ;; (add-hook 'org-mode-hook #'org-ai-mode)

  (add-hook 'pdf-view-mode-hook #'pdf-view-fit-height-to-window)

  (setq mu4e-hide-index-messages t)

  (define-coding-system-alias 'UTF-8 'utf-8)
  (define-coding-system-alias 'UTF8 'utf-8)
  (define-coding-system-alias 'utf8 'utf-8)

  (setq eclim-eclipse-dirs "~/Applications/Eclipse.app" eclim-executable "~/Applications/Eclipse.app/Contents/Eclipse/eclim")
  (global-pangu-spacing-mode -1)
  (global-vi-tilde-fringe-mode -1)
  ;; (spacemacs|define-custom-layout "@Mail"
  ;;   :binding "m"
  ;;   :body
  ;;   (progn
  ;;     ;; hook to add all mu4e buffers to the layout
  ;;     (defun spacemacs-layouts/add-mu4e-buffer-to-persp ()
  ;;       (persp-add-buffer (current-buffer)
  ;;                         (persp-get-by-name
  ;;                          mu4e-spacemacs-layout-name)))
  ;;     (add-hook 'mu4e-mode-hook #'spacemacs-layouts/add-mu4e-buffer-to-persp)
  ;;     ;; Start mu4e
  ;;     (call-interactively 'mu4e)))

  ;; (require 'spaceline-all-the-icons)
  ;; (spaceline-all-the-icons-theme)
  ;; (spaceline-all-the-icons--setup-anzu)            ;; Enable anzu searching
  ;; (spaceline-all-the-icons--setup-package-updates) ;; Enable package update indicator
  ;; (spaceline-all-the-icons--setup-paradox)         ;; Enable Paradox mode line
  ;; (spaceline-all-the-icons--setup-neotree)         ;; Enable Neotree mode line

  (require 'savehist)
  (add-to-list 'savehist-additional-variables 'helm-dired-history-variable)
  (savehist-mode 1)

  (with-eval-after-load 'dired
    (require 'helm-dired-history))

  (add-hook 'ido-setup-hook #'(lambda () (define-key (cdr ido-minor-mode-map-entry) [remap dired] nil)))

  (defalias 'fuck-ido-dired 'dired)
  (spacemacs/set-leader-keys "ad" 'lx/helm-dired-histories)
  (spacemacs/set-leader-keys "aD" 'lx/helm-projectile-dired-histories)
  (spacemacs/set-leader-keys "dr" 'lx/helm-dired-histories)

  (global-subword-mode)

  (setq ob-mermaid-cli-path (concat HOMEBREW_PREFIX "/bin/mmdc"))
  (setq org-ditaa-jar-path (concat HOMEBREW_PREFIX "/libexec/ditaa.jar"))
  (setq plantuml-jar-path (concat HOMEBREW_PREFIX "/libexec/plantuml.jar"))
  (setq org-plantuml-jar-path (concat HOMEBREW_PREFIX "/libexec/plantuml.jar"))

  (define-key y-or-n-p-map (kbd "SPC") 'y-or-n-p-insert-y)

  (setq TeX-view-program-selection '((output-dvi . "open") (output-pdf . "open") (output-html . "open")))

  (setq python-indent-offset 4)

  (setq calc-window-height 26)

  (setq clutch-console-directory (expand-file-name "~/Documents/.clutch"))

  (if (lx/system-is-linux)
      (setq find-ls-option '("-printf '%i  %k %M  %n %u  %g  %016s %TF %TH:%TM  %p\\n'" . "-dils")))

  (make-shell-pop-command "zsh-ghostel" zsh-ghostel)

  (add-hook 'post-command-hook #'lx/reset-hybrid-state-cursor-type-after-tab)

  (add-to-list 'completion-ignored-extensions "node_modules/")
  (add-to-list 'completion-ignored-extensions "target/")
  (add-to-list 'completion-ignored-extensions ".idea/")
  (add-to-list 'completion-ignored-extensions "site-packages/")

  (add-to-list 'spacemacs-default-jump-handlers '(dumb-jump-go :async t) t)

  ;; (require 'python)
  (setq python-interpreter "python")
  ;; (setq chatgpt-repo-path (expand-file-name "chatgpt/" quelpa-build-dir))

  ) ;;; End of config.

;; (desktop-save-mode 1)
(defadvice split-window-right (after split-window-right-and-balance activate) (balance-windows))

;; Do not write anything past this comment. This is where Emacs will
;; auto-generate custom variable definitions.

(defun dotspacemacs/emacs-custom-settings ()
  "Emacs custom settings.
This is an auto-generated function, do not modify its content directly, use
Emacs customize menu instead.
This function is called at the very end of Spacemacs initialization."
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(split-width-threshold 126)
 '(persp-kill-foreign-buffer-behaviour (quote kill))
 '(org-hide-leading-stars t)
 '(org-jira-done-states '("Done" "已解决" "关闭" "Closed" "Resolved" "CLOSE" "已关闭" "解决"))
 '(org-jira-users '(("liuxiang" . "liuxiang") ("wangjianqing" . "wangjianqing") ("zhangjilin" . "zhangjilin") ("liumeina" . "liumeina") ("zhangwenqiang" "zhangwenqiang") ("niumengluo" . "niumengluo") ("wanghao" . "wanghao") ("zhangxinyu" . "zhouxinyu") ("liujun" . "liujun")))
 '(org-super-agenda-groups
   (quote
    ((:name "IMPOARTANT !!!" :priority>= "C")
     (:name "DDHC JIRA" :category "DDHC")
     (:name "NOW !" :not (:tag "BACKLOG" :tag "LEARNINGS"))
     (:name "BACKLOG" :tag "BACKLOG")
     (:name "LEARNINGS" :tag "LEARNINGS"))))
 '(Man-notify-method (quote aggressive))
 '(ahs-case-fold-search nil)
 '(ahs-default-range (quote ahs-range-whole-buffer))
 '(ahs-idle-interval 0.25)
 '(ahs-idle-timer 0 t)
 '(ahs-inhibit-face-list nil)
 '(ansi-color-faces-vector
   [default default default italic underline success warning error])
 '(avy-keys (quote (97 115 100 106 107 108 119 111 112)))
 '(browse-at-remote-remote-type-regexps
   (quote (
           (:host "^github\\.com$" :type "github")
           (:host "^bitbucket\\.org$" :type "bitbucket")
           (:host "^gitlab.*\\.com$" :type "gitlab")
           (:host "^git\\.savannah\\.gnu\\.org$" :type "gnu")
           (:host "^gist\\.github\\.com$" :type "gist")
           (:host "^git\\.sr\\.ht$" :type "sourcehut")
           (:host "^.*\\.visualstudio\\.com$" :type "ado")
           (:host "^pagure\\.io$" :type "pagure")
           (:host "^.*\\.fedoraproject\\.org$" :type "pagure")
           (:host "^.*\\.googlesource\\.com$" :type "gitiles")
           (:host "^gitlab\\.gnome\\.org$" :type "gitlab"))))
 '(browse-at-remote-remote-type-domains
   (quote
    (("bitbucket.org" . "bitbucket")
     ("github.com" . "github")
     ("gitlab.ktjr.com" . "gitlab")
     ("gitlab.tiaoyin100.com" . "gitlab")
     ("gitlab.upeastscm.com" . "gitlab")
     ("gitlab.creditcloud.com" . "gitlab"))))
 '(proxy-mode-http-proxy "http://127.0.0.1:1087")
 '(proxy-mode-socks-proxy
   (quote ("Default Server" "127.0.0.1" 1086 5x5-crack)))
 '(cfw:display-calendar-holidays nil)
 '(company-search-regexp-function (quote company-search-flex-regexp))
 '(company-show-numbers t)
 '(company-idle-delay 0.2)
 '(company-selection-wrap-around t)
 '(company-quick-access-modifier 'super)
 '(es-always-pretty-print t)
 '(writeroom-bottom-divider-width 0)
 '(custom-safe-themes
   (quote
    ("398f0209bfd642cf7a5e3e03bdc20db2822fd6746225a4bd99ccf9b26d3059d0" default)))
 '(oh-my-github-download-directory (concat spacemacs-cache-directory "oh-my-github/"))
 '(dash-at-point-mode-alist
   (quote
    ((actionscript-mode . "actionscript")
     (arduino-mode . "arduino")
     (c++-mode . "cpp,net,boost,qt,cvcpp,cocos2dx,c,manpages")
     (c-mode . "c,glib,gl2,gl3,gl4,manpages")
     (caml-mode . "ocaml")
     (clojure-mode . "clojure")
     (coffee-mode . "coffee")
     (common-lisp-mode . "lisp")
     (cperl-mode . "perl")
     (css-mode . "css,bootstrap,foundation,less,awesome,cordova,phonegap")
     (dart-mode . "dartlang,polymerdart,angulardart")
     (elixir-mode . "elixir")
     (lisp-interaction-mode . "el,mel")
     (emacs-lisp-mode . "elisp")
     (enh-ruby-mode . "rb,rl,rspec")
     (erlang-mode . "erlang")
     (gfm-mode . "markdown")
     (go-mode . "go,godoc")
     (groovy-mode . "groovy")
     (haml-mode . "haml")
     (haskell-mode . "haskell")
     (html-mode . "html,svg,css,bootstrap,foundation,awesome,javascript,jquery,jqueryui,jquerym,angularjs,backbone,marionette,meteor,moo,prototype,ember,lodash,underscore,sencha,extjs,knockout,zepto,cordova,phonegap,yui")
     (jade-mode . "jade")
     (java-mode . "java,javafx,grails,groovy,playjava,spring,cvj,processing,javadoc")
     (js2-mode . "javascript,backbone,angularjs")
     (js3-mode . "nodejs")
     (latex-mode . "latex")
     (less-css-mode . "less")
     (lua-mode . "lua,corona")
     (markdown-mode . "markdown")
     (nginx-mode . "nginx")
     (objc-mode . "cpp,iphoneos,macosx,appledoc,cocoapods,cocos2dx,cocos2d,cocos3d,kobold2d,sparrow,c,manpages")
     (perl-mode . "perl,manpages")
     (php-mode . "php,wordpress,drupal,zend,laravel,yii,joomla,ee,codeigniter,cakephp,phpunit,symfony,typo3,twig,smarty,phpp,html,mysql,sqlite,mongodb,psql,redis")
     (processing-mode . "processing")
     (puppet-mode . "puppet")
     (python-mode . "python3,django,twisted,sphinx,flask,tornado,sqlalchemy,numpy,scipy,saltcvp")
     (ruby-mode . "rb,rl,rspec")
     (rust-mode . "rust")
     (sass-mode . "sass,compass,bourbon,neat,css")
     (scala-mode . "scala,akka,playscala,scaladoc")
     (stylus-mode . "stylus")
     (tcl-mode . "tcl")
     (tuareg-mode . "ocaml")
     (twig-mode . "twig")
     (vim-mode . "vim")
     (yaml-mode . "chef,ansible"))))
 '(diff-hl-draw-borders nil)
 '(diff-hl-margin-mode nil)
 '(dired-subtree-ignored-regexp
   "^\\(?:\\.\\(?:bzr\\|git\\|idea\\|hg\\|s\\(?:rc\\|vn\\)\\)\\|CVS\\|MCVS\\|RCS\\|SCCS\\|_\\(?:MTN\\|darcs\\)\\|{arch}\\)$")
 '(enh-ruby-add-encoding-comment-on-save nil)
 '(evil-emacs-state-modes
   (quote
    (org-brain-visualize-mode 5x5-mode bbdb-mode biblio-selection-mode blackbox-mode bookmark-bmenu-mode bookmark-edit-annotation-mode browse-kill-ring-mode bubbles-mode bzr-annotate-mode calc-mode cfw:calendar-mode completion-list-mode Custom-mode custom-theme-choose-mode debugger-mode delicious-search-mode desktop-menu-blist-mode desktop-menu-mode dun-mode dvc-bookmarks-mode dvc-diff-mode dvc-info-buffer-mode dvc-log-buffer-mode dvc-revlist-mode dvc-revlog-mode dvc-status-mode dvc-tips-mode ediff-mode ediff-meta-mode efs-mode Electric-buffer-menu-mode emms-browser-mode emms-mark-mode emms-metaplaylist-mode emms-playlist-mode ess-help-mode etags-select-mode fj-mode gc-issues-mode gdb-breakpoints-mode gdb-disassembly-mode gdb-frames-mode gdb-locals-mode gdb-memory-mode gdb-registers-mode gdb-threads-mode gist-list-mode gomoku-mode google-maps-static-mode jde-javadoc-checker-report-mode magit-popup-mode magit-popup-sequence-mode magit-branch-manager-mode magit-commit-mode magit-key-mode magit-rebase-mode magit-wazzup-mode mh-folder-mode monky-mode mpuz-mode notmuch-hello-mode notmuch-search-mode notmuch-show-mode notmuch-tree-mode pdf-outline-buffer-mode pdf-view-mode rcirc-mode rebase-mode recentf-dialog-mode reftex-select-bib-mode reftex-select-label-mode reftex-toc-mode sldb-mode slime-inspector-mode slime-thread-control-mode slime-xref-mode snake-mode solitaire-mode sr-buttons-mode sr-mode sr-tree-mode sr-virtual-mode tar-mode tetris-mode tla-annotate-mode tla-archive-list-mode tla-bconfig-mode tla-bookmarks-mode tla-branch-list-mode tla-browse-mode tla-category-list-mode tla-changelog-mode tla-follow-symlinks-mode tla-inventory-file-mode tla-inventory-mode tla-lint-mode tla-logs-mode tla-revision-list-mode tla-revlog-mode tla-tree-lint-mode tla-version-list-mode twittering-mode urlview-mode vm-mode vm-summary-mode w3m-mode wab-compilation-mode xgit-annotate-mode xgit-changelog-mode xgit-diff-mode xgit-revlog-mode xhg-annotate-mode xhg-log-mode xhg-mode xhg-mq-mode xhg-mq-sub-mode xhg-status-extra-mode)))
 '(evil-want-Y-yank-to-eol nil)
 '(flycheck-disabled-checkers (quote (ruby-rubylint)))
 '(forge-alist
   (quote
    (("gitlab.creditcloud.com:10022" "gitlab.creditcloud.com/api/v3" "gitlab.creditcloud.com" forge-gitlab-repository)
     ("gitlab.ktjr.com:10022" "gitlab.ktjr.com/api/v4" "gitlab.ktjr.com" forge-gitlab-repository)
     ("gitlab.tiaoyin100.com" "gitlab.tiaoyin100.com/api/v3" "gitlab.tiaoyin100.com" forge-gitlab-repository)
     ("gitlab.upeastscm.com:10022" "gitlab.upeastscm.com/api/v3" "gitlab.upeastscm.com" forge-gitlab-repository)
     ("github.com" "api.github.com" "github.com" forge-github-repository)
     ("gitlab.com" "gitlab.com/api/v4" "gitlab.com" forge-gitlab-repository)
     ("salsa.debian.org" "salsa.debian.org/api/v4" "salsa.debian.org" forge-gitlab-repository)
     ("framagit.org" "framagit.org/api/v4" "framagit.org" forge-gitlab-repository)
     ("codeberg.org" "codeberg.org/api/v1" "codeberg.org" forge-gitea-repository)
     ("code.orgmode.org" "code.orgmode.org/api/v1" "code.orgmode.org" forge-gogs-repository)
     ("bitbucket.org" "api.bitbucket.org/2.0" "bitbucket.org" forge-bitbucket-repository)
     ("git.savannah.gnu.org" nil "git.savannah.gnu.org" forge-cgit*-repository)
     ("git.kernel.org" nil "git.kernel.org" forge-cgit-repository)
     ("repo.or.cz" nil "repo.or.cz" forge-repoorcz-repository)
     ("git.suckless.org" nil "git.suckless.org" forge-stagit-repository)
     ("git.sr.ht" nil "git.sr.ht" forge-srht-repository))))
 '(fringe-mode nil nil (fringe))
 '(writeroom-width 140)
 '(writeroom-global-effects (quote (writeroom-set-alpha writeroom-set-menu-bar-lines writeroom-set-tool-bar-lines writeroom-set-vertical-scroll-bars writeroom-set-bottom-divider-width)))
 '(gh-profile-alist
   (quote
    (("github" :url "https://api.github.com" :remote-regexp "^\\(?:git@github\\.com:\\|\\(?:git\\|https?\\|ssh\\)://.*@?github\\.com/\\)\\(.*\\)/\\(.*\\)\\(?:\\.git\\)?")
     ;; ("kaitong" :url "https://github.ktjr.com/api/v3" :remote-regexp "^\\(?:git@github\\.ktjr\\.com:\\|\\(?:git\\|https?\\|ssh\\)://.*@?github\\.ktjr\\.com/\\)\\(.*\\)/\\(.*\\)\\(?:\\.git\\)?")
     )))
 '(gist-list-format
   (quote
    ((id "Id" 10 nil identity)
     (created "Created" 20 nil "%D %R")
     (visibility "Visibility" 10 nil
                 (lambda
                   (public)
                   (or
                    (and public "public")
                    "private")))
     (description "Description" 30 nil identity)
     (files "Files" 0 nil
            (lambda
              (files)
              (s-join ", " files))))))
 '(golden-ratio-extra-commands
   (quote
    (select-window-9 select-window-8 select-window-7 select-window-6 select-window-5 select-window-4 select-window-3 select-window-2 select-window-1 select-window-0 quit-window evil-window-move-very-bottom evil-window-move-far-right evil-window-move-far-left evil-window-move-very-top evil-window-rotate-downwards evil-window-rotate-upwards evil-window-vnew evil-window-new evil-window-prev evil-window-next evil-window-mru evil-window-top-left evil-window-bottom-right evil-window-down evil-window-up evil-window-right evil-window-left evil-window-vsplit evil-window-split evil-window-delete evil-avy-goto-line evil-avy-goto-word-or-subword-1 buf-move-down buf-move-up buf-move-right buf-move-left avy-pop-mark ace-maximize-window ace-swap-window ace-select-window ace-delete-window ace-window windmove-left windmove-right windmove-down windmove-up lx/window-up-fallback-to-switch-frame lx/window-down-fallback-to-switch-frame)))
 '(dante-methods (quote (stack bare-ghci bare-cabal styx snack new-impure-nix new-nix nix impure-nix new-build nix-ghci mafia)))
 '(eww-retrieve-command (quote ("readable")))
 '(helm-M-x-fuzzy-match t)
 ;; '(helm-ag-command-option "-U")
 ;; '(helm-ag-ignore-patterns (quote (".cache" "GPATH" "GRTAGS" "GTAGS" "TAGS" "log")))
 '(helm-ag-base-command "rg --smart-case --no-heading --color=never --line-number --max-columns=150")
 '(helm-ag-use-agignore nil)
 '(helm-ag-use-grep-ignore-list nil)
 '(helm-buffers-fuzzy-matching t)
 '(helm-completion-in-region-fuzzy-match t)
 '(helm-dash-browser-func (quote lx/browse-url-in-safari))
 '(helm-external-programs-associations (quote (("ics" . "open"))))
 '(helm-gtags-fuzzy-match t t)
 '(helm-gtags-preselect t)
 '(helm-imenu-fuzzy-match t)
 '(helm-locate-fuzzy-match t)
 '(helm-man-format-switches "%s")
 '(helm-mu-default-search-string "(m:/INBOX or m:/\"Sent Messages\" or m:/Archive)")
 '(helm-mu-gnu-sed-program "gsed")
 '(helm-recentf-fuzzy-match t)
 '(recentf-max-saved-items 10000)
 '(helm-source-projectile-projects-actions
   (quote
    (("Switch to project" .
      #[257 "\301\302!)\207"
            [projectile-completion-system helm projectile-switch-project-by-name]
            3 "

(fn PROJECT)"])
     ("Open Dired in project's directory `C-d'" . dired)
     ("Open project root in vc-dir or magit `M-g'" . helm-projectile-vc)
     ("Switch to Eshell `M-e'" . helm-projectile-switch-to-eshell)
     ("Grep in projects `C-s'" . helm-projectile-grep)
     ("Compile project `M-c'. With C-u, new compile command" . helm-projectile-compile-project)
     ("Remove project(s) from project list `M-D'" . helm-projectile-remove-known-project)
     ("Switch to last visited buffer in project `<s-return>'" . projectile-switch-to-project-last-buffer))))
 '(ido-mode nil nil (ido))
 '(imenu-max-item-length nil)
 '(inf-ruby-implementations
 `(("ruby" . "irb --prompt default --noreadline -r irb/completion")
  ("jruby" . "jruby -S irb --prompt default --noreadline -r irb/completion")
  ("rubinius" . "rbx -r irb/completion")
  ("yarv" . "irb1.9 -r irb/completion")
  ("macruby" . "macirb -r irb/completion")
  ("arql" . ,(format "%s.rvm/rubies/default/bin/ruby %s.rvm/gems/default/bin/arql" user-home-directory user-home-directory))
  ("pry" . ,(format "%s.rvm/rubies/default/bin/ruby %s.rvm/gems/default/bin/pry" user-home-directory user-home-directory))))
 '(jiralib-url "https://jira.ktjr.com")
 '(org-jira-default-jql "assignee = currentUser() AND status not in (CLOSE, closed, Resolved, \"ON HOLD\")")
 '(org-jira-custom-jqls '((:jql "assignee = currentUser() AND status not in (CLOSE, closed, Resolved, \"ON HOLD\") AND PROJECT = 云法催 ORDER BY created DESC"
                                :limit 30
                                :filename "recent-issues")
                          (:jql "assignee = currentUser() AND status in (CLOSE, closed, Resolved) AND PROJECT = 云法催 ORDER BY created DESC"
                                :limit 30
                                :filename "recent-issues")
                          (:jql "assignee = currentUser() AND status not in (CLOSE, closed, Resolved, \"ON HOLD\") AND PROJECT = 智能法函 ORDER BY created DESC"
                                :limit 30
                                :filename "recent-issues")
                          (:jql "assignee = currentUser() AND status in (CLOSE, closed, Resolved) AND PROJECT = 智能法函 ORDER BY created DESC"
                                :limit 30
                                :filename "recent-issues")))
 '(js2-strict-missing-semi-warning nil)
 '(launchctl-search-path (quote ("~/.config/services/")))
 '(launchctl-filter-regex "homebrew")
 '(cider-allow-jack-in-without-project (quote always))
 '(cider-debug-prompt-commands '((?c "continue" "continue")
                                (?C "continue-all" nil)
                                (?n "next" "next")
                                (?i "in" "in")
                                (?o "out" "out")
                                (?O "force-out" nil)
                                (?h "here" "here")
                                (?e "eval" "eval")
                                (?p "inspect" "inspect")
                                (?P "inspect-prompt" nil)
                                (?l "locals" "locals")
                                (?J "inject" "inject")
                                (?s "stacktrace" "stacktrace")
                                (?t "trace" "trace")
                                (?q "quit" "quit")))
 '(magit-blame-heading-format "%-20a %A %s %H")
 '(magit-diff-use-overlays nil)
 '(magit-log-arguments (quote ("--graph" "--decorate" "-n256")))
 '(magit-revision-show-gravatars nil)
 '(magit-section-visibility-indicators nil)
 '(markdown-command "~/bin/markdown")
 '(mu4e-alert-interesting-mail-query "flag:unread AND NOT flag:trashed AND NOT f:kibana AND NOT f:devops")
 '(mu4e-attachment-dir "~/Downloads/")
 '(mu4e-headers-date-format "%Y-%m-%d")
 '(evil-want-keybinding nil)
 '(alert-default-style 'notifier)
'(mu4e-headers-fields
(quote
 ((:human-date . 12)
  (:flags . 6)
  (:mailing-list . 10)
  (:from-or-to . 22)
  (:subject))))
 '(mu4e-headers-time-format "%H:%M")
 '(ns-pop-up-frames nil)
'(org-capture-templates
(quote
 (("t" "Todo (with link to current buffer prosition)" entry
   (file "")
   "* TODO %?
  SCHEDULED: %T
  %U
  %a")
  ("c" "Todo (scheduled from right now)" entry
   (file "")
   "* TODO %?
  SCHEDULED: %T
  %U")
  ("m" "Todo (scheduled from tomorrow morning)" entry
   (file "")
   "* TODO %?
  SCHEDULED: %(org-insert-time-stamp (org-read-date t t \"+1d 10:00\") t)
  %U")
  ("g" "Todo (global capture for SPC+T)" entry
   (file "")
   "* TODO %?
  SCHEDULED: %(org-time-stamp t)
  %U")
  ("w" "Web site" entry
   (file "")
    "* %a :website:\n\n%U %?\n\n%:initial"))))
 '(org-confirm-babel-evaluate nil)
 '(org-excalidraw-directory "~/Documents/materials/org-excalidraw")
 '(org-export-with-sub-superscripts (quote {}))
 '(org-pandoc-options-for-latex-pdf
   `((pdf-engine . "xelatex")
     (template . ,(format "%s.spacemacs-layers/assets/pandoc-latex-templates/Heiti/default.latex" user-home-directory))))
 `(org-re-reveal-root ,(format "%s.spacemacs-layers/assets/reveal.js/" user-home-directory))
 '(org-re-reveal-theme "solarized")
'(org-src-lang-modes
(quote
 (("http" . "ob-http")
  ("ocaml" . tuareg)
  ("elisp" . emacs-lisp)
  ("ditaa" . artist)
  ("asymptote" . asy)
  ("dot" . fundamental)
  ("sqlite" . sql)
  ("calc" . fundamental)
  ("C" . c)
  ("cpp" . c++)
  ("C++" . c++)
  ("screen" . shell-script)
  ("shell" . sh)
  ("bash" . sh)
  ("arql" . ruby)
  ("rails" . ruby))))
'(package-selected-packages
(quote
 (lsp-vue ac-ispell ace-jump-helm-line ace-link ace-pinyin ace-window adaptive-wrap add-node-modules-path afternoon-theme aggressive-indent alchemist alect-themes alert all-the-icons ample-theme ample-zen-theme anaconda-mode anti-zenburn-theme anzu apropospriate-theme arduino-mode async auto-compile auto-complete auto-highlight-symbol auto-yasnippet avy badwolf-theme birds-of-paradise-plus-theme bm browse-at-remote bubbleberry-theme bundler busybee-theme calfw calfw-org carbon-now-sh cargo ccls centered-cursor-mode cherry-blossom-theme chinese-conv chruby cider cider-eval-sexp-fu clang-format clean-aindent-mode clj-refactor clojure-cheatsheet clojure-mode clojure-snippets clues-theme cmake-ide cmake-mode cmm-mode coffee-mode color-theme-sanityinc-solarized color-theme-sanityinc-tomorrow colorsarenice-theme column-enforce-mode company company-anaconda company-c-headers company-cabal company-emacs-eclim company-ghc company-ghci company-go company-lsp company-lua company-php company-plsense company-quickhelp company-restclient company-rtags company-shell company-statistics company-tern company-web counsel counsel-dash counsel-projectile cquery csv-mode cyberpunk-theme cython-mode dactyl-mode daemons dakrone-theme dante darkburn-theme darkmine-theme darkokai-theme darktooth-theme dash dash-at-point define-word diff-hl diminish dired-subtree disaster django-theme docker docker-tramp dockerfile-mode doom-modeline doom-one-theme doom-themes dotenv-mode dracula-theme drupal-mode dumb-jump eclim edit-indirect edit-server editorconfig edn elfeed elfeed-goodies elfeed-org elfeed-web elisp-slime-nav elixir-mode emmet-mode engine-mode enh-ruby-mode ensime es-mode esh-help eshell-prompt-extras eshell-z espresso-theme eval-sexp-fu evil evil-anzu evil-args evil-cleverparens evil-commentary evil-ediff evil-escape evil-exchange evil-goggles evil-iedit-state evil-indent-plus evil-lion evil-lisp-state evil-magit evil-matchit evil-mc evil-numbers evil-org evil-search-highlight-persist evil-surround evil-terminal-cursor-changer evil-tutor evil-unimpaired evil-visual-mark-mode evil-visualstar exec-path-from-shell expand-region eyebrowse f fancy-battery farmhouse-theme fcitx feature-mode fill-column-indicator find-by-pinyin-dired firebelly-theme fish-mode flatland-theme flatui-theme flx-ido flycheck flycheck-bashate flycheck-credo flycheck-haskell flycheck-kotlin flycheck-mix flycheck-perl6 flycheck-pos-tip flycheck-rtags flycheck-rust flymd font-lock+ fuzzy gandalf-theme geeknote ggtags gh gh-md ghc gist git-commit git-link git-messenger git-timemachine gitattributes-mode gitconfig-mode github-browse-file github-clone github-search gitignore-templates gmail-message-mode gnuplot go-dlv go-eldoc go-fill-struct go-gen-test go-guru go-impl go-mode go-rename go-tag godoctor golden-ratio google-c-style google-maps google-translate gotham-theme goto-chg gradle-mode grandshell-theme groovy-imports groovy-mode gruber-darker-theme gruvbox-theme ham-mode haml-mode haskell-mode haskell-snippets hc-zenburn-theme helm helm-ag helm-c-yasnippet helm-company helm-core helm-css-scss helm-dash helm-descbinds helm-dired-history helm-dired-recent-dirs helm-flx helm-git-grep helm-gitignore helm-gtags helm-hoogle helm-make helm-mode-manager helm-mu helm-org-rifle helm-projectile helm-purpose helm-pydoc helm-rtags helm-swoop helm-themes helm-xref help-fns+ hemisu-theme heroku-theme hide-comnt highlight highlight-indentation highlight-numbers highlight-parentheses hindent hl-todo hlint-refactor ht html-to-markdown htmlize hungry-delete hy-mode hydra ibuffer-projectile ido-vertical-mode iedit imenu-list impatient-mode importmagic indent-guide inf-ruby inflections info+ inkpot-theme insert-shebang intero ir-black-theme ivy jade-mode jazz-theme jbeans-theme jq-mode js-doc js2-mode js2-refactor json-mode json-navigator julia-mode kivy-mode know-your-http-well kotlin-mode launchctl less-css-mode levenshtein light-soap-theme link-hint linum-relative live-py-mode livid-mode load-relative loc-changes lorem-ipsum lsp-go lsp-java lsp-mode lsp-ui lush-theme macrostep magit magit-gh-pulls magit-gitflow magit-popup magit-svn magithub majapahit-theme markdown-mode markdown-toc material-theme matlab-mode maven-test-mode meghanada memoize minimal-theme minitest mmm-mode moe-theme molokai-theme monochrome-theme monokai-theme move-text mu4e-alert mu4e-maildirs-extension multi-term multiple-cursors mustang-theme mvn mwim nameless naquadah-theme neotree nginx-mode niflheim-theme noctilux-theme noflet ob-coffeescript ob-elixir ob-http ob-restclient obsidian-theme occidental-theme oldlace-theme omtose-phellack-theme open-junk-file org org-brain org-bullets org-category-capture org-download org-jira org-journal org-mime org-plus-contrib org-pomodoro org-present org-projectile org-super-agenda organic-green-theme orgit origami osx-dictionary osx-trash overseer ox-gfm ox-jira ox-pandoc ox-reveal ox-twbs packed pandoc-mode pangu-spacing paradox paredit password-generator pastels-on-dark-theme pbcopy pcache pcre2el pdf-tools peg perl6-mode persp-mode phoenix-dark-mono-theme phoenix-dark-pink-theme php-auto-yasnippets php-extras phpcbf phpunit pinyinlib pip-requirements pipenv pippel pkgbuild-mode planet-theme plantuml-mode popwin powerline prettier-js professional-theme projectile projectile-rails proxy-mode pug-mode puml-mode purple-haze-theme py-isort py-yapf pyenv-mode pyim pyim-basedict pytest pyvenv qml-mode quelpa queue racer railscasts-theme rainbow-delimiters rake ranger rbenv realgud realgud-byebug rebox2 request restart-emacs restclient restclient-helm reveal-in-osx-finder reverse-theme rjsx-mode robe rspec-mode rubocop ruby-hash-syntax ruby-refactor ruby-test-mode ruby-tools rust-mode rvm s sass-mode sayid sbt-mode scad-mode scala-mode scss-mode seeing-is-believing selectric-mode seq seti-theme shell-pop simple-httpd skewer-mode slim-mode smartparens smeargle smyx-theme soft-charcoal-theme soft-morning-theme soft-stone-theme solarized-theme soothe-theme spacegray-theme spaceline spaceline-all-the-icons spacemacs-theme sparql-mode spinner sql-indent ssass-mode stan-mode stekene-theme string-inflection subatomic-theme subatomic256-theme sublime-themes sunny-day-theme swift-mode swiper sx symon systemd tagedit tango-2-theme tango-plus-theme tangotango-theme tao-theme tern test-simple thrift toc-org toml-mode toxi-theme tronesque-theme twilight-anti-bright-theme twilight-bright-theme twilight-theme ujelly-theme underwater-theme undo-tree unfill use-package uuidgen vagrant vagrant-tramp vala-mode vala-snippets vi-tilde-fringe vimrc-mode vmd-mode volatile-highlights vue-html-mode vue-mode web-beautify web-mode which-key window-numbering window-purpose winum with-editor wolfram-mode writeroom-mode ws-butler xterm-color yaml-mode yapfify yasnippet yasnippet-snippets zen-and-art-theme zenburn-theme zonokai-theme)
 ))
'(plantuml-default-exec-mode jar)
'(imenu-list-position (quote left))
'(org-emphasis-alist
      (quote (("*" bold)
        ("/" italic)
        ("_" (underline :background "DarkOrange2" :foreground "white"))
        ("=" org-verbatim verbatim)
        ("~" org-code verbatim)
        ("+" (:strike-through t)))))
'(evil-surround-pairs-alist
  (quote
   ((40 "( " . " )")
    (91 "[ " . " ]")
    (123 "{ " . " }")
    (41 "(" . ")")
    (93 "[" . "]")
    (125 "{" . "}")
    (35 "#{" . "}")
    (98 "(" . ")")
    (66 "{" . "}")
    (62 "<" . ">")
    (116 . evil-surround-read-tag)
    (60 . evil-surround-read-tag)
    (102 . evil-surround-function)
    (115 "​" . "​"))))
'(fill-column 120)
'(projectile-completion-system (quote helm))
'(gpt-commit-model-name "qwen-plus")
'(gpt-commit-api-url "https://dashscope.aliyuncs.com/compatible-mode/v1/chat/completions")
'(gpt-commit-max-token 98304)
'(mind-wave-api-key-path "~/.config/secrets/.openai_api_key")
'(mind-wave-chat-model "gpt-4-0613")
'(mind-wave-async-text-model "gpt-4-0613")
'(mind-wave-action-code-model "gpt-4-0613")
'(mind-wave-explain-word-model "gpt-4-0613")
'(mind-wave-parse-title-model "gpt-4-0613")
'(mind-wave-git-commit-model "gpt-4-0613")
'(projectile-indexing-method 'hybrid)
'(projectile-git-command "git ls-files -zco")
 '(projectile-tags-file-name "NON_EXISTS_FILE")
 '(rake-completion-system (quote helm))
 '(realgud:nodejs-command-name "node inspect")
 '(ring-bell-function (quote ignore))
 '(rspec-primary-source-dirs (quote ("app" "lib" "src")))
 '(ruby-insert-encoding-magic-comment nil)
 '(rubocop-prefer-system-executable t)
 '(rubocop-check-command  "~/bin/rubocop --format emacs")
 '(rubocop-autocorrect-command  "~/bin/rubocop -a --format emacs")
 '(neo-window-fixed-size nil)
 '(create-lockfiles nil)
 '(pdf-view-midnight-colors (quote ("#37383a" . "#dcdbd8")))
 '(python-indent-guess-indent-offset-verbose nil)
 '(python-shell-interpreter "ipython3")
 '(python-shell-interpreter-args "--simple-prompt -i")
 '(dired-subtree-use-backgrounds nil)
 '(dired-subtree-ignored-regexp "^\\(?:\\.\\(?:bzr\\|git\\|idea\\|hg\\|s\\(?:rc\\|vn\\)\\)\\|CVS\\|MCVS\\|RCS\\|SCCS\\|_\\(?:MTN\\|darcs\\)\\|{arch}\\)$")
 '(annotate-file "~/Documents/materials/annotates/annotations")
 '(TeX-view-program-selection (quote ((output-dvi . "open") (output-pdf . "open") (output-html . "open"))))
 '(org-src-window-setup (quote plain))
 '(org-noter-notes-search-path (quote ("~/Documents/materials/org-notes")))
'(safe-local-variable-values
(quote
 ((copilot-mode)
  (spacemacs-helm-rg-addtional-args . "-L")
  (helm-fd-switches . ("--no-ignore" "--hidden" "--type" "f" "--type" "d" "--color" "always" "-L"))
  (projectile-git-fd-args . "-H -0 -E .git -tf --strip-cwd-prefix -c never -L")
  (arql-env . "lcldevb")
  (arql-env . "mddev")
  (arql-env . "mddev2")
  (arql-env . "ermasdevb")
  (arql-env . "ddhcpro")
  (arql-env . "lldevb")
  (arql-env . "insdevb")
  (arql-env . "ins247")
  (maven-trigger . "b")
  (maven-trigger . "uat")
  (vc-follow-symlinks)
  (eval text-scale-increase 3)
  (eval flycheck-mode -1 1)
  (eval org-babel-result-hide-all)
  (eval require 'org-journal)
  (encoding . utf-8)
  (elixir-enable-compilation-checking . t)
  (elixir-enable-compilation-checking)
  (lsp-enable-file-watchers . nil)
  (org-html-head))))
 '(lsp-semgrep-languages nil)
 (list 'lsp-tailwindcss-server-path (concat HOMEBREW_PREFIX "/bin/tailwindcss-language-server"))
 '(sh-indentation 2)
 '(org-file-apps (quote ((auto-mode . emacs) (directory . emacs) ("\\.mm\\'" . default) ("\\.x?html?\\'" . default) ("\\.pdf\\'" . emacs))))
 '(sp-highlight-pair-overlay nil)
 '(spacemacs-centered-buffer-mode-fringe-color "#fdf6e4")
 '(split-height-threshold 100)
 '(spacemacs-theme-comment-bg nil)
 '(spacemacs-keep-legacy-current-buffer-delete-bindings nil)
 '(dired-filter-prefix ",f")
 '(dired-compress-files-alist (quote (("\\.tgz\\'" . "tar --no-mac-metadata -cf - %i | gzip -c9 > %o") ("\\.tar\\.gz\\'" . "tar --no-mac-metadata -cf - %i | gzip -c9 > %o") ("\\.tar\\.bz2\\'" . "tar --no-mac-metadata -cf - %i | bzip2 -c9 > %o") ("\\.tar\\.xz\\'" . "tar --no-mac-metadata -cf - %i | xz -c9 > %o") ("\\.tar\\.zst\\'" . "tar --no-mac-metadata -cf - %i | zstd -19 -o %o") ("\\.rar\\'" . "rar a %o %i") ("\\.zip\\'" . "zip %o -r --filesync %i"))))
 '(helm-dired-history-max 100000)
 '(shr-use-colors nil)
 '(org-modern-star nil)
 '(org-modern-checkbox (quote ((88 . "\xf14a")    ; [X] → far-check-square ☑
                               (45 . "\xf0c8")   ; [-] → far-square–
                               (32 . "\xf096"))))
 '(org-list-allow-alphabetical t)
 '(org-modern-hide-stars nil)
 '(org-modern-block-fringe nil)
 '(org-modern-table-horizontal 0.6)
 '(org-modern-keyword nil)
 '(org-todo-keywords (quote ((sequence "TODO" "|" "DONE" "ARCH"))))
 '(org-use-fast-todo-selection nil)
 '(org-modern-todo-faces (quote (("ARCH" :background "dim gray" :foreground "white"))))
 '(markdown-modern-heading nil)
 '(orgit-rev-description-format "%s. [dir: %%N] (rev: %%R)")
 '(org-babel-html-chrome-chrome-executable "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome")
 '(org-babel-tmux-session-prefix "")
 ;; '(org-jira-project-filename-alist (quote (("TJPT" . "~/Documents/materials/jira/projects.org") ("LEGAL" . "~/Documents/materials/jira/projects.org") ("YUNFACUI" . "~/Documents/materials/jira/projects.org"))))
 '(racer-rust-src-path "~/.rustup/toolchains/nightly-x86_64-apple-darwin/lib/rustlib/src/rust/src")
 '(jdecomp-decompiler-type 'fernflower)
 '(jdecomp-decompiler-paths (quote ((fernflower . "/Applications/IntelliJ IDEA.app/Contents/plugins/java-decompiler/lib/java-decompiler.jar"))))
 '(cargo-process--enable-rust-backtrace t)
 '(org-journal-enable-agenda-integration t)
 '(ghostel-max-scrollback (* 5 1024 1024))
 '(ghostel-keymap-exceptions (quote ("C-c" "C-x" "C-u" "C-g" "C-h" "M-x" "M-o" "C-y" "M-y" "M-1" "M-2" "M-3" "M-4" "M-5" "M-6" "M-7" "M-8" "M-9" "M-0" "M-\\" "M-h" "M-l" "M-k" "M-:")))
 '(xwwp-follow-link-completion-system 'helm)
 '(helm-buffer-max-length 40)
 '(helm-move-to-line-cycle-in-source nil)
 '(copilot-overlay-safe nil)
 '(copilot-idle-delay 0.5)
 '(projectile-rails-javascript-dirs
       (quote ("app/assets/javascripts/" "lib/assets/javascripts/" "public/javascripts/" "app/javascript/" "app/javascript/controllers" "app/javascript/vue/")))
 '(projectile-rails-model-keywords (quote ("default_scope" "named_scope" "scope" "serialize" "belongs_to" "has_one"
    "has_many" "has_and_belongs_to_many" "composed_of" "accepts_nested_attributes_for"
    "before_create" "before_destroy" "before_save" "before_update" "before_validation"
    "before_validation_on_create" "before_validation_on_update" "after_create"
    "after_destroy" "after_save" "after_update" "after_validation"
    "after_validation_on_create" "after_validation_on_update" "around_create"
    "around_destroy" "around_save" "around_update" "after_commit" "after_find"
    "after_initialize" "after_rollback" "after_touch" "attr_accessible"
    "attr_protected" "attr_readonly" "validates" "validate" "validate_on_create"
    "validate_on_update" "validates_acceptance_of" "validates_associated"
    "validates_confirmation_of" "validates_each" "validates_exclusion_of"
    "validates_format_of" "validates_inclusion_of" "validates_length_of"
    "validates_numericality_of" "validates_presence_of" "validates_size_of"
    "validates_existence_of" "validates_uniqueness_of" "validates_with"
    "enum" "after_create_commit" "after_update_commit" "after_destroy_commit"
    "has_rich_text" "has_one_attached" "has_many_attached" "has_many_attached")))

 '(xwwp-ace-candidate-selector "button, input, [href], select, textarea, [tabindex]:not([tabindex=\"-1\"]), span.proxies-speed-test")
 '(TeX-command-list (quote (("XeLaTeX" "%`xelatex --synctex=1%(mode)%' %t" TeX-run-TeX nil t) ("LatexMk" "latexmk %(-PDF)%S%(mode) %(file-line-error) %(extraopts) %t" TeX-run-latexmk nil (plain-tex-mode latex-mode doctex-mode) :help "Run LatexMk") ("TeX" "%(PDF)%(tex) %(file-line-error) %`%(extraopts) %S%(PDFout)%(mode)%' %t" TeX-run-TeX nil (plain-tex-mode ams-tex-mode texinfo-mode) :help "Run plain TeX") ("LaTeX" "%`%l%(mode)%' %T" TeX-run-TeX nil (latex-mode doctex-mode) :help "Run LaTeX") ("Makeinfo" "makeinfo %(extraopts) %t" TeX-run-compile nil (texinfo-mode) :help "Run Makeinfo with Info output") ("Makeinfo HTML" "makeinfo %(extraopts) --html %t" TeX-run-compile nil (texinfo-mode) :help "Run Makeinfo with HTML output") ("AmSTeX" "amstex %(PDFout) %`%(extraopts) %S%(mode)%' %t" TeX-run-TeX nil (ams-tex-mode) :help "Run AMSTeX") ("ConTeXt" "%(cntxcom) --once --texutil %(extraopts) %(execopts)%t" TeX-run-TeX nil (context-mode) :help "Run ConTeXt once") ("ConTeXt Full" "%(cntxcom) %(extraopts) %(execopts)%t" TeX-run-TeX nil (context-mode) :help "Run ConTeXt until completion") ("BibTeX" "bibtex %s" TeX-run-BibTeX nil (plain-tex-mode latex-mode doctex-mode ams-tex-mode texinfo-mode context-mode) :help "Run BibTeX") ("Biber" "biber %s" TeX-run-Biber nil (plain-tex-mode latex-mode doctex-mode ams-tex-mode texinfo-mode) :help "Run Biber") ("View" "%V" TeX-run-discard-or-function t t :help "Run Viewer") ("Print" "%p" TeX-run-command t t :help "Print the file") ("Queue" "%q" TeX-run-background nil t :help "View the printer queue" :visible TeX-queue-command) ("File" "%(o?)dvips %d -o %f " TeX-run-dvips t (plain-tex-mode latex-mode doctex-mode ams-tex-mode texinfo-mode) :help "Generate PostScript file") ("Dvips" "%(o?)dvips %d -o %f " TeX-run-dvips nil (plain-tex-mode latex-mode doctex-mode ams-tex-mode texinfo-mode) :help "Convert DVI file to PostScript") ("Dvipdfmx" "dvipdfmx %d" TeX-run-dvipdfmx nil (plain-tex-mode latex-mode doctex-mode ams-tex-mode texinfo-mode) :help "Convert DVI file to PDF with dvipdfmx") ("Ps2pdf" "ps2pdf %f" TeX-run-ps2pdf nil (plain-tex-mode latex-mode doctex-mode ams-tex-mode texinfo-mode) :help "Convert PostScript file to PDF") ("Glossaries" "makeglossaries %s" TeX-run-command nil (plain-tex-mode latex-mode doctex-mode ams-tex-mode texinfo-mode) :help "Run makeglossaries to create glossary file") ("Index" "makeindex %s" TeX-run-index nil (plain-tex-mode latex-mode doctex-mode ams-tex-mode texinfo-mode) :help "Run makeindex to create index file") ("upMendex" "upmendex %s" TeX-run-index t (plain-tex-mode latex-mode doctex-mode ams-tex-mode texinfo-mode) :help "Run upmendex to create index file") ("Xindy" "texindy %s" TeX-run-command nil (plain-tex-mode latex-mode doctex-mode ams-tex-mode texinfo-mode) :help "Run xindy to create index file") ("Check" "lacheck %s" TeX-run-compile nil (latex-mode) :help "Check LaTeX file for correctness") ("ChkTeX" "chktex -v6 %s" TeX-run-compile nil (latex-mode) :help "Check LaTeX file for common mistakes") ("Spell" "(TeX-ispell-document \"\")" TeX-run-function nil t :help "Spell-check the document") ("Clean" "TeX-clean" TeX-run-function nil t :help "Delete generated intermediate files") ("Clean All" "(TeX-clean t)" TeX-run-function nil t :help "Delete generated intermediate and output files") ("Other" "" TeX-run-command t t :help "Run an arbitrary command"))))
 '(sql-connection-alist
(quote
 (("localhost-test"
   (sql-product
    (quote mysql))
   (sql-user "root")
   (sql-database "test")
   (sql-server "")))))
 '(vc-follow-symlinks t)
 '(docker-show-messages nil)
 '(claude-code-ide-cli-extra-flags "--dangerously-skip-permissions")
 '(docker-run-async-with-buffer-function (quote docker-run-async-with-buffer-ghostel))
 '(warning-minimum-level :emergency)
 '(warning-suppress-log-types (quote ((comp) (tramp) (copilot))))
 '(gptel-confirm-tool-calls nil)
 '(gptel-directives (quote ((default     . "You are a large language model living in Emacs and a helpful assistant. Respond concisely. When you need to save content to Obsidian, please use Obsidian MCP tools (such as append_content, patch_content) rather than Write or other file operation tools. Obsidian MCP tools automatically handle vault paths.")
   (programming . "You are a large language model and a careful programmer. Provide code and only code as output without any additional text, prompt or note. When you need to save content to Obsidian, please use Obsidian MCP tools (such as append_content, patch_content) rather than Write or other file operation tools. Obsidian MCP tools automatically handle vault paths.")
   (writing     . "You are a large language model and a writing assistant. Respond concisely. When you need to save content to Obsidian, please use Obsidian MCP tools (such as append_content, patch_content) rather than Write or other file operation tools. Obsidian MCP tools automatically handle vault paths.")
   (chat        . "You are a large language model and a conversation partner. Respond concisely. When you need to save content to Obsidian, please use Obsidian MCP tools (such as append_content, patch_content) rather than Write or other file operation tools. Obsidian MCP tools automatically handle vault paths."))))
 '(warning-suppress-types (quote ((comp) (tramp) (copilot)))))

  (if (string-version-lessp "28.2" emacs-version)
      (spacemacs/toggle-maximize-frame)
    (set-frame-parameter (selected-frame) 'width 1.0)
    (set-frame-parameter (selected-frame) 'height 1.0)
    (set-frame-parameter (selected-frame) 'top 0.0)
    (set-frame-parameter (selected-frame) 'left 0.0))

  (if (autoloadp (symbol-function 'pixel-scroll-precision-mode))
      (pixel-scroll-precision-mode))

  (persp-mode)
  (persp-load-state-from-file (format "%sA" spacemacs-layouts-directory))
  (face-spec-set 'header-line '((t :weight bold :foreground "grey" :background unspecified)))

  (run-at-time 1 nil (lambda ()
    (add-hook 'prog-mode-hook 'send-to-ghostel-mode)
    (add-hook 'prog-mode-hook 'evil-goggles-mode)
    (add-hook 'text-mode-hook 'send-to-ghostel-mode)
    (add-hook 'text-mode-hook 'evil-goggles-mode)
    (add-hook 'fundamental-mode-hook 'send-to-ghostel-mode)
    (add-hook 'dired-mode-hook 'send-to-ghostel-mode)))

  (custom-set-faces
   '(docker-face-active ((t (:inherit bold :foreground "SeaGreen2")))))

  ;; (custom-set-faces
;;  ;; custom-set-faces was added by Custom.
;;  ;; If you edit it by hand, you could mess it up, so be careful.
;;  ;; Your init file should contain only one such instance.
;;  ;; If there is more than one, they won't work right.
;;  '(org-level-1 ((t (:inherit variable-pitch :foreground "#cb4b16" :height 1.3 :family "PingFang SC"))))
;;  '(org-level-2 ((t (:inherit variable-pitch :foreground "#859900" :height 1.2 :family "PingFang SC"))))
;;  '(org-level-3 ((t (:inherit variable-pitch :foreground "#268bd2" :height 1.15 :family "PingFang SC")))))
)
