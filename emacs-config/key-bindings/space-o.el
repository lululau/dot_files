;; -*- lexical-binding: t; -*-

(spacemacs/declare-prefix "o" "user key bindings")
(spacemacs/declare-prefix "oo" "open org files")
(spacemacs/declare-prefix "oi" "open info nodes")
(spacemacs/declare-prefix "oe" "open demo files")
(spacemacs/declare-prefix "op" "open project files")
(spacemacs/declare-prefix "oc" "open config files")
(spacemacs/declare-prefix "ol" "load libraries")
(spacemacs/declare-prefix "od" "open most used directories")
(spacemacs/declare-prefix "ob" "Set ibuffer group")

;; Common used directories
(setq lx/dirs `(("odA" applications-dir ("/Applications/" "/server"))
                ("oda" global-claude-dir ("~/global-claude/"))
                ("odb" blog-dir ("~/blog/"))
                ("odB" bin-dir ("~/bin/"))
                ("odC" cafe-dir ("~/Cafe/"))
                ("odc" config-dir ("~/.config/"))
                ("od C-c" cascode-dir ("~/cascode/"))
                ("odd" downloads-dir ("~/Downloads/"))
                ("odD" documents-dir ("~/Documents/" "/data"))
                ("odf" fzf-dir ("~/.fzf/"))
                ("odg" github-dir ("~/cascode/github.com/"))
                ("odH" home-dir ("/home"))
                ("odh" user-dir ("~/"))
                ("odi" icloud-dir ("~/Library/Mobile Documents/com~apple~CloudDocs/"))
                ("odk" sd-dir ("~/sd/"))
                ("odK" kt-dir ("~/kt/"))
                ("odl" lab-dir ("~/lab/" "/var/run/log"))
                ("odp" las-dir ("~/Library/Application Support/"))
                ("odP" lp-dir ("~/Library/Preferences/"))
                ("odL" lp2-dir ("~/Library/Preferences/"))
                ("odM" meetingrecords-dir ("~/MeetingRecords/"))
                ("odm" materials-dir ("~/Documents/materials/"))
                ("ods" scratch-dir ("~/Documents/materials/scratches/"))
                ("odS" snips-dir ("~/snips/"))
                ("od C-s" snippets-dir ("~/Documents/materials/snippets"))
                ("ode" emacs-dir (,user-emacs-directory))
                ("odz" spacezsh-dir ("~/.spacezsh/"))
                ("odZ" ohmyzsh-dir ("~/.oh-my-zsh/"))
                ("od/" root-dir ("/"))
                ("odo" org-dir ("~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org"))
                ("odO" obsidian-dir ("/Users/liuxiang/Obsidian/Documents/Main"))
                ("odj" org-journal-dir ("~/Documents/materials/journal"))
                ("odJ" org-jira-dir ("~/Documents/materials/jira"))
                ("odn" notes-dir ("~/notebase"))
                ("odN" evernotes-dir ("~/Documents/evernotes"))
                ("odw" webclips-dir ("~/Documents/materials/webclips"))
                ("odv" volumes-dir ("/Volumes"))
                ("odr" reveng-dir ("~/lab/reveng"))
                ("odT" tmux-dir ("~/.tmux"))
                ("odt" tmp-dir ("~/tmp/" "~/liuxiang/tmp" "~/lx/tmp/"))))

;; Demo files
(setq lx/demo-files
      '(("oea" artist-demo ("~/Documents/materials/demo/demo.art"))
        ("oeA" scala-demo ("~/cascode/github.com/prog-scala/src/main/scala/lx/demo.scala"))
        ("oeb" bigtxt-demo ("~/Documents/materials/demo/big.txt"))
        ("oeB" spring-boot-init-list ("~/Documents/materials/demo/spring-boot-init-list.org"))
        ("oeh" http-demo ("~/Documents/materials/demo/demo-http.org"))
        ("oel" elisp-demo ("~/Documents/materials/demo/demo.el"))
        ("oer" ruby-demo ("~/Documents/materials/demo/demo.rb"))
        ("oeP" python-demo ("~/Documents/materials/demo/demo.py"))
        ("oeJ" java-demo ("~/cascode/java/maven/simple/src/main/java/org/sonatype/mavenbook/App.java"))
        ("oej" js-demo ("~/Documents/materials/demo/demo.js"))
        ("oes" shell-demo ("~/Documents/materials/demo/demo.sh"))
        ("oeS" swift-demo ("~/Documents/materials/demo/demo.swift"))
        ("oep" perl-demo ("~/Documents/materials/demo/demo.pl"))
        ("oeo" org-demo ("~/Documents/materials/demo/demo.org"))
        ("oem" markdown-demo ("~/Documents/materials/demo/demo.md"))
        ("oeC" coffee-demo ("~/Documents/materials/demo/clojure/demo/src/demo/demo.clj"))
        ("oey" yaml-demo ("~/Documents/materials/demo/demo.yaml"))
        ("oeH" html-demo ("~/Documents/materials/demo/demo.html"))
        ("oec" c-demo ("~/Documents/materials/demo/demo.c"))
        ("oeg" go-demo ("~/cascode/go/src/demo/demo.go"))
        ("oeq" sql-demo ("~/Documents/materials/demo/demo.sql"))
        ("oeE" elixir-demo ("~/Documents/materials/demo/demo.exs"))
        ("oee" es-demo ("~/Documents/materials/demo/demo.es"))
        ("oek" haskell-demo ("~/Documents/materials/demo/demo.hs"))
        ("oex" chat-demo ("~/Documents/materials/mind-wave-chats/default.chat"))
        ("oet" txt-demo ("~/Documents/materials/demo/demo.txt"))))

;; Config files
(setq lx/config-files
      '(("och" hosts-config ("/sudo:root@localhost:/etc/hosts" "/etc/hosts"))
        ("ocS" sudoers ("/sudo:root@localhost:/etc/sudoers" "/etc/sudoers"))
        ("ocz" zshrc ("~/.zshrc"))
        ("oco" opencode ("~/.config/opencode/opencode.jsonc"))
        ("ocp" pryrc ("~/.pryrc"))
        ("ocl" vrl ("~/.vrl.yml"))
        ("ocg" git ("~/.gitconfig"))
        ("ocd" docker-config ("~/.docker"))
        ("ocs" ssh-config ("~/.ssh/config"))
        ("ocA" authorized_keys ("~/.ssh/authorized_keys"))
        ("oca" ansible-conf-dir ("/etc/ansible"))
        ("oct" tmux-conf ("~/.tmux.conf"))
        ("ocJ" jenkins-builder ("~/.jenkins-builder.yaml"))
        ("ocj" ideavimrc ("~/.ideavimrc"))
        ("ocn" nginx ("/usr/local/etc/nginx" "/opt/homebrew/etc/nginx" "/etc/nginx/conf.d" "/opt/nginx/conf"))
        ("ock" kubectl ("~/.kube/config"))
        ("ocK" k9s ("~/.k9s"))
        ("oc9" k9s2 ("~/.k9s"))
        ("ocq" arql ("~/.arql.d"))
        ("ocm" monq ("~/.monq.d"))
        ("ocM" maven ("~/.m2/settings.xml"))
        ("ocv" vimrc ("~/.vimrc"))))

;; Org files
(setq lx/org-files
      '(("oob" bookmarks-org ("~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org/bookmarks.org"))
        ("ood" tech-diary-org ("~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org/tech_diary.org"))
        ("ooh" homebrews-org ("~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org/homebrews.org"))
        ("oop" projects-org ("~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org/projects.org"))
        ("ool" learnings-org ("~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org/learnings.org"))
        ("oof" life-org ("~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org/life.org"))
        ("ooc" capture-org ("~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org/capture.org"))
        ("ooC" cheatsheet-org ("~/Documents/materials/cheatsheets"))
        ("oot" team-tasks-org ("~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org/team-tasks.org"))
        ("ook" kbd-macros-org ("~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org/kbd-macros.org"))
        ("ooj" jira-org ("~/Documents/materials/jira/recent-issues.org"))
        ("oor" rails-guides-org ("~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org/rails-guides-org/rails-guides-index.org"))))

(setq lx/server-files
      '(("os0" m6-ex "/rpc:m6.ex:~/")
        ("os2" m2 "/rpc:m2:~/")
        ("os4" m4 "/rpc:m4:~/")
        ("osj1" jicai-prod1 "/rpc:jicai.prod1:/data")
        ("osj2" jicai-prod2 "/rpc:jicai.prod2:/data")
        ("osj3" jicai-prod3 "/rpc:jicai.prod3:/data")
        ("osjd" jicai-dev "/rpc:jicai.dev:/data")
        ("osju" jicai-uat "/rpc:jicai.uat:/data")
        ("os6" ueos-dev "/rpc:ueos.dev:/data")
        ("os7" i7 "/rpc:i7:/data")
        ("os8" manjaro "/rpc:manjaro.z4:~/")
        ("osdd" donghe "/rpc:donghe:/data")
        ("osd0" donghe-hk "/rpc:donghe.hk:/etc/nginx/conf.d")
        ("osd1" donghe-hk01 "/rpc:donghe.hk01:/data/qwenpaw/donghe-fof-test/data/workspaces")
        ("osd2" donghe-hk02 "/rpc:donghe.hk02:/data/qwenpaw/clerk/data/workspaces/fof-clerk")
        ("os9" i9 "/rpc:i9:~/")
      ))

;; Cheat Sheets
(setq lx/cheatsheets
      '(("osr" emacs-regexp-cheatsheet ("~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org/cheatsheets/emacs-regexp-cheatsheets.org"))
        ("oso" org-mode-cheatsheet     ("~/Library/Mobile Documents/iCloud~com~appsonthemove~beorg/Documents/org/cheatsheets/org-mode-cheatsheets.org"))))

(defun lx/find-file-or-dired (filename)
  "Open FILENAME; directories go through `dired', files through `find-file'.

Robust against the intermittent \"~/.X is a directory\" error:
`find-file' delegates directory opening to `find-directory-functions',
which silently degrades to `(error \"%s is a directory\")' whenever
`dired-noselect' returns nil (e.g. when a `dired-after-readin-hook'
member fails on a large directory).  Going straight to `dired' for
directories bypasses that error path entirely, and falling back to
`dired' (the interactive command) when `dired-noselect' returns nil
keeps the user out of trouble.

`file-directory-p' is wrapped in `condition-case' so an unreachable
remote path falls back to `find-file', which will report the real
connection error instead."
  (let ((is-dir (condition-case nil (file-directory-p filename) (error nil))))
    (if is-dir
        (let ((buf (condition-case nil (dired-noselect filename) (error nil))))
          (if (buffer-live-p buf)
              (progn (set-buffer buf) (switch-to-buffer buf) buf)
            (dired filename)))
      (find-file filename))))

(defmacro lx/make-open-file-function (name dir)
  `(defun ,(intern (format "lx/open-file-%s" name)) (arg)
     (interactive "P")
     ,(if (stringp dir)
         `(lx/find-file-or-dired ,dir)
       `(if (not arg)
            (let* ((pwd default-directory)
                   (is-remote (or (string-prefix-p "/scp:" pwd)
                                  (string-prefix-p "/ssh:" pwd)
                                  (string-prefix-p "/rpc:" pwd)
                                  (eq major-mode 'ssh-zsh-ghostel-mode)))
                   (remote-host (if is-remote
                                    (if (eq major-mode 'ssh-zsh-ghostel-mode)
                                        (plist-get ssh-zsh-ghostel-ssh-options :host)
                                      (seq--elt-safe (split-string pwd ":") 1))
                                   nil))
                   (file-prefix (if remote-host (format "/rpc:%s:" remote-host) ""))
                   (files (mapcar (lambda (x) (concat file-prefix x)) ',dir))
                   (existing-file (seq-find (lambda (x) (file-exists-p x)) files)))
               (lx/find-file-or-dired (or existing-file (car files))))
           (let* ((existing-file (seq-find (lambda (x) (file-exists-p x)) ',dir)))
             (lx/find-file-or-dired (or existing-file (car files))))))))

(let ((result '()))
  (dolist (elem (append lx/dirs lx/demo-files lx/config-files lx/org-files lx/cheatsheets) result)
    (let ((kbd (nth 0 elem))
          (func-name (nth 1 elem))
          (dir (nth 2 elem)))
      (eval `(lx/make-open-file-function ,func-name ,dir))
      (add-to-list 'result kbd t)
      (add-to-list 'result (intern (format "lx/open-file-%s" func-name)) t)))
  (apply 'spacemacs/set-leader-keys result))

(defun lx/open-server-file (default-dir arg)
  "Open DEFAULT-DIR on the remote server, or current buffer's path with prefix ARG.
When ARG is nil, open DEFAULT-DIR directly.
When ARG is non-nil (e.g. via `C-u'), take the current buffer's file path
\(or directory for dired/non-file buffers), strip any remote TRAMP prefix to
get the bare absolute path, and open that path on the server corresponding
to DEFAULT-DIR.  Report a one-line error if the path does not exist there."
  (if (not arg)
      (lx/find-file-or-dired default-dir)
    (let* ((raw-path (or (buffer-file-name)
                         (and (derived-mode-p 'dired-mode)
                              (dired-current-directory))
                         default-directory))
           (local-path (and raw-path
                            (or (file-remote-p raw-path 'localname)
                                (expand-file-name raw-path))))
           (remote-prefix (file-remote-p default-dir)))
      (unless (and local-path remote-prefix)
        (user-error "Cannot resolve path for current buffer or server: %s" default-dir))
      (let* ((target-path (concat remote-prefix local-path))
             (exists (condition-case err
                         (file-exists-p target-path)
                       (error
                        (user-error "Failed to check remote path %s: %s"
                                    target-path (error-message-string err))))))
        (if exists
            (lx/find-file-or-dired target-path)
          (user-error "Remote path does not exist: %s" target-path))))))

(defmacro lx/make-open-server-file-function (name dir)
  `(defun ,(intern (format "lx/open-file-%s" name)) (arg)
     (interactive "P")
     (lx/open-server-file ,dir arg)))

(let ((result '()))
  (dolist (elem lx/server-files result)
    (let ((kbd (nth 0 elem))
          (func-name (nth 1 elem))
          (dir (nth 2 elem)))
      (eval `(lx/make-open-server-file-function ,func-name ,dir))
      (add-to-list 'result kbd t)
      (add-to-list 'result (intern (format "lx/open-file-%s" func-name)) t)))
  (apply 'spacemacs/set-leader-keys result))

(defun lx/open-emacs-info ()
  (interactive)
  (org-open-link-from-string "info:emacs#Top"))

(defun lx/open-elisp-info ()
  (interactive)
  (org-open-link-from-string "info:elisp#Top"))

(defun lx/open-org-info ()
  (interactive)
  (org-open-link-from-string "info:org#Top"))

(defun lx/open-mu4e-info ()
  (interactive)
  (org-open-link-from-string "info:mu4e#Top"))

(defun lx/open-magit-info ()
  (interactive)
  (org-open-link-from-string "info:magit#Top"))

(defun lx/open-evil-info ()
  (interactive)
  (org-open-link-from-string "info:evil#Top"))

(defun lx/load-ox-gfm ()
  (interactive)
  (load-library "ox-gfm"))

(defun lx/load-ox-reveal ()
  (interactive)
  (load-library "ox-reveal"))

(defun lx/load-ox-twbs ()
  (interactive)
  (load-library "ox-twbs"))

(defun lx/load-ob-ditaa ()
  (interactive)
  (load-library "ob-ditaa"))

(defun lx/load-ob-calc ()
  (interactive)
  (load-library "ob-calc"))

(defun lx/set-ibuffer-group-buffers-by-projects ()
  (interactive)
  (setq ibuffer-group-buffers-by 'projects))

(defun lx/set-ibuffer-group-buffers-by-modes ()
  (interactive)
  (setq ibuffer-group-buffers-by 'modes))

(defun lx/set-ibuffer-group-buffers-by-nil ()
  (interactive)
  (setq ibuffer-group-buffers-by nil))

(defun lx/toggle-maigt-log-date-format ()
  (interactive)
  (let* ((current-value (nth 1 magit-log-margin))
         (new-value (if (eq current-value 'age)
                        "%F %T"
                      'age)))
    (setf (nth 1 magit-log-margin) new-value)
    (message "Set magit-log-date-format to `%s'" new-value)))

(defun lx/helm-remote-locations ()
  (interactive)
  (helm :prompt "Remote locations: "
        :buffer "*helm-remote-locaions*"
        :sources
        (list (helm-build-sync-source "Remote locations"
                :fuzzy-match  t
                :candidates  (list (cons (format "%-20s%s" "m6.ex" "~") "/rpc:m6.ex:~/")
                                   (cons (format "%-20s%s" "m2" "~") "/rpc:m2:~")
                                   (cons (format "%-20s%s" "m4" "~") "/rpc:m4:~")
                                   (cons (format "%-20s%s" "lx.sd" "~") "/rpc:lx.sd:~")
                                   (cons (format "%-20s%s" "lx.sd16" "~") "/rpc:lx.sd16:~")
                                   (cons (format "%-20s%s" "lx.local" "~") "/rpc:lx:~")
                                   (cons (format "%-20s%s" "ueos.dev" "~") "/rpc:ueos.dev:~")
                                   (cons (format "%-20s%s" "ueos.dev" "/data") "/rpc:ueos.dev:/data")
                                   (cons (format "%-20s%s" "manjaro.z4" "~") "/rpc:manjaro.z4:~")
                                   (cons (format "%-20s%s" "manjaro.z4" "~/.openclaw") "/rpc:manjaro.z4:~/.openclaw")
                                   (cons (format "%-20s%s" "jicai.dev" "/data") "/rpc:jicai.dev:/data")
                                   (cons (format "%-20s%s" "jicai.dev" "/etc/nginx/conf.d") "/rpc:jicai.dev:/etc/nginx/conf.d")
                                   (cons (format "%-20s%s" "jicai.uat" "/data") "/rpc:jicai.uat:/data")
                                   (cons (format "%-20s%s" "jicai.uat" "/etc/nginx/conf.d") "/rpc:jicai.uat:/etc/nginx/conf.d")
                                   (cons (format "%-20s%s" "jicai.uat" "openvpn ccd") "/rpc:jicai.uat:/data/openvpn/openvpn-admin/openvpn/ccd")
                                   (cons (format "%-20s%s" "ubuntu.sd" "/data") "/rpc:ubuntu.sd:/data")
                                   (cons (format "%-20s%s" "ubuntu.sd" "openclaw workspace") "/rpc:ubuntu.sd:/data/copaw/workspaces/default")
                                   (cons (format "%-20s%s" "ubuntu.sd" "openclaw envs.json") "/rpc:ubuntu.sd:/data/.copaw.secret")
                                   (cons (format "%-20s%s" "jicai.prod1" "/data") "/rpc:jicai.prod1:/data")
                                   (cons (format "%-20s%s" "jicai.prod1" "/etc/nginx/conf.d") "/rpc:jicai.prod1:/etc/nginx/conf.d")
                                   (cons (format "%-20s%s" "jicai.prod2" "/data") "/rpc:jicai.prod2:/data")
                                   (cons (format "%-20s%s" "jicai.prod2" "/etc/nginx/conf.d") "/rpc:jicai.prod2:/etc/nginx/conf.d")
                                   (cons (format "%-20s%s" "jicai.prod3" "/data") "/rpc:jicai.prod3:/data")
                                   (cons (format "%-20s%s" "jicai.prod3" "/etc/nginx/conf.d") "/rpc:jicai.prod3:/etc/nginx/conf.d")
                                   (cons (format "%-20s%s" "donghe" "/data") "/rpc:donghe:/data")
                                   ;; (cons (format "%-20s%s" "dev42" "docker") "ssh:liuxiang@dev42|docker:liuxiang@container:/var/run/docker.sock")
                                   ;; (cons (format "%-20s%s" "lcl.devb" "/etc/nginx/conf.d") "/rpc:lcl.devb:/etc/nginx/conf.d")
                                   ;; (cons (format "%-20s%s" "ceres.devb" "/etc/nginx/conf.d") "/rpc:ceres.devb:/etc/nginx/conf.d")
                                   ;; (cons (format "%-20s%s" "ll.devb" "/etc/nginx/conf.d") "/rpc:ll.devb:/etc/nginx/conf.d")
                                   ;; (cons (format "%-20s%s" "md.dev" "/etc/nginx/conf.d") "/rpc:md.dev:/etc/nginx/conf.d")
                                   ;; (cons (format "%-20s%s" "lcl.fe1" "/etc/nginx/conf.d") "/rpc:lcl.fe1:/etc/nginx/conf.d")
                                   ;; (cons (format "%-20s%s" "lcl.fe2" "/etc/nginx/conf.d") "/rpc:lcl.fe2:/etc/nginx/conf.d")
                                   ;; (cons (format "%-20s%s" "ceres.fe1" "/opt/nginx/conf/conf.d") "/rpc:ceres.fe1:/opt/nginx/conf/conf.d")
                                   ;; (cons (format "%-20s%s" "ceres.fe2" "/opt/nginx/conf/conf.d") "/rpc:ceres.fe2:/opt/nginx/conf/conf.d")
                                   ;; (cons (format "%-20s%s" "jenkins2" "/data/jenkins_home/workspace/docker_file") "/rpc:jenkins2:/data/jenkins_home/workspace/docker_file")
                                   ;; (cons (format "%-20s%s" "jenkins2" "/data/jenkins_home/workspace") "/rpc:jenkins2:/data/jenkins_home/workspace")
                                   ;; (cons (format "%-20s%s" "ceres.api1" "~/") "/rpc:ceres.api1:~/")
                                   ;; (cons (format "%-20s%s" "ceres.api2" "~/") "/rpc:ceres.api2:~/")
                                   ;; (cons (format "%-20s%s" "ceres.job1" "~/") "/rpc:ceres.job1:~/")
                                   ;; (cons (format "%-20s%s" "ceres.job2" "~/") "/rpc:ceres.job2:~/")
                                   ;; (cons (format "%-20s%s" "ceres.job3" "~/") "/rpc:ceres.job3:~/")
                                   ;; (cons (format "%-20s%s" "ceres.mq" "~/") "/rpc:ceres.mq:~/")
                                   ;; (cons (format "%-20s%s" "elk2" "~/") "/rpc:elk2:~/")
                                   ;; (cons (format "%-20s%s" "gitlab.ktjr" "~/") "/rpc:gitlab.ktjr:~/")
                                   ;; (cons (format "%-20s%s" "jira" "~/") "/rpc:jira:~/")
                                   ;; (cons (format "%-20s%s" "kapi1" "~/") "/rpc:kapi1:~/")
                                   ;; (cons (format "%-20s%s" "kapi2" "~/") "/rpc:kapi2:~/")
                                   ;; (cons (format "%-20s%s" "kapi3" "~/") "/rpc:kapi3:~/")
                                   ;; (cons (format "%-20s%s" "khcpro" "~/") "/rpc:khcpro:~/")
                                   ;; (cons (format "%-20s%s" "kt01" "/etc/nginx/sites-enabled") "/rpc:kt01:/etc/nginx/sites-enabled")
                                   ;; (cons (format "%-20s%s" "kt02" "/etc/nginx/sites-enabled") "/rpc:kt02:/etc/nginx/sites-enabled")
                                   ;; (cons (format "%-20s%s" "kt03" "/etc/nginx/sites-enabled") "/rpc:kt03:/etc/nginx/sites-enabled")
                                   ;; (cons (format "%-20s%s" "kt04" "/etc/nginx/sites-enabled") "/rpc:kt04:/etc/nginx/sites-enabled")
                                   ;; (cons (format "%-20s%s" "kt05" "/etc/nginx/sites-enabled") "/rpc:kt05:/etc/nginx/sites-enabled")
                                   ;; (cons (format "%-20s%s" "root@kt01" "/etc/nginx/sites-enabled") "/rpc:root@kt01:/etc/nginx/sites-enabled")
                                   ;; (cons (format "%-20s%s" "root@kt02" "/etc/nginx/sites-enabled") "/rpc:root@kt02:/etc/nginx/sites-enabled")
                                   ;; (cons (format "%-20s%s" "root@kt03" "/etc/nginx/sites-enabled") "/rpc:root@kt03:/etc/nginx/sites-enabled")
                                   ;; (cons (format "%-20s%s" "root@kt04" "/etc/nginx/sites-enabled") "/rpc:root@kt04:/etc/nginx/sites-enabled")
                                   ;; (cons (format "%-20s%s" "root@kt05" "/etc/nginx/sites-enabled") "/rpc:root@kt05:/etc/nginx/sites-enabled")
                                   ;; (cons (format "%-20s%s" "lcl.api1" "~/") "/rpc:lcl.api1:~/")
                                   ;; (cons (format "%-20s%s" "lcl.api2_task" "~/") "/rpc:lcl.api2_task:~/")
                                   ;; (cons (format "%-20s%s" "lcl.pro1" "~/") "/rpc:lcl.pro1:~/")
                                   ;; (cons (format "%-20s%s" "lcl.pro2" "~/") "/rpc:lcl.pro2:~/")
                                   ;; (cons (format "%-20s%s" "lcl.pro3" "~/") "/rpc:lcl.pro3:~/")
                                   ;; (cons (format "%-20s%s" "mw" "~/") "/rpc:mw:~/")
                                   ;; (cons (format "%-20s%s" "nexus" "~/") "/rpc:nexus:~/")
                                   ;; (cons (format "%-20s%s" "R720" "/data") "/rpc:R720:/data")
                                   ;; (cons (format "%-20s%s" "R730" "/data") "/rpc:R730:/data")
                                   ;; (cons (format "%-20s%s" "repair.pro" "~/") "/rpc:repair.pro:~/")
                                   ;; (cons (format "%-20s%s" "seafile" "~/") "/rpc:seafile:~/")
                                   )
                :action  'find-file
                ))))

(spacemacs/set-leader-keys

  ;; Info bookmarks
  "oie" #'lx/open-emacs-info
  "oil" #'lx/open-elisp-info
  "oio" #'lx/open-org-info
  "oim" #'lx/open-mu4e-info
  "oig" #'lx/open-magit-info
  "oiv" #'lx/open-evil-info

  ;; project tmp files
  "ops" #'lx/find-or-create-projectile-snippet-file
  "oph" #'lx/find-or-create-projectile-request-file
  "opo" #'lx/find-or-create-projectile-snippet-org

  ;; load libraries
  "oll" #'load-library
  "olg" #'lx/load-ox-gfm
  "olr" #'lx/load-ox-reveal
  "olb" #'lx/load-ox-twbs
  "old" #'lx/load-ob-ditaa
  "olc" #'lx/load-ob-calc

  ;; Set ibuffer group by
  "obp" #'lx/set-ibuffer-group-buffers-by-projects
  "obm" #'lx/set-ibuffer-group-buffers-by-modes
  "obn" #'lx/set-ibuffer-group-buffers-by-nil

  "om" #'lx/toggle-global-evil-mc-mode

  "ogt" #'lx/toggle-maigt-log-date-format

  "ofs" #'lx/save-scratch

  "oac" #'carbon-now-sh

  "oss" #'lx/helm-remote-locations
  )
