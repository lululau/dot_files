;; -*- lexical-binding: t; -*-
;; rexel: Rex multiplexer 的 Emacs 客户端（基于 ghostel）。
;; 本机 Rex server 由 Rex.app 运行，rexel 会自动连上它的 unix socket。

(with-eval-after-load 'rexel
  ;; C-c C-r 前缀在任何 buffer 可用（README 推荐绑定）
  (define-key global-map (kbd "C-c C-r") 'rexel-prefix-map)
  ;; attach 时直接显示 session 当前 focused 的 block，而不是询问
  (setq rexel-attach-display 'focused)
  ;; 在 project 里 M-x rexel 复用该 project 的 session
  (setq rexel-default-session-function #'rexel-project-session-label)
  ;; 远程 Rex server 按需添加（Tailscale 或 ssh 地址）：
  ;; (setq rexel-hosts '(("m6" "m6-rex.potoroo-qilin.ts.net")
  ;;                     ("z4" "ssh://z4")))

  ;; ------------------------------------------------------------------
  ;; Window 列表（tab bar）：block buffer 的 mode-line buffer 显示区
  ;; 渲染为「[Host] [session]  1:tab名  2:tab名 …」。
  ;;
  ;; - libghostty/ghostel 不提供 tab bar（那是 multiplexer/客户端层
  ;;   职责），这里覆盖 buffer-local `mode-line-buffer-identification'
  ;;   ——spaceline 的 buffer-id 段读它，位置恰好在 buffer 显示区。
  ;; - tab 名默认取该 tab 焦点 block 的当前工作目录（ghostel 的
  ;;   OSC 7 跟踪，`default-directory'），有标签则用标签。
  ;; - 点击 tab 切换，当前 block 所在 tab 用强调色；点击主机或
  ;;   session 名打开会话菜单。session 激活的 tab 带 *。
  ;;   切换 tab 时，在当前 Emacs pane 中显示它的焦点终端。
  ;; - 键位（仅 block buffer 内）：s-r s-N 切到 N 号 window，
  ;;   s-r s-\ 在最近两个 window 间来回，s-r s-b 用 helm 选
  ;;   host/session；其余键落到 rexel-prefix-map。
  ;; ------------------------------------------------------------------

  (defface lx/rexel-current-window '((t :inherit success :weight bold))
    "Rex window 列表里当前 block 所在 window（tab）的 face。"
    :group 'rexel)

  (defvar-local lx/rexel--tabs nil
    "本 buffer 所属 session 的 window（tab）列表，`lx/rexel--set-tabs' 维护。
元素为 (NUMBER LABEL WINDOW-ID BLOCK-IDS FOCUSED-BID)：tab 编号、
标签（无标签为 nil）、Rex 的 window_id、tab 内全部终端 block 的 id、
tab 焦点 block 的 id（用于取工作目录）。")

  (defvar-local lx/rexel--active-tab nil
    "本 buffer 所属 session 当前激活 tab 的 window_id，nil 表示未知。")

  (defvar lx/rexel--tab-maps (make-hash-table :test #'equal)
    "window_id → tab 段的 mode-line 点击 keymap 缓存。")
  (clrhash lx/rexel--tab-maps)

  (defvar lx/rexel--recent-tabs (make-hash-table :test #'equal)
    "按 Rex 连接地址和 session ID 记录 Emacs 最近访问的两个 window ID。")

  (defvar-local lx/rexel--last-ml-dir nil
    "上次刷新 mode-line 时的 OSC 7 目录，用于检测变化。")

  ;;; 数据：view 应用后缓存 tab 列表 ----------------------------------

  (defun lx/rexel--set-tabs (conn sid view)
    "把 VIEW 的 tab 列表写进 session SID 每个 block buffer 的 buffer-local。
与 `rexel--apply-view' 的过期判定一致：仅当 VIEW 的 revision 已写入
`rexel--conn-revisions'（即该 view 刚被采用）时才生效。"
    (when (equal (alist-get 'revision view)
                 (alist-get sid (rexel--conn-revisions conn) nil nil #'equal))
      (let* ((numbers (rexel--session-numbers conn sid view))
             (tabs (mapcar (lambda (tab)
                             (list (rexel--tab-number numbers tab)
                                   (rexel--tab-label tab)
                                   (alist-get 'window_id tab)
                                   (mapcar (lambda (entry)
                                             (alist-get 'block_id (car entry)))
                                           (rexel--tab-terminal-blocks tab))
                                   (rexel--tab-block tab)))
                           (alist-get 'windows view)))
             (active (alist-get 'active_window_id view)))
        (setq tabs (cl-sort tabs #'< :key #'car))
        (dolist (buf (rexel--session-buffers sid))
          (with-current-buffer buf
            (when (eq rexel--conn conn)
              (setq lx/rexel--tabs tabs
                    lx/rexel--active-tab active)))))))

  (defun lx/rexel--apply-view-tabs (orig conn sid view &rest _)
    "`rexel--apply-view' 的 :around advice：view 应用后同步 tab 列表。"
    (funcall orig conn sid view)
    (lx/rexel--set-tabs conn sid view))
  (advice-add 'rexel--apply-view :around #'lx/rexel--apply-view-tabs)

  (defun lx/rexel--directory-updated (&rest _)
    "`ghostel--update-directory' 的 :after advice：OSC 7 目录变化后
刷新同 session block buffer 的 mode-line（tab 名含工作目录）。"
    (when (and (bound-and-true-p rexel-block-mode)
               rexel--session-id
               (not (equal lx/rexel--last-ml-dir ghostel--last-directory)))
      (setq lx/rexel--last-ml-dir ghostel--last-directory)
      (dolist (buf (rexel--session-buffers rexel--session-id))
        (with-current-buffer buf
          (force-mode-line-update)))))

  ;;; 渲染 -----------------------------------------------------------

  (defun lx/rexel--host-name ()
    "本 block 的主机名（取首段标签）：TRAMP 远程取其 host，本机取 `system-name'。"
    (car (split-string (or (file-remote-p default-directory 'host)
                           (system-name))
                       "\\." t)))

  (defun lx/rexel--tab-cwd (conn bid)
    "返回 block BID 终端的当前工作目录，取不到时返回 nil。"
    (when-let* ((buf (and conn bid (gethash bid (rexel--conn-blocks conn))))
                ((buffer-live-p buf))
                (dir (buffer-local-value 'default-directory buf))
                ((not (string-empty-p dir))))
      dir))

  (defun lx/rexel--tab-segment (tab)
    "把 TAB 渲染成 mode-line 字符串段：序号:名称。"
    (pcase-let ((`(,number ,label ,wid ,block-ids ,focused-bid) tab))
      (let* ((dir (lx/rexel--tab-cwd rexel--conn focused-bid))
             (host (and dir (file-remote-p dir 'host)))
             (prefix (and host (concat host ":")))
             (path (and dir
                        (directory-file-name
                         (or (file-remote-p dir 'localname) dir))))
             (name (or label (and path (concat prefix (abbreviate-file-name path))) ""))
             (name (if (> (length name) 16)
                       (concat "…" (substring name (- (length name) 15)))
                     name))
             (own (and rexel--block-id (member rexel--block-id block-ids)))
             (text (concat (number-to-string number)
                           (if (string-empty-p name) "" (concat ":" name))
                           (if (and lx/rexel--active-tab
                                    (not own)
                                    (equal wid lx/rexel--active-tab))
                               "*" ""))))
        (propertize text
                    'face (if own 'lx/rexel-current-window 'shadow)
                    'help-echo (format "mouse-1: 切换到 Rex window %s"
                                       (or (and path (concat prefix path))
                                           label
                                           (number-to-string number)))
                    'mouse-face 'mode-line-highlight
                    'local-map (lx/rexel--tab-map wid)))))

  (defun lx/rexel--buffer-identification ()
    "mode-line buffer 显示区：[Host] [session] 加右侧 window 列表。"
    (if (and rexel--conn rexel--session-id lx/rexel--tabs)
        (let ((host (lx/rexel--host-name))
              (label (or (alist-get rexel--session-id
                                    (rexel--conn-sessions rexel--conn)
                                    nil nil #'equal)
                         "rex"))
              (tabs (mapconcat #'lx/rexel--tab-segment lx/rexel--tabs " ")))
          (concat (propertize (format "[%s] [%s]" host label)
                              'face 'mode-line-buffer-id
                              'help-echo "mouse-1 / mouse-3: 选择 Rex 主机和会话"
                              'mouse-face 'mode-line-highlight
                              'local-map lx/rexel--session-menu-map)
                  "  " tabs))
      (propertize (buffer-name) 'face 'mode-line-buffer-id)))

  (defun lx/rexel--powerline-buffer-id (orig &optional face pad)
    "在 Rex buffer 中保留每个 mode-line 项目的 face 和点击绑定。"
    (if (bound-and-true-p rexel-block-mode)
        ;; Powerline 的普通 buffer-id 会给整段套同一个 local-map。
        (powerline-raw (concat " " (lx/rexel--buffer-identification)) face pad)
      (funcall orig face pad)))

  (with-eval-after-load 'powerline
    (advice-add 'powerline-buffer-id :around #'lx/rexel--powerline-buffer-id))

  ;;; 切换 -----------------------------------------------------------

  (defun lx/rexel--remember-current-tab ()
    "记录当前 Rex buffer 所属的 window，返回 (当前 ID . 上一个 ID)。"
    (when-let* ((conn rexel--conn)
                (sid rexel--session-id)
                (tab (seq-find (lambda (entry)
                                 (member rexel--block-id (nth 3 entry)))
                               lx/rexel--tabs)))
      (let* ((key (cons (rexel--conn-endpoints conn) sid))
             (wid (nth 2 tab))
             (recent (gethash key lx/rexel--recent-tabs)))
        (if (equal wid (car recent))
            recent
          (puthash key (cons wid (car recent)) lx/rexel--recent-tabs)))))

  (defun lx/rexel--remember-window (window)
    "记录当前选中的 Emacs 窗口 WINDOW 所显示的 Rex window。"
    (when (eq window (selected-window))
      (with-current-buffer (window-buffer window)
        (lx/rexel--remember-current-tab))))

  (defun lx/rexel--switch-to-tab (wid)
    "在当前 Emacs 窗口显示 Rex window WID 的焦点终端。"
    (if-let* ((conn rexel--conn)
              (sid rexel--session-id))
        (let ((window (selected-window)))
          (lx/rexel--remember-current-tab)
          (rexel--tab-again
           conn sid wid
           (lambda (_view tab)
             (when (window-live-p window)
               (let ((buffer (gethash (rexel--tab-block tab)
                                      (rexel--conn-blocks conn))))
                 (if (buffer-live-p buffer)
                     (progn
                       (set-window-buffer window buffer)
                       (with-current-buffer buffer
                         (rexel--window-selected window)))
                   (message "rexel: 目标 window 没有可显示的终端")))))))
      (message "rexel: 未连接，无法切换 window")))

  (defun lx/rexel--tab-map (wid)
    "返回 window WID 的 mode-line 点击 keymap，结果缓存。"
    (or (gethash wid lx/rexel--tab-maps)
        (let ((map (make-sparse-keymap)))
          (define-key map [mode-line mouse-1]
                      (lambda (event)
                        (interactive "e")
                        (select-window (posn-window (event-start event)))
                        (lx/rexel--switch-to-tab wid)))
          (puthash wid map lx/rexel--tab-maps)
          map)))

  (defun lx/rexel-select-window (n)
    "切换到编号为 N 的 Rex window（tab）。"
    (if-let* ((tab (seq-find (lambda (w) (= (car w) n)) lx/rexel--tabs)))
        (lx/rexel--switch-to-tab (nth 2 tab))
      (message "rexel: session 没有 %d 号 window" n)))

  (defun lx/rexel--step-window (offset)
    "从当前 buffer 所属的 Rex window 按序号顺序移动 OFFSET 项。"
    (if-let* ((index (cl-position-if (lambda (tab)
                                       (member rexel--block-id (nth 3 tab)))
                                     lx/rexel--tabs)))
        (when (cdr lx/rexel--tabs)
          (let ((tab (nth (mod (+ index offset) (length lx/rexel--tabs))
                          lx/rexel--tabs)))
            (lx/rexel--switch-to-tab (nth 2 tab))))
      (message "rexel: 当前 buffer 没有对应的 window")))

  (defun lx/rexel-previous-window ()
    "切换到同一 session 的前一个 Rex window，首项回到末项。"
    (interactive)
    (lx/rexel--step-window -1))

  (defun lx/rexel-next-window ()
    "切换到同一 session 的后一个 Rex window，末项回到首项。"
    (interactive)
    (lx/rexel--step-window 1))

  (defun lx/rexel-last-window ()
    "在当前 Rex session 最近访问的两个 window 之间来回切换。"
    (interactive)
    (if-let* ((wid (cdr (lx/rexel--remember-current-tab)))
              ((seq-some (lambda (tab) (equal wid (nth 2 tab))) lx/rexel--tabs)))
        (lx/rexel--switch-to-tab wid)
      (message "rexel: 当前 session 没有可切换的上一个 window")))

  ;;; 菜单和 Helm 选 host / session ----------------------------------

  (defun lx/rexel--session-menu (event)
    "从鼠标 EVENT 的位置打开 Rex 会话菜单。"
    (interactive "e")
    (let ((window (posn-window (event-start event))))
      (lx/rexel--collect-sessions
       (lambda (entries)
         (cond
          ((null entries)
           (message "rexel: 没有找到任何 session"))
          ((window-live-p window)
           (let* ((items (mapcar (lambda (entry)
                                  (pcase-let ((`(,host ,sid ,label) entry))
                                    (cons (format "[%s] %s" (or (car host) "本机") label)
                                          (list host sid))))
                                entries))
                  (items (seq-sort-by #'car #'string-lessp items))
                  (choice (x-popup-menu event
                                        (list "Rex" (cons "Rex 主机与会话" items)))))
             (when (and choice (window-live-p window))
               (select-window window)
               (apply #'lx/rexel--open-session choice)))))))))

  (defvar lx/rexel--session-menu-map
    (let ((map (make-sparse-keymap)))
      (define-key map [mode-line mouse-1] #'lx/rexel--session-menu)
      (define-key map [mode-line mouse-3] #'lx/rexel--session-menu)
      map)
    "Rex mode-line 主机与会话名的鼠标绑定。")

  (defun lx/rexel--collect-sessions (callback)
    "异步收集全部 host 的 (HOST SID LABEL) 列表后调 CALLBACK。
8 秒兜底：连不上的 host 用已收集到的结果先弹。"
    (let* ((hosts (rexel--hosts))
           (remaining (list (length hosts)))
           (entries nil)
           (ran (list nil))
           (finish (lambda ()
                     (unless (car ran)
                       (setcar ran t)
                       (funcall callback entries)))))
      (dolist (host hosts)
        (rexel--connect
         host
         (lambda (conn)
           (rexel--request conn "session.list" nil
                           (lambda (result err)
                             (unless err
                               ;; JSON 数组是 vector，seq-doseq 通吃
                               (seq-doseq (s (alist-get 'sessions result))
                                 (push (list host (alist-get 'session_id s)
                                             (alist-get 'label s))
                                       entries)))
                             (setcar remaining (1- (car remaining)))
                             (when (zerop (car remaining))
                               (run-at-time 0 nil finish)))))))
      (run-at-time 8 nil finish)))

  (defun lx/rexel--open-session (host sid)
    "连接 HOST 并显示 session SID（已 attach 的直接展示焦点 block）。"
    (rexel--connect
     host
     (lambda (conn)
       (if (assoc sid (rexel--conn-sessions conn))
           (rexel--with-view conn sid
                             (lambda (view)
                               (rexel--show-attached conn sid view 'focused)))
         (rexel--attach-session conn sid 'focused)))))

  (defun lx/rexel-helm-sessions ()
    "用 helm 列出全部 host 的 Rex session，选择后切换过去。"
    (interactive)
    (lx/rexel--collect-sessions
     (lambda (entries)
       (if (null entries)
           (message "rexel: 没有找到任何 session")
         ;; helm 传给 action 的候选可能丢失 text property，故按
         ;; display 字符串在 cands 里 assoc 查回 (HOST SID)。
         (let ((cands
                (mapcar (lambda (e)
                          (pcase-let ((`(,host ,sid ,label) e))
                            (cons (format "[%s] %s" (or (car host) "本机") label)
                                  (list host sid))))
                        entries)))
           (helm
            :sources
            `((name . "Rex host / session")
              (candidates . ,(mapcar #'car cands))
              (action . (("Switch to session"
                          . ,(lambda (cand)
                               (pcase-let ((`(,host ,sid)
                                            (cdr (assoc cand cands #'equal))))
                                 (lx/rexel--open-session host sid)))))))
            :buffer "*helm rexel*"))))))

  ;;; 键位：s-r 前缀（s-N / s-\\ / s-b，其余落 rexel-prefix-map）-----

  (defvar lx/rexel-s-map
    (let ((map (make-sparse-keymap)))
      (dotimes (i 10)
        (let ((win (if (zerop i) 10 i)))
          (define-key map (kbd (format "s-%d" i))
                      (lambda () (interactive) (lx/rexel-select-window win)))))
      (define-key map (kbd "s-\\") #'lx/rexel-last-window)
      (define-key map (kbd "s-b") #'lx/rexel-helm-sessions)
      map)
    "s-r 前缀下的 window 切换键位表。")

  (define-key rexel-block-mode-map (kbd "s-r")
              (make-composed-keymap lx/rexel-s-map rexel-prefix-map))
  (define-key rexel-block-mode-map (kbd "s-[") #'lx/rexel-previous-window)
  (define-key rexel-block-mode-map (kbd "s-]") #'lx/rexel-next-window)
  (define-key rexel-block-mode-map (kbd "M-<tab>") #'lx/rexel-last-window)
  (define-key rexel-block-mode-map (kbd "M-TAB") #'lx/rexel-last-window)

  ;;; 接线：mode hook + 热升级 ---------------------------------------

  (defun lx/rexel--mode-line-setup ()
    "把本 buffer 的 mode-line 显示区换成 [Host] [session] + window 列表。
覆盖 buffer-local `mode-line-buffer-identification'（spaceline 的
buffer-id 段渲染它）；并撤销旧版前置 `mode-line-format' 的注入。"
    (when (and (local-variable-p 'mode-line-format)
               (equal (car mode-line-format)
                      '(rexel-block-mode (:eval (lx/rexel-tab-bar)))))
      (kill-local-variable 'mode-line-format))
    (setq mode-line-buffer-identification
          '(:eval (lx/rexel--buffer-identification)))
    ;; ghostel 会按 `ghostel-buffer-identification-format' 重算并覆盖
    ;; buffer-identification（OSC 7 目录/标题变化时触发）；block buffer
    ;; 里置 nil 让它放手，普通 ghostel 终端不受影响。
    (when (boundp 'ghostel-buffer-identification-format)
      (setq-local ghostel-buffer-identification-format nil))
    (when (boundp 'spaceline-buffer-id-max-length)
      (setq-local spaceline-buffer-id-max-length 150))
    (force-mode-line-update))

  (add-hook 'rexel-block-mode-hook #'lx/rexel--mode-line-setup)
  (advice-add 'ghostel--update-directory :after #'lx/rexel--directory-updated)
  (advice-add 'rexel--window-selected :after #'lx/rexel--remember-window)
  (advice-add 'rexel--window-shown :after #'lx/rexel--remember-window)

  ;; 热升级：重载本文件时，给已存在的 block buffer 应用新显示，
  ;; 并刷新一次各 session 的 view（补齐新的 tab 缓存结构）。
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (bound-and-true-p rexel-block-mode)
        (lx/rexel--mode-line-setup))))
  (dolist (conn rexel--conns)
    (dolist (pair (rexel--conn-sessions conn))
      (rexel--schedule-view-refresh conn (car pair))))
  )
