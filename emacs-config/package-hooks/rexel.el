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
  ;; Tab bar：在 block buffer 底部（mode-line）显示所属 session 的
  ;; Rex window 列表。libghostty/ghostel 不提供 tab bar——那是
  ;; multiplexer/客户端层的职责——这里用 Emacs 的 mode-line 实现：
  ;; view 变化 → advice 缓存 tab 列表到 buffer-local →
  ;; `rexel--apply-view' 本就会 `force-mode-line-update' → 自动重渲染。
  ;; 当前 block 所在 tab 加粗，session 激活的 tab 带 *，鼠标点击切换。
  ;; ------------------------------------------------------------------

  (defface lx/rexel-tab-active '((t :inherit bold))
    "Rex tab bar 里当前 block 所在 tab 的 face。"
    :group 'rexel)

  (defvar-local lx/rexel--tabs nil
    "本 buffer 所属 session 的 tab 列表，由 `lx/rexel--set-tabs' 维护。
元素为 (NUMBER LABEL WINDOW-ID BLOCK-IDS)：tab 编号、标签（无标签为
nil）、Rex 的 window_id、tab 内全部终端 block 的 id。")

  (defvar-local lx/rexel--active-tab nil
    "本 buffer 所属 session 当前激活 tab 的 window_id，nil 表示未知。")

  (defvar lx/rexel--tab-maps (make-hash-table :test #'equal)
    "window_id → tab 段的 mode-line 点击 keymap 缓存。")

  (defvar lx/rexel--tab-construct '(rexel-block-mode (:eval (lx/rexel-tab-bar)))
    "Tab bar 的 mode-line 条件构造，仅在 `rexel-block-mode' buffer 渲染。")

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
                                           (rexel--tab-terminal-blocks tab))))
                           (alist-get 'windows view)))
             (active (alist-get 'active_window_id view)))
        (dolist (buf (rexel--session-buffers sid))
          (with-current-buffer buf
            (setq lx/rexel--tabs (cl-sort tabs #'< :key #'car)
                  lx/rexel--active-tab active))))))

  (defun lx/rexel--apply-view-tabs (orig conn sid view &rest _)
    "`rexel--apply-view' 的 :around advice：view 应用后同步 tab bar 数据。"
    (funcall orig conn sid view)
    (lx/rexel--set-tabs conn sid view))
  (advice-add 'rexel--apply-view :around #'lx/rexel--apply-view-tabs)

  (defun lx/rexel--tab-map (wid)
    "返回 window WID 的 mode-line 点击 keymap，结果缓存。"
    (or (gethash wid lx/rexel--tab-maps)
        (let ((map (make-sparse-keymap)))
          (define-key map [mode-line mouse-1]
                      (lambda (event)
                        (interactive "e")
                        (lx/rexel--select-tab event wid)))
          (puthash wid map lx/rexel--tab-maps)
          map)))

  (defun lx/rexel--select-tab (event wid)
    "处理 mode-line 点击 EVENT：切换到 window WID 的 tab。"
    (with-selected-window (posn-window (event-start event))
      (if-let* ((conn rexel--conn)
                (sid rexel--session-id))
          ;; 与 attach 的 tab 选择同路径：重新取当前 view 再展示
          (rexel--tab-again conn sid wid
                            (apply-partially #'rexel--show-tab conn sid))
        (message "rexel: 未连接，无法切换 tab"))))

  (defun lx/rexel--tab-segment (tab)
    "把 TAB（NUMBER LABEL WINDOW-ID BLOCK-IDS）渲染成 mode-line 字符串段。"
    (pcase-let ((`(,number ,label ,wid ,block-ids) tab))
      (let* ((name (if (or (null label) (string-empty-p label))
                       (number-to-string number)
                     (concat (number-to-string number) ":" label)))
             (name (if (> (length name) 16) (substring name 0 16) name))
             (own (and rexel--block-id (member rexel--block-id block-ids)))
             (text (if (and lx/rexel--active-tab
                            (not own)
                            (equal wid lx/rexel--active-tab))
                       (concat name "*") name)))
        (propertize text
                    'face (if own 'lx/rexel-tab-active 'shadow)
                    'help-echo (format "mouse-1: 切换到 Rex tab %s" name)
                    'mouse-face 'mode-line-highlight
                    'local-map (lx/rexel--tab-map wid)))))

  (defun lx/rexel-tab-bar ()
    "Mode-line 段：session 的 Rex window（tab）列表。
当前 block 所在的 tab 加粗，session 激活的 tab 带 *，点击切换。"
    (when lx/rexel--tabs
      (concat (mapconcat #'lx/rexel--tab-segment lx/rexel--tabs " "))))

  (defun lx/rexel--mode-line-setup ()
    "把 tab bar 构造前置进本 buffer 的 mode-line-format。
spaceline 整体接管默认 `mode-line-format' 且不含 `mode-line-misc-info'
（rexel 自带的 size-tag 走 misc-info，在 spaceline 下不可见），故按
buffer 注入；重复执行幂等。"
    (unless (member lx/rexel--tab-construct mode-line-format)
      (let ((base (if (and (local-variable-p 'mode-line-format)
                           (listp mode-line-format))
                      mode-line-format
                    (default-value 'mode-line-format))))
        (setq mode-line-format
              (if (listp base)
                  (apply #'list lx/rexel--tab-construct base)
                (list lx/rexel--tab-construct base))))))

  (add-hook 'rexel-block-mode-hook #'lx/rexel--mode-line-setup)
  )
