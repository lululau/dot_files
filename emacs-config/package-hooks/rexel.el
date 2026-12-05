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
  )
