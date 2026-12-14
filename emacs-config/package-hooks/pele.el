;; -*- lexical-binding: t; -*-

;; pele — Mermaid 编辑与实时 SVG 预览
;; 包声明见 .spacemacs 的 dotspacemacs-additional-packages（recipe 安装），
;; autoloads 由 package.el 自动注册；native 渲染模块下载到
;; ~/.emacs.d/pele/modules/<version>/<platform>/，无 Node.js / CLI / 浏览器依赖。

(declare-function pele-org-mode "pele")
(declare-function pele-markdown-mode "pele-markdown")

;; 升级包（recipe 重新构建）后首次渲染时自动下载匹配版本的 native 模块；
;; 也可手动 M-x pele-download-module（C-u 前缀强制重装）。
(defvar pele-module-auto-install 'download)

;; Org: mermaid / pele 代码块下方实时预览
;; （预览图上 evil j/k 可正常跨过，图上 RET 打开原图，q 返回）
(add-hook 'org-mode-hook #'pele-org-mode)

;; Markdown: fenced mermaid 块实时预览
(add-hook 'markdown-mode-hook #'pele-markdown-mode)
(add-hook 'markdown-ts-mode-hook #'pele-markdown-mode)

;; Org Babel 导出:
;;   #+begin_src pele :file diagram.svg :results file graphics
;;   flowchart LR
;;     Edit --> Preview --> Export
;;   #+end_src
;; （org-babel-execute:pele 有 autoload cookie，org 按需加载 ob-pele；
;;  .mmd/.mermaid 文件的 pele-mode 关联同样由 autoloads 自动注册）
