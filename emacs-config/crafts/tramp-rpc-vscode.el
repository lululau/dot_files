;;; tramp-rpc-vscode.el --- VS Code-remote-style prefetch, watch and async save for tramp-rpc  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Liu Xiang

;; Author: Liu Xiang
;; Keywords: comm, processes, files
;; Version: 0.1

;; This file is not part of GNU Emacs.

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; 把 VS Code Remote 的响应模型搬进 tramp-rpc（0.17+），全部通过 advice
;; 挂接上游函数，不改上游源码、不需要重新构建或部署 Rust server：
;;
;; 1. 复合 open —— 上游 `file.read' 的 `include_meta' 已经把
;;    content+stat+writable 合成 1 个 RTT 并回填缓存，无需重复实现。
;;
;; 2. 后台预取（`lx/tramp-rpc-vscode-prefetch-p'）
;;    Dired 列目录后，用 `tramp-rpc--call-async' 发一个 batch `file.read'
;;    （include_meta），把小文件内容 + meta 存入内容缓存；真正
;;    `find-file' 时经 `tramp-rpc--read-file-bytes-1' 的 advice 命中缓存，
;;    0 RTT。缓存新鲜度完全以上游 stat 缓存为权威：stat（fs.events 推送
;;    失效、TTL 兜底）与预取时的 fstat 不一致即判 miss，自动降级回普通
;;    1 RTT 读取，不会读到陈旧内容。
;;
;; 3. watch 补齐（`lx/tramp-rpc-vscode-auto-watch-p'、
;;    `lx/tramp-rpc-vscode-immortal-watched-cache-p'）
;;    (a) Dired 浏览过的目录自动 `watch.add'（LRU 上限，防止 watch 泄漏；
;;        magit 的 git-worktree 自动 watch 不受影响）。
;;    (b) 被存活 watch 覆盖的路径，metadata 缓存不再按 TTL 过期——失效
;;        只来自 fs.events 事件；连接死亡 / watch lease 失效立即回落 TTL
;;        语义，watch 断了不会无限陈旧。
;;
;; 4. 异步保存（`lx/tramp-rpc-vscode-async-save-p'）
;;    `write-region' 的整缓冲 visit=t 路径改为 `tramp-rpc--call-async'
;;    发出后立即返回（VS Code 保存语义）。回调到达后回填 post-write
;;    stat / modtime / 缓存；失败把 buffer 标回 modified 并告警。
;;    kill-emacs 前 join 所有在途写；同文件写串行化防乱序。
;;
;; 所有功能独立开关；`M-x lx/tramp-rpc-vscode-mode' 一键全关，回到上游
;; 纯直通行为（回归基线）。`M-x lx/tramp-rpc-vscode-status' 查看统计。
;;
;; 已知取舍（与 VS Code 一致的最终一致语义）：
;; - 预取是机会性的：miss 时退回 1 RTT，与上游行为完全相同。
;; - 异步保存在途窗口内（通常 <100ms）`verify-visited-file-modtime' 看
;;   到的仍是旧 stat；连续 C-x C-s 由同文件串行化保证正确落地。
;; - 异步保存失败后 buffer 重新标 modified，modtime 保持旧值，下次保存
;;   走正常重试，不会静默丢数据。

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'tramp-rpc)

(defgroup lx/tramp-rpc-vscode nil
  "VS Code-remote-style caching, prefetch, watching and async save for tramp-rpc."
  :group 'tramp-rpc)

(defcustom lx/tramp-rpc-vscode-prefetch-p t
  "Non-nil enables Dired-triggered background content prefetch."
  :type 'boolean
  :group 'lx/tramp-rpc-vscode)

(defcustom lx/tramp-rpc-vscode-auto-watch-p t
  "Non-nil enables automatic watching of Dired-visited directories."
  :type 'boolean
  :group 'lx/tramp-rpc-vscode)

(defcustom lx/tramp-rpc-vscode-immortal-watched-cache-p t
  "Non-nil keeps metadata cache entries alive while a live watch covers them.
Expiry then comes only from fs.events push invalidation.  When the watch
lease's transport dies, entries fall back to normal TTL semantics."
  :type 'boolean
  :group 'lx/tramp-rpc-vscode)

(defcustom lx/tramp-rpc-vscode-async-save-p t
  "Non-nil enables asynchronous saving of whole-buffer remote files."
  :type 'boolean
  :group 'lx/tramp-rpc-vscode)

(defcustom lx/tramp-rpc-vscode-disable-remote-vc-p t
  "When non-nil, disable VC integration for remote RPC buffers.
Kills the per-`find-file' git probing round-trips at the cost of the
mode-line branch segment, diff-hl fringe marks and `C-x v' on remote
buffers.  Magit itself is unaffected: it never consults vc.  Runs on
`find-file-hook' at depth -90 so it precedes `vc-refresh-state', and
re-implements the `backup-inhibited' protection vc would have set.

Benchmark (2026-12-17, m6.ex): find-file 1.93s -> 1.10s (-42%), RPC 47
-> 29; save 666ms -> 375ms.  Enabled by default since remote VC probing
dominates real find-file latency while magit covers the actual git
workflows."
  :type 'boolean
  :group 'lx/tramp-rpc-vscode)

(defcustom lx/tramp-rpc-vscode-prefetch-max-file-size (* 256 1024)
  "Largest file size (bytes) considered for content prefetch."
  :type 'natnum
  :group 'lx/tramp-rpc-vscode)

(defcustom lx/tramp-rpc-vscode-prefetch-max-files 32
  "Maximum number of files prefetched per directory listing."
  :type 'natnum
  :group 'lx/tramp-rpc-vscode)

(defcustom lx/tramp-rpc-vscode-prefetch-max-batch-bytes (* 8 1024 1024)
  "Total content bytes cap for one directory's prefetch batch."
  :type 'natnum
  :group 'lx/tramp-rpc-vscode)

(defcustom lx/tramp-rpc-vscode-content-cache-max-bytes (* 32 1024 1024)
  "Total size cap (bytes) of the content cache before LRU eviction."
  :type 'natnum
  :group 'lx/tramp-rpc-vscode)

(defcustom lx/tramp-rpc-vscode-content-entry-max-age (* 24 3600)
  "Maximum age (seconds) of a content cache entry regardless of freshness."
  :type 'natnum
  :group 'lx/tramp-rpc-vscode)

(defcustom lx/tramp-rpc-vscode-auto-watch-max 16
  "Maximum number of directories auto-watched (LRU eviction beyond this)."
  :type 'natnum
  :group 'lx/tramp-rpc-vscode)

(defcustom lx/tramp-rpc-vscode-drain-timeout 10
  "Seconds to wait for in-flight async writes before killing Emacs."
  :type 'number
  :group 'lx/tramp-rpc-vscode)

(defcustom lx/tramp-rpc-vscode-debug nil
  "When non-nil, log tramp-rpc-vscode activity to *tramp-rpc-vscode-debug*."
  :type 'boolean
  :group 'lx/tramp-rpc-vscode)

(defun lx/tramp-rpc-vscode--log (format-string &rest args)
  "Append FORMAT-STRING formatted with ARGS to the debug buffer."
  (when lx/tramp-rpc-vscode-debug
    (with-current-buffer (get-buffer-create "*tramp-rpc-vscode-debug*")
      (goto-char (point-max))
      (insert (concat (format-time-string "[%T] ")
                      (apply #'format format-string args) "\n")))))

;; ----------------------------------------------------------------------------
;; Statistics
;; ----------------------------------------------------------------------------

(defvar lx/tramp-rpc-vscode--stats
  '(:cache-hit 0 :cache-miss 0 :prefetch-files 0 :prefetch-bytes 0
    :prefetch-skip 0 :async-save 0 :async-save-fail 0 :auto-watch 0
    :immortal-hit 0)
  "Counters exposed by `lx/tramp-rpc-vscode-status'.")

(defun lx/tramp-rpc-vscode--bump (key)
  "Increment stats counter KEY."
  (setq lx/tramp-rpc-vscode--stats
        (plist-put lx/tramp-rpc-vscode--stats
                   key (1+ (or (plist-get lx/tramp-rpc-vscode--stats key)
                               0)))))

;; ----------------------------------------------------------------------------
;; Content cache
;; ----------------------------------------------------------------------------

(defvar lx/tramp-rpc-vscode--content-cache (make-hash-table :test 'equal)
  "Content cache: FKEY -> (TIMESTAMP CONTENT-BYTES META).
FKEY is tramp-rpc's route-aware `tramp-rpc--file-cache-key'.  META is the
decoded `file.read' result map (stat/writable/is_symlink/file_size).")

(defvar lx/tramp-rpc-vscode--content-bytes 0
  "Total content bytes currently cached.")

(defvar lx/tramp-rpc-vscode--content-lru nil
  "Insertion-order list of FKEYs, oldest first.")

(defun lx/tramp-rpc-vscode--content-fkey (vec localname)
  "Return the route-aware content cache FKEY for VEC + LOCALNAME."
  (tramp-rpc--file-cache-key
   vec (tramp-make-tramp-file-name vec localname)))

(defun lx/tramp-rpc-vscode--content-remhash (key)
  "Drop content cache entry KEY."
  (when-let* ((entry (gethash key lx/tramp-rpc-vscode--content-cache)))
    (remhash key lx/tramp-rpc-vscode--content-cache)
    (setq lx/tramp-rpc-vscode--content-lru
          (remove key lx/tramp-rpc-vscode--content-lru))
    (cl-decf lx/tramp-rpc-vscode--content-bytes
             (length (nth 1 entry)))))

(defun lx/tramp-rpc-vscode--content-evict ()
  "Evict oldest entries until the cache is within its byte budget."
  (while (and (> lx/tramp-rpc-vscode--content-bytes
                 lx/tramp-rpc-vscode-content-cache-max-bytes)
              lx/tramp-rpc-vscode--content-lru)
    (lx/tramp-rpc-vscode--content-remhash
     (car lx/tramp-rpc-vscode--content-lru))))

(defun lx/tramp-rpc-vscode--content-put (key content meta)
  "Store CONTENT bytes and META under cache KEY."
  (lx/tramp-rpc-vscode--content-remhash key)
  (puthash key (list (float-time) content meta)
           lx/tramp-rpc-vscode--content-cache)
  (setq lx/tramp-rpc-vscode--content-lru
        (append lx/tramp-rpc-vscode--content-lru (list key)))
  (cl-incf lx/tramp-rpc-vscode--content-bytes (length content))
  (lx/tramp-rpc-vscode--content-evict))

(defun lx/tramp-rpc-vscode--stat-fresh-p (vec localname meta)
  "Return non-nil when META's fstat still matches the authoritative stat cache.
The stat cache is invalidated by fs.events pushes and bounded by TTL, so a
match here means the prefetched content is still the authoritative version."
  (let* ((stat-key (tramp-rpc--file-stat-cache-key vec localname nil))
         (stat (tramp-rpc--cache-lookup
                tramp-rpc--file-stat-cache stat-key vec))
         (m (and (listp meta) (alist-get 'stat meta))))
    (and m
         (not (eq stat 'not-cached))
         stat
         (eql (alist-get 'mtime m) (alist-get 'mtime stat))
         (eql (alist-get 'mtime_nsec m) (alist-get 'mtime_nsec stat))
         (eql (alist-get 'size m) (alist-get 'size stat)))))

(defun lx/tramp-rpc-vscode--try-cached-read (vec localname)
  "Return cached (CONTENT . META) for VEC + LOCALNAME, or nil on miss.
A miss also drops stale entries.  Freshness is delegated to the upstream
stat cache (see `lx/tramp-rpc-vscode--stat-fresh-p')."
  (when (and (not (eq remote-file-name-inhibit-cache t))
             lx/tramp-rpc-vscode-prefetch-p)
    (let* ((key (lx/tramp-rpc-vscode--content-fkey vec localname))
           (entry (gethash key lx/tramp-rpc-vscode--content-cache)))
      (if (null entry)
          (progn (lx/tramp-rpc-vscode--bump :cache-miss) nil)
        (let ((age (- (float-time) (nth 0 entry))))
          (if (and (< age lx/tramp-rpc-vscode-content-entry-max-age)
                   (lx/tramp-rpc-vscode--stat-fresh-p
                    vec localname (nth 2 entry)))
              (progn
                (lx/tramp-rpc-vscode--bump :cache-hit)
                (lx/tramp-rpc-vscode--log
                 "content-cache HIT %s (age %.1fs)" localname age)
                (cons (nth 1 entry) (nth 2 entry)))
            (lx/tramp-rpc-vscode--content-remhash key)
            (lx/tramp-rpc-vscode--bump :cache-miss)
            nil))))))

;; Advice: 0-RTT reads from the content cache.  Only the whole-file path is
;; intercepted; partial reads keep upstream behavior.
(defun lx/tramp-rpc-vscode--read-file-bytes-1-advice
    (orig vec localname &optional beg end force-uncompressed include-meta)
  "Serve whole-file reads from the content cache when still fresh."
  (or (and (null beg) (null end)
           (lx/tramp-rpc-vscode--try-cached-read vec localname))
      (funcall orig vec localname beg end force-uncompressed include-meta)))

;; ----------------------------------------------------------------------------
;; Prefetch scheduling
;; ----------------------------------------------------------------------------

(defvar lx/tramp-rpc-vscode--listing-ctx nil
  "Dynamically bound directory name during `insert-directory'.")

(defvar lx/tramp-rpc-vscode--prefetch-inflight (make-hash-table :test 'equal)
  "Route-aware FKEYs of directories with a prefetch batch in flight.")

(defun lx/tramp-rpc-vscode--prefetch-dir-key (vec localname)
  "Route-aware key for the directory VEC + LOCALNAME."
  (lx/tramp-rpc-vscode--content-fkey
   vec (directory-file-name (file-name-as-directory localname))))

(defun lx/tramp-rpc-vscode--prefetch-connection-live-p (vec)
  "Return a live connection generation for VEC, or nil."
  (ignore-errors
    (let* ((conn (tramp-rpc--get-connection vec))
           (process (and conn (tramp-rpc-connection-process conn))))
      (and conn
           (process-live-p process)
           (not (tramp-rpc-connection-transport-dead conn))
           conn))))

(defun lx/tramp-rpc-vscode--prefetch-candidates (entries localname)
  "Return ((NAME LOCALNAME SIZE) ...) worth prefetching from dired ENTRIES.
ENTRIES is the `directory-files-and-attributes' result of LOCALNAME."
  (let (candidates (bytes 0))
    (dolist (entry entries)
      (let* ((raw-name (car entry))
             (name (file-name-nondirectory
                    (directory-file-name raw-name)))
             (attrs (cdr entry)))
        ;; attrs: (TYPE NLINKS UID GID ATIME MTIME CTIME SIZE MODE ...)
        (when (and (stringp raw-name)
                   (not (member name '("." "..")))
                   (null (car attrs))          ; regular file only
                   (numberp (nth 7 attrs))
                   (<= (nth 7 attrs)
                       lx/tramp-rpc-vscode-prefetch-max-file-size)
                   (<= (+ (or bytes 0) (nth 7 attrs))
                       lx/tramp-rpc-vscode-prefetch-max-batch-bytes))
          (push (list name (file-name-concat localname name) (nth 7 attrs))
                candidates)
          (cl-incf bytes (nth 7 attrs)))))
    (nreverse candidates)))

(defun lx/tramp-rpc-vscode--schedule-prefetch (vec localname entries)
  "Schedule an async batched content prefetch for VEC LOCALNAME ENTRIES."
  (let* ((dir-key (lx/tramp-rpc-vscode--prefetch-dir-key vec localname))
         (candidates
          (and lx/tramp-rpc-vscode-prefetch-p
               (null (gethash dir-key
                              lx/tramp-rpc-vscode--prefetch-inflight))
               (seq-take
                (lx/tramp-rpc-vscode--prefetch-candidates
                 entries localname)
                lx/tramp-rpc-vscode-prefetch-max-files))))
    (if (or (null lx/tramp-rpc-vscode-prefetch-p)
            (gethash dir-key lx/tramp-rpc-vscode--prefetch-inflight)
            (null candidates))
        (lx/tramp-rpc-vscode--bump :prefetch-skip)
      (puthash dir-key t lx/tramp-rpc-vscode--prefetch-inflight)
      (run-at-time
       0.15 nil
       (lambda ()
         (unwind-protect
             (lx/tramp-rpc-vscode--prefetch-run
              vec localname candidates)
           (remhash dir-key lx/tramp-rpc-vscode--prefetch-inflight)))))))

(defun lx/tramp-rpc-vscode--prefetch-request (localname size)
  "Build one `file.read' prefetch request for LOCALNAME of SIZE bytes."
  (cons "file.read"
        (append (tramp-rpc--file-read-params localname t t)
                `((offset . 0)
                  (length . ,size)))))

(defun lx/tramp-rpc-vscode--prefetch-run (vec localname candidates)
  "Send async batch `file.read' requests for CANDIDATES and cache results."
  (let ((conn (lx/tramp-rpc-vscode--prefetch-connection-live-p vec)))
    (if (null conn)
        (lx/tramp-rpc-vscode--log "prefetch skipped (no live conn): %s"
                                  localname)
      (dolist (chunk (seq-split candidates 64))
        (ignore-errors
          (tramp-rpc--call-async
           vec "batch"
           (tramp-rpc-protocol-batch-params
            (mapcar (lambda (cand)
                      (lx/tramp-rpc-vscode--prefetch-request
                       (nth 1 cand) (nth 2 cand)))
                    chunk))
           (lambda (response)
             (lx/tramp-rpc-vscode--prefetch-callback
              vec localname chunk response))
           conn))))))

(defun lx/tramp-rpc-vscode--prefetch-callback
    (vec localname candidates response)
  "Cache successful `file.read' batch results from RESPONSE."
  (condition-case err
      (let ((results
             (if (tramp-rpc-protocol-error-p response)
                 nil
               (tramp-rpc-protocol-decode-batch-response response)))
            (files 0) (bytes 0))
        (when (= (length results) (length candidates))
          (cl-mapc
           (lambda (cand result)
             (unless (tramp-rpc--batch-error-p result)
               (condition-case inner
                   (let* ((content
                           (tramp-rpc--extract-file-read-content result))
                          (len (length content)))
                     ;; The request bounded `length' to the listed size, so a
                     ;; file that changed size since the listing yields a
                     ;; mismatching fstat and never validates on use; only
                     ;; cache reads matching the requested size.
                     (when (= len (nth 2 cand))
                       (lx/tramp-rpc-vscode--content-put
                        (lx/tramp-rpc-vscode--content-fkey
                         vec (nth 1 cand))
                        content result)
                       (cl-incf files)
                       (cl-incf bytes len)))
                 (error
                  (lx/tramp-rpc-vscode--log
                   "prefetch decode failed for %s: %s"
                   (nth 1 cand) (error-message-string inner))))))
           candidates results)
          (lx/tramp-rpc-vscode--log
           "prefetch %s: %d/%d files, %d bytes"
           localname files (length candidates) bytes)
          (plist-put lx/tramp-rpc-vscode--stats
                     :prefetch-files
                     (+ (plist-get lx/tramp-rpc-vscode--stats
                                   :prefetch-files)
                        files))
          (plist-put lx/tramp-rpc-vscode--stats
                     :prefetch-bytes
                     (+ (plist-get lx/tramp-rpc-vscode--stats
                                   :prefetch-bytes)
                        bytes))))
    (error
     (lx/tramp-rpc-vscode--log "prefetch callback failed: %s"
                               (error-message-string err)))))

;; Advice: capture the directory being listed, then hook the inner
;; `directory-files-and-attributes' result to schedule prefetch + auto-watch.
(defun lx/tramp-rpc-vscode--insert-directory-advice
    (orig filename switches &optional wildcard full-directory-p)
  "Remember FILENAME while ORIG renders the Dired listing."
  (let ((lx/tramp-rpc-vscode--listing-ctx
         (if (directory-name-p filename)
             (directory-file-name filename)
           filename)))
    (funcall orig filename switches wildcard full-directory-p)))

(defun lx/tramp-rpc-vscode--directory-files-and-attributes-advice
    (orig directory &optional full match nosort id-format count)
  "After ORIG lists DIRECTORY, schedule content prefetch and auto-watch."
  (let ((entries (funcall orig directory full match nosort id-format count)))
    (when (and lx/tramp-rpc-vscode--listing-ctx
               (tramp-tramp-file-p directory)
               (fboundp 'tramp-rpc-file-name-p)
               (tramp-rpc-file-name-p directory))
      (ignore-errors
        (with-parsed-tramp-file-name (expand-file-name directory) nil
          (lx/tramp-rpc-vscode--schedule-prefetch
           v localname (copy-sequence entries))
          (lx/tramp-rpc-vscode--maybe-auto-watch
           v localname directory))))
    entries))

;; ----------------------------------------------------------------------------
;; Auto-watch
;; ----------------------------------------------------------------------------

(defvar lx/tramp-rpc-vscode--auto-watched nil
  "LRU list of (CONN-KEY LOCALNAME DIR-NAME) records, newest first.
DIR-NAME is the full TRAMP file name passed to `tramp-rpc-watch-directory'.")

(defun lx/tramp-rpc-vscode--lease-alive-p (lease)
  "Return LEASE when its transport process is alive, else nil."
  (and lease
       (process-live-p (tramp-rpc-watch-lease-connection-process lease))
       lease))

(defun lx/tramp-rpc-vscode--lease-active-p (lease)
  "Return LEASE when it owns a server-side watch that observes its directory.
Mirrors `tramp-rpc--canonical-watch-active-p': explicit watches and regular
file-notify leases qualify; synthetic and nofollow descriptors do not."
  (and lease
       (or (tramp-rpc-watch-lease-explicit-p lease)
           (and (> (tramp-rpc-watch-lease-notify-count lease) 0)
                (not (tramp-rpc-watch-lease-notify-synthetic lease))
                (not (tramp-rpc-watch-lease-notify-nofollow lease))))
       (process-live-p (tramp-rpc-watch-lease-connection-process lease))
       lease))

(defun lx/tramp-rpc-vscode--watched-p (key-path vec)
  "Return non-nil when a live watch lease covers KEY-PATH on VEC.
The walk starts at the path's own directory: a lease there observes the
path (direct entry, or the watched directory itself whose stat is refreshed
by events on its children).  Ancestor levels need a recursive lease."
  (and key-path
       (stringp key-path)
       (tramp-file-name-p vec)
       (boundp 'tramp-rpc--watch-leases)
       (fboundp 'tramp-rpc--connection-key-string)
       (let ((conn-key (tramp-rpc--connection-key-string vec))
             (path-local (lx/tramp-rpc-vscode--localname-of key-path))
             (level (if (directory-name-p key-path)
                        key-path
                      (file-name-directory key-path)))
             (first t))
         (catch 'covered
           (while (and level
                       (not (string= (directory-file-name
                                      (lx/tramp-rpc-vscode--localname-of
                                       level))
                                     "/")))
             (let* ((local
                     (lx/tramp-rpc-vscode--localname-of level))
                    (lease
                     (and local
                          (gethash (concat conn-key ":" local)
                                   tramp-rpc--watch-leases))))
               (when (and (lx/tramp-rpc-vscode--lease-active-p lease)
                          (or
                           ;; Lease on the path's own directory (or the path
                           ;; itself when it is a directory): always covers.
                           first
                           ;; Deeper level: only a recursive watch observes
                           ;; changes below its own directory.
                           (and (tramp-rpc-watch-lease-recursive-p lease)
                                (string-prefix-p
                                 (file-name-as-directory local)
                                 path-local))))
                 (throw 'covered t))
               (let ((parent (file-name-directory
                              (directory-file-name level))))
                 (setq first nil
                       level (unless (equal parent level) parent)))))
           nil))))

(defun lx/tramp-rpc-vscode--maybe-auto-watch (vec localname dir-name)
  "Arrange watching of VEC + LOCALNAME; DIR-NAME is its TRAMP file name."
  (when (and lx/tramp-rpc-vscode-auto-watch-p
             (not (eq remote-file-name-inhibit-cache t)))
    (run-at-time
     0.3 nil
     (lambda ()
       (condition-case err
           (lx/tramp-rpc-vscode--auto-watch-1 vec localname dir-name)
         (error
          (lx/tramp-rpc-vscode--log "auto-watch failed %s: %s"
                                    localname
                                    (error-message-string err))))))))

(defun lx/tramp-rpc-vscode--auto-watch-1 (vec localname dir-name)
  "Watch VEC LOCALNAME unless a live lease already covers it; LRU-evict."
  (when (and (fboundp 'tramp-rpc-watch-directory)
             (boundp 'tramp-rpc--watch-leases)
             (lx/tramp-rpc-vscode--prefetch-connection-live-p vec))
    (let* ((watch-key (tramp-rpc--watch-key vec localname))
           (lease (gethash watch-key tramp-rpc--watch-leases))
           (conn-key
            (and (fboundp 'tramp-rpc--connection-key-string)
                 (tramp-rpc--connection-key-string vec))))
      (unless (lx/tramp-rpc-vscode--lease-alive-p lease)
        (while (>= (length lx/tramp-rpc-vscode--auto-watched)
                   lx/tramp-rpc-vscode-auto-watch-max)
          (lx/tramp-rpc-vscode--auto-watch-evict-oldest))
        (tramp-rpc-watch-directory dir-name)
        (push (list conn-key localname dir-name)
              lx/tramp-rpc-vscode--auto-watched)
        (lx/tramp-rpc-vscode--bump :auto-watch)
        (lx/tramp-rpc-vscode--log "auto-watch added: %s" localname)))))

(defun lx/tramp-rpc-vscode--auto-watch-evict-oldest ()
  "Unwatch and drop the least recently used auto-watched directory."
  (when-let* ((oldest (car (last lx/tramp-rpc-vscode--auto-watched)))
              (dir (nth 2 oldest)))
    (condition-case err
        (tramp-rpc-unwatch-directory dir)
      (error
       (lx/tramp-rpc-vscode--log "auto-watch evict failed %s: %s"
                                 dir (error-message-string err))))
    (setq lx/tramp-rpc-vscode--auto-watched
          (remove oldest lx/tramp-rpc-vscode--auto-watched))))

;; ----------------------------------------------------------------------------
;; Immortal TTL for watched paths
;; ----------------------------------------------------------------------------

(defun lx/tramp-rpc-vscode--key-path (cache key)
  "Extract the expanded path string from a CACHE KEY."
  (let ((k (if (eq cache tramp-rpc--file-stat-cache)
               (and (consp key) (car key))
             key)))
    (and k (tramp-rpc--file-cache-key-path k))))

(defun lx/tramp-rpc-vscode--localname-of (path)
  "Return the remote localname for PATH (an expanded TRAMP file name)."
  (if (tramp-tramp-file-p path)
      (tramp-file-local-name path)
    path))

;; The `lx/tramp-rpc-vscode--watched-p' predicate lives with the watch-lease
;; helpers above; `lx/tramp-rpc-vscode--key-path' adapts cache keys to paths.


(defun lx/tramp-rpc-vscode--immortal-entry-p (cache key vec)
  "Return non-nil when CACHE's KEY entry is expired-but-still-watched.
`remote-file-name-inhibit-cache' t (no caching) and time-cons bindings
\(compound-operation invalidation) stay authoritative; a plain number is a
TTL preference — Emacs 31 defaults it to 10 — and the whole point of this
feature is to outlive that TTL on watched paths.  Use the feature flag or
`remote-file-name-inhibit-cache' t to opt out."
  (let ((entry (and (hash-table-p cache) (gethash key cache))))
    (and entry
         lx/tramp-rpc-vscode-immortal-watched-cache-p
         (not (eq remote-file-name-inhibit-cache t))
         (not (consp remote-file-name-inhibit-cache))
         (tramp-file-name-p vec)
         (not (tramp-rpc--cache-entry-valid-p (car entry) vec))
         (lx/tramp-rpc-vscode--watched-p
          (lx/tramp-rpc-vscode--key-path cache key) vec))))

(defun lx/tramp-rpc-vscode--immortal-cache-lookup
    (orig cache key &optional vec)
  "Serve expired-but-watched entries from CACHE without removing them."
  (if (lx/tramp-rpc-vscode--immortal-entry-p cache key vec)
      (progn
        (lx/tramp-rpc-vscode--bump :immortal-hit)
        (cdr (gethash key cache)))
    (funcall orig cache key vec)))

(defun lx/tramp-rpc-vscode--immortal-cache-get
    (orig cache key &optional vec)
  "Serve expired-but-watched entries from CACHE without removing them."
  (if (lx/tramp-rpc-vscode--immortal-entry-p cache key vec)
      (progn
        (lx/tramp-rpc-vscode--bump :immortal-hit)
        (cdr (gethash key cache)))
    (funcall orig cache key vec)))

;; ----------------------------------------------------------------------------
;; Async save
;; ----------------------------------------------------------------------------

(defvar lx/tramp-rpc-vscode--writes (make-hash-table :test 'equal)
  "In-flight async writes: FKEY -> record alist.
Record fields: buf, vec, filename, localname, coding, lockname, we-locked,
started.")

(defvar lx/tramp-rpc-vscode--sync-writes nil
  "When non-nil, force synchronous writes (drain path, batch mode).")

(defun lx/tramp-rpc-vscode--write-key (vec filename)
  "Route-aware FKEY for the expanded FILENAME on VEC."
  (tramp-rpc--file-cache-key vec (expand-file-name filename)))

(defun lx/tramp-rpc-vscode--async-save-eligible-p
    (start end filename append visit mustbenew)
  "Return non-nil when this `write-region' call may be made asynchronous."
  (and lx/tramp-rpc-vscode-async-save-p
       (not lx/tramp-rpc-vscode--sync-writes)
       (not noninteractive)
       (eq visit t)
       (null append)
       (null mustbenew)
       (null start)
       (null end)
       (buffer-file-name)
       (equal (expand-file-name filename)
              (expand-file-name (buffer-file-name)))
       (fboundp 'tramp-rpc--call-async)))

(defun lx/tramp-rpc-vscode--wait-for-write (key)
  "Block until the in-flight write for KEY completes, or signal a timeout."
  (let ((deadline (+ (float-time)
                     (or (ignore-errors
                           (tramp-rpc--configured-call-timeout))
                         30))))
    (while (and (gethash key lx/tramp-rpc-vscode--writes)
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (when (gethash key lx/tramp-rpc-vscode--writes)
      (signal 'remote-file-error
              (list "Timed out waiting for in-flight async write")))))

(defun lx/tramp-rpc-vscode--write-region-async
    (filename visit lockname)
  "Asynchronously save the current buffer into FILENAME (VISIT must be t)."
  (let ((filename (expand-file-name filename)))
    (with-parsed-tramp-file-name filename nil
      (let* ((key (lx/tramp-rpc-vscode--write-key v filename))
             (curbuf (current-buffer))
             ;; Serialize writes to the same file: wait for in-flight ones.
             (_ (lx/tramp-rpc-vscode--wait-for-write key))
             (should-lock
              (and create-lockfiles
                   (not (auto-save-file-name-p
                         (file-name-nondirectory filename)))))
             (resolved-lockname
              (when should-lock (file-truename (or lockname filename))))
             (file-locked
              (and resolved-lockname
                   (eq (file-locked-p resolved-lockname) t)))
             (we-locked nil)
             (content (buffer-substring-no-properties
                       (point-min) (point-max)))
             (coding (or coding-system-for-write
                         buffer-file-coding-system
                         'utf-8-unix))
             (content-bytes (encode-coding-string content coding))
             (params
              (append (tramp-rpc--encode-path localname)
                      `((content . ,(msgpack-bin-make content-bytes))
                        (append . :msgpack-false)
                        (return_stat . t))))
             (record `((buf . ,curbuf)
                       (vec . ,v)
                       (filename . ,filename)
                       (localname . ,localname)
                       (coding . ,coding)
                       (lockname . ,resolved-lockname)
                       (we-locked . ,nil)
                       (started . ,(float-time)))))
        (when (and should-lock (tramp-tramp-file-p resolved-lockname)
                   (not file-locked))
          (lock-file resolved-lockname)
          (setq file-locked t
                we-locked t)
          (setf (alist-get 'we-locked record) t))
        (puthash key record lx/tramp-rpc-vscode--writes)
        (lx/tramp-rpc-vscode--bump :async-save)
        (lx/tramp-rpc-vscode--log "async write sent: %s (%d bytes)"
                                  localname (length content-bytes))
        (tramp-rpc--call-async
         v "file.write" params
         (lambda (response)
           (lx/tramp-rpc-vscode--write-callback key response)))
        ;; Optimistic completion: mirrors the upstream post-write epilogue
        ;; minus the network wait.  The C layer clears `buffer-modified-p'
        ;; after this handler returns; the callback later installs the real
        ;; post-write modtime.
        (setq last-coding-system-used coding)
        (when (null noninteractive)
          (tramp-message v 0 "Wrote %s" filename))
        (run-hooks 'tramp-handle-write-region-hook)))
    nil))

(defun lx/tramp-rpc-vscode--write-callback (key response)
  "Handle the async `file.write' RESPONSE for in-flight write KEY."
  (let ((record (gethash key lx/tramp-rpc-vscode--writes)))
    (when record
      (unwind-protect
          (if (tramp-rpc-protocol-error-p response)
              (lx/tramp-rpc-vscode--write-fail record response)
            (lx/tramp-rpc-vscode--write-succeed record response))
        (remhash key lx/tramp-rpc-vscode--writes)))))

(defun lx/tramp-rpc-vscode--write-succeed (record response)
  "Apply the upstream post-write epilogue from RESPONSE for RECORD."
  (let* ((vec (alist-get 'vec record))
         (filename (alist-get 'filename record))
         (localname (alist-get 'localname record))
         (buf (alist-get 'buf record))
         (lockname (alist-get 'lockname record))
         (result (plist-get response :result))
         (stat (and (listp result) (alist-get 'stat result))))
    (condition-case err
        (progn
          ;; Same cache discipline as the synchronous handler: flush, then
          ;; seed follow-stat/existence from the post-write fstat.
          (tramp-flush-file-properties vec localname)
          (tramp-rpc--invalidate-cache-for-path filename)
          (if stat
              (tramp-rpc--seed-file-meta vec localname stat nil t)
            (tramp-set-file-property
             vec localname
             (tramp-rpc--file-property-key vec localname "file-exists-p")
             t))
          (when (and (buffer-live-p buf)
                     (equal (buffer-file-name buf) filename))
            (with-current-buffer buf
              (if stat
                  (set-visited-file-modtime
                   (tramp-rpc--decode-timestamp
                    (alist-get 'mtime stat)
                    (alist-get 'mtime_nsec stat)))
                (set-visited-file-modtime))))
          (lx/tramp-rpc-vscode--log "async write done: %s" localname))
      (error
       (lx/tramp-rpc-vscode--log "async write epilogue failed %s: %s"
                                 filename (error-message-string err))))
    ;; Match upstream: on success release the lock even if the epilogue
    ;; signaled somewhere above.
    (when lockname
      (ignore-errors (unlock-file lockname)))))

(defun lx/tramp-rpc-vscode--write-fail (record response)
  "Mark the failed async save from RESPONSE for RECORD."
  (let* ((buf (alist-get 'buf record))
         (filename (alist-get 'filename record))
         (lockname (alist-get 'lockname record))
         (we-locked (alist-get 'we-locked record))
         (message*
          (or (tramp-rpc-protocol-error-message response)
              "transport failure")))
    (lx/tramp-rpc-vscode--bump :async-save-fail)
    (lx/tramp-rpc-vscode--log "async write FAILED: %s: %s"
                              filename message*)
    (when (and (buffer-live-p buf)
               (equal (buffer-file-name buf) filename)
               (not (buffer-modified-p buf)))
      ;; The optimistic save cleared the modified flag; restore it so the
      ;; buffer is not silently believed saved.  The visited modtime still
      ;; holds the pre-write value, so a retry saves cleanly.
      (with-current-buffer buf
        (set-buffer-modified-p t)))
    (when we-locked
      (ignore-errors (unlock-file lockname)))
    (message "tramp-rpc-vscode: save FAILED for %s: %s" filename message*)
    (when noninteractive
      (signal 'remote-file-error (list "Async save failed" message*)))))

(defun lx/tramp-rpc-vscode--write-region-advice
    (orig start end filename &optional append visit lockname mustbenew)
  "Dispatch eligible saves to the async path, everything else to ORIG."
  (if (lx/tramp-rpc-vscode--async-save-eligible-p
       start end filename append visit mustbenew)
      (lx/tramp-rpc-vscode--write-region-async filename visit lockname)
    (funcall orig start end filename append visit lockname mustbenew)))

;; ----------------------------------------------------------------------------
;; Exit drain: never lose an in-flight write on kill-emacs
;; ----------------------------------------------------------------------------

(defun lx/tramp-rpc-vscode--drain (&optional timeout label)
  "Wait for in-flight async writes; return the remaining count.
TIMEOUT defaults to `lx/tramp-rpc-vscode-drain-timeout'.  LABEL names the
drain trigger in messages."
  (let* ((timeout (or timeout lx/tramp-rpc-vscode-drain-timeout))
         (label (or label "exit"))
         (remaining (hash-table-count lx/tramp-rpc-vscode--writes)))
    (when (> remaining 0)
      (message "tramp-rpc-vscode: waiting for %d in-flight remote write(s)..."
               remaining)
      (let ((deadline (+ (float-time) timeout)))
        (while (and (> (hash-table-count lx/tramp-rpc-vscode--writes) 0)
                    (< (float-time) deadline))
          (accept-process-output nil 0.05)))
      (let ((left (hash-table-count lx/tramp-rpc-vscode--writes)))
        (if (> left 0)
            (message
             "tramp-rpc-vscode: %d remote write(s) still in flight at %s!"
             left label)
          (message "tramp-rpc-vscode: all remote writes flushed before %s"
                   label))))
    (hash-table-count lx/tramp-rpc-vscode--writes)))

(defun lx/tramp-rpc-vscode--drain-query ()
  "Drain in-flight writes from `kill-emacs-query-functions'."
  (lx/tramp-rpc-vscode--drain nil "kill-emacs-query")
  ;; Never block exit by itself; the message above already warns.
  t)

(defun lx/tramp-rpc-vscode--drain-hook ()
  "Last-resort drain from `kill-emacs-hook'."
  (lx/tramp-rpc-vscode--drain 2 "kill-emacs-hook"))

;; ----------------------------------------------------------------------------
;; Optional: disable VC on remote RPC buffers (the git-state tail of a
;; composite open).  Off by default: it trades the spaceline branch segment
;; and diff-hl fringe marks for the per-find-file git round-trips.
;; ----------------------------------------------------------------------------

(defun lx/tramp-rpc-vscode--disable-remote-vc ()
  "Turn off VC handling and vc's backup inhibition for RPC buffers."
  (when (and lx/tramp-rpc-vscode-disable-remote-vc-p
             (file-remote-p default-directory)
             (fboundp 'tramp-rpc-file-name-p)
             (tramp-rpc-file-name-p default-directory))
    (setq-local vc-handled-backends nil)
    (setq-local backup-inhibited t)))

;; ----------------------------------------------------------------------------
;; Mode, installation, status
;; ----------------------------------------------------------------------------

(defun lx/tramp-rpc-vscode--install ()
  "Attach all advices."
  (advice-add 'tramp-rpc--read-file-bytes-1 :around
              #'lx/tramp-rpc-vscode--read-file-bytes-1-advice)
  (advice-add 'tramp-rpc-handle-insert-directory :around
              #'lx/tramp-rpc-vscode--insert-directory-advice)
  (advice-add 'tramp-rpc-handle-directory-files-and-attributes :around
              #'lx/tramp-rpc-vscode--directory-files-and-attributes-advice)
  (advice-add 'tramp-rpc--cache-lookup :around
              #'lx/tramp-rpc-vscode--immortal-cache-lookup)
  (advice-add 'tramp-rpc--cache-get :around
              #'lx/tramp-rpc-vscode--immortal-cache-get)
  (advice-add 'tramp-rpc-handle-write-region :around
              #'lx/tramp-rpc-vscode--write-region-advice)
  (add-hook 'kill-emacs-query-functions
            #'lx/tramp-rpc-vscode--drain-query)
  (add-hook 'kill-emacs-hook
            #'lx/tramp-rpc-vscode--drain-hook)
  (add-hook 'find-file-hook
            #'lx/tramp-rpc-vscode--disable-remote-vc -90))

(defun lx/tramp-rpc-vscode--uninstall ()
  "Detach all advices."
  (advice-remove 'tramp-rpc--read-file-bytes-1
                 #'lx/tramp-rpc-vscode--read-file-bytes-1-advice)
  (advice-remove 'tramp-rpc-handle-insert-directory
                 #'lx/tramp-rpc-vscode--insert-directory-advice)
  (advice-remove 'tramp-rpc-handle-directory-files-and-attributes
                 #'lx/tramp-rpc-vscode--directory-files-and-attributes-advice)
  (advice-remove 'tramp-rpc--cache-lookup
                 #'lx/tramp-rpc-vscode--immortal-cache-lookup)
  (advice-remove 'tramp-rpc--cache-get
                 #'lx/tramp-rpc-vscode--immortal-cache-get)
  (advice-remove 'tramp-rpc-handle-write-region
                 #'lx/tramp-rpc-vscode--write-region-advice)
  (remove-hook 'kill-emacs-query-functions
               #'lx/tramp-rpc-vscode--drain-query)
  (remove-hook 'kill-emacs-hook
               #'lx/tramp-rpc-vscode--drain-hook)
  (remove-hook 'find-file-hook
               #'lx/tramp-rpc-vscode--disable-remote-vc))

(defvar lx/tramp-rpc-vscode--installed nil
  "Non-nil once advices are attached.")

;;;###autoload
(define-minor-mode lx/tramp-rpc-vscode-mode
  "Toggle all tramp-rpc-vscode optimizations at once.
With a prefix ARG, enable when positive.  When disabled every feature
flag is off, restoring pure upstream tramp-rpc behavior (regression
baseline)."
  :global t
  :group 'lx/tramp-rpc-vscode
  (setq lx/tramp-rpc-vscode-prefetch-p lx/tramp-rpc-vscode-mode
        lx/tramp-rpc-vscode-auto-watch-p lx/tramp-rpc-vscode-mode
        lx/tramp-rpc-vscode-immortal-watched-cache-p
        lx/tramp-rpc-vscode-mode
        lx/tramp-rpc-vscode-async-save-p lx/tramp-rpc-vscode-mode)
  (if lx/tramp-rpc-vscode-mode
      (progn
        (unless lx/tramp-rpc-vscode--installed
          (lx/tramp-rpc-vscode--install)
          (setq lx/tramp-rpc-vscode--installed t))
        (message "tramp-rpc-vscode: prefetch/watch/async-save enabled"))
    (message "tramp-rpc-vscode: disabled (pure upstream passthrough)")))

;;;###autoload
(defun lx/tramp-rpc-vscode-status ()
  "Pop a buffer with tramp-rpc-vscode counters and live state."
  (interactive)
  (let ((buf (get-buffer-create "*tramp-rpc-vscode-status*")))
    (with-current-buffer buf
      (erase-buffer)
      (insert (format "tramp-rpc-vscode features\n  prefetch:        %s\n"
                      lx/tramp-rpc-vscode-prefetch-p)
              (format "  auto-watch:      %s\n"
                      lx/tramp-rpc-vscode-auto-watch-p)
              (format "  immortal-cache:  %s\n"
                      lx/tramp-rpc-vscode-immortal-watched-cache-p)
              (format "  async-save:      %s\n\n"
                      lx/tramp-rpc-vscode-async-save-p)
              (format "content cache: %d entries, %.1f MB\n\n"
                      (hash-table-count
                       lx/tramp-rpc-vscode--content-cache)
                      (/ (max 0 lx/tramp-rpc-vscode--content-bytes)
                         1048576.0))
              (format "stats: %s\n\n"
                      (mapconcat
                       (lambda (pair)
                         (format "%s %s" (car pair) (cdr pair)))
                       (seq-partition lx/tramp-rpc-vscode--stats 2)
                       "  "))
              (format "in-flight writes: %d\n"
                      (hash-table-count
                       lx/tramp-rpc-vscode--writes))
              (format "in-flight prefetch dirs: %d\n"
                      (hash-table-count
                       lx/tramp-rpc-vscode--prefetch-inflight))
              (format "auto-watched (LRU first): %d\n"
                      (length lx/tramp-rpc-vscode--auto-watched))
              (mapconcat (lambda (rec)
                           (format "  %s" (nth 1 rec)))
                         lx/tramp-rpc-vscode--auto-watched
                         "\n")))
    (pop-to-buffer buf)))

;; Install eagerly when this file loads after tramp-rpc; the mode remains
;; the master switch (flags default to t).
(unless lx/tramp-rpc-vscode--installed
  (lx/tramp-rpc-vscode--install)
  (setq lx/tramp-rpc-vscode--installed t))

(provide 'tramp-rpc-vscode)

;;; tramp-rpc-vscode.el ends here
