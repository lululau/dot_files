;; -*- lexical-binding: t; -*-

(require 'subr-x)

;; Copy file paths as shown, without resolving symlink components.
;;
;; Upstream `spacemacs--file-path' ends with `file-truename', so a path
;; like ~/cascode/foo (where ~/cascode -> /Volumes/pv/dc/cascode) is
;; copied as /Volumes/pv/dc/cascode/foo.  The helper feeds
;; `spacemacs/copy-file-path', `spacemacs/copy-file-path-with-line',
;; `spacemacs/copy-file-path-with-line-column' and
;; `spacemacs/copy-file-name', so overriding it keeps all of them
;; consistent with the Dired/Helm copy-path commands, which use
;; `expand-file-name' (see package-hooks/dired-mode.el and
;; package-hooks/helm-files.el).
;;
;; `advice-add' works even though this file loads in `dotspacemacs/user-init'
;; (before the spacemacs-defaults layer defines the helper); nadvice keeps
;; the advice across the later `defun'.
(advice-add 'spacemacs--file-path :override
            #'(lambda ()
                "Return the current buffer's file path, keeping symlinks."
                (when-let* ((file-path (if (eq major-mode 'dired-mode)
                                           (car (dired-get-marked-files))
                                         (buffer-file-name))))
                  (expand-file-name file-path))))
