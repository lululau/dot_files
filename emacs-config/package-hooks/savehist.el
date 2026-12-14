;; -*- lexical-binding: t; -*-

;; `savehist' cannot merge `savehist-additional-variables' (see the FIXME in
;; savehist.el), so an Emacs session started when the shared history file was
;; small will overwrite entries recorded by later sessions (last writer wins).
;; Before each save, union the on-disk dired history back into memory, keeping
;; only entries that still exist (or are remote) so deleted directories do not
;; accumulate.
(defun lx/savehist--helm-dired-history-alive-p (dir)
  (or (file-remote-p dir)
      ;; Syntactic check for TRAMP-like /rpc:host: paths in case the file name
      ;; handler is not loaded; avoids triggering a connection attempt.
      (and (stringp dir) (string-match-p "\\`/[^/:]+:" dir))
      (file-directory-p dir)))

(defun lx/savehist-merge-helm-dired-history ()
  "Merge the on-disk `helm-dired-history-variable' into the in-memory value.
Runs from `savehist-save-hook', before the additional variables are written."
  (when (and (boundp 'helm-dired-history-variable)
             (listp helm-dired-history-variable)
             (boundp 'savehist-file)
             (file-readable-p savehist-file))
    (with-temp-buffer
      (insert-file-contents savehist-file)
      (goto-char (point-min))
      (let (form disk)
        (condition-case nil
            (while (setq form (read (current-buffer)))
              (when (and (eq (car-safe form) 'setq)
                         (eq (car-safe (cdr form)) 'helm-dired-history-variable))
                (setq disk (car (cddr form)))))
          (end-of-file nil))
        (when (eq (car-safe disk) 'quote) (setq disk (cadr disk)))
        (when (and (listp disk)
                   (> (length disk) (length helm-dired-history-variable)))
          (setq helm-dired-history-variable
                (delete-dups
                 (append helm-dired-history-variable
                         (seq-filter #'lx/savehist--helm-dired-history-alive-p
                                     disk)))))))))

(with-eval-after-load 'savehist
  (add-hook 'savehist-save-hook #'lx/savehist-merge-helm-dired-history))
