;; -*- lexical-binding: t; -*-

;; `savehist' cannot merge `savehist-additional-variables' (see the FIXME in
;; savehist.el), and it silently omits an additional variable when
;; `savehist-printable' returns nil.  Emacs string objects can be mutated in
;; place with text properties (e.g. `org-rich-yank' adds a buffer object to
;; strings on the kill ring); if such a string is shared with
;; `helm-dired-history-variable', printing that variable fails and savehist
;; drops it entirely.  Persist the history defensively:
;; - strip text properties from entries before storing/saving;
;; - register the variable in `savehist-additional-variables' here instead of
;;   relying on the tail of `dotspacemacs/user-config' being reached;
;; - merge memory, savehist-file and a dedicated backup file at startup and
;;   before every save, dropping directories that no longer exist;
;; - keep the backup file updated so history survives a session that
;;   overwrites or drops the field from savehist-file.

(defun lx/savehist--helm-dired-history-backup-file ()
  (expand-file-name "helm-dired-history.eld"
                    (file-name-directory savehist-file)))

(defun lx/savehist--helm-dired-history-normalize (value)
  "Strip text properties from entries of VALUE and remove duplicates."
  (when (listp value)
    (delete-dups
     (mapcar (lambda (dir)
               (if (stringp dir)
                   (substring-no-properties dir)
                 dir))
             value))))

(defun lx/savehist--helm-dired-history-alive-p (dir)
  (or (file-remote-p dir)
      ;; Syntactic check for TRAMP-like /rpc:host: paths in case the file name
      ;; handler is not loaded; avoids triggering a connection attempt.
      (and (stringp dir) (string-match-p "\\`/[^/:]+:" dir))
      (file-directory-p dir)))

(defun lx/savehist--read-helm-dired-history (file)
  "Return the `helm-dired-history-variable' value stored in FILE, if any."
  (when (and (stringp file) (file-readable-p file))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (let (form val)
        (condition-case nil
            (while (setq form (read (current-buffer)))
              (when (and (eq (car-safe form) 'setq)
                         (eq (car-safe (cdr form)) 'helm-dired-history-variable))
                (setq val (car (cddr form)))))
          (error nil))
        (when (eq (car-safe val) 'quote) (setq val (cadr val)))
        (and (listp val) val)))))

(defun lx/savehist--write-helm-dired-history-backup (value)
  (when (and value (listp value))
    (let* ((file (lx/savehist--helm-dired-history-backup-file))
           (tmp (concat file ".tmp"))
           (print-circle nil)
           (print-quoted t))
      (with-temp-file tmp
        (prin1 (list 'setq 'helm-dired-history-variable (list 'quote value))
               (current-buffer))
        (insert "\n"))
      (rename-file tmp file t))))

(defun lx/savehist-merge-helm-dired-history ()
  "Merge persisted dired histories into memory and refresh the backup file.
Runs from `after-init-hook' and `savehist-save-hook'."
  (when (boundp 'savehist-file)
    (let* ((mem (lx/savehist--helm-dired-history-normalize
                 (and (boundp 'helm-dired-history-variable)
                      helm-dired-history-variable)))
           (disk (lx/savehist--helm-dired-history-normalize
                  (lx/savehist--read-helm-dired-history savehist-file)))
           (backup (lx/savehist--helm-dired-history-normalize
                    (lx/savehist--read-helm-dired-history
                     (lx/savehist--helm-dired-history-backup-file))))
           (merged (delete-dups
                    (append
                     mem
                     (seq-filter
                      #'lx/savehist--helm-dired-history-alive-p
                      (seq-difference disk mem #'equal))
                     (seq-filter
                      #'lx/savehist--helm-dired-history-alive-p
                      (seq-difference backup
                                      (append mem disk)
                                      #'equal))))))
      (when merged
        (setq helm-dired-history-variable merged)
        (lx/savehist--write-helm-dired-history-backup merged)))))

(defun lx/savehist--helm-dired-history-update-filter (args)
  "Strip text properties from DIR before `helm-dired-history--update'."
  (if (and args (stringp (car args)))
      (cons (substring-no-properties (car args)) (cdr args))
    args))

(with-eval-after-load 'savehist
  (add-to-list 'savehist-additional-variables 'helm-dired-history-variable)
  (add-hook 'after-init-hook #'lx/savehist-merge-helm-dired-history)
  (add-hook 'savehist-save-hook #'lx/savehist-merge-helm-dired-history))

(with-eval-after-load 'helm-dired-history
  (advice-add 'helm-dired-history--update :filter-args
              #'lx/savehist--helm-dired-history-update-filter))
