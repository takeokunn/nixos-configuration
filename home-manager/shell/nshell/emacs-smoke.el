;;; -*- lexical-binding: t; -*-
(require 'shell)
(setq explicit-shell-file-name (getenv "NSHELL_SMOKE_SHELL"))
(setenv "XDG_DATA_HOME" (getenv "NSHELL_SMOKE_DATA"))

(defun nshell-smoke-wait (buffer process marker)
  (let ((remaining 100))
    (while (and (> remaining 0)
                (process-live-p process)
                (not (with-current-buffer buffer
                       (save-excursion
                         (goto-char (point-min))
                         (search-forward marker nil t)))))
      (accept-process-output process 0.1)
      (setq remaining (1- remaining)))
    (unless (with-current-buffer buffer
              (save-excursion
                (goto-char (point-min))
                (search-forward marker nil t)))
      (error "nshell did not respond in %s" (buffer-name buffer)))))

(let* ((buffer (get-buffer-create "*nshell-smoke-shell*"))
       (process (progn (shell buffer) (get-buffer-process buffer))))
  (unwind-protect
      (progn
        (unless (process-live-p process) (error "shell-mode did not start nshell"))
        (process-send-string process "printf 'EMACS_%s\\n' SHELL_READY\n")
        (nshell-smoke-wait buffer process "EMACS_SHELL_READY"))
    (when (process-live-p process) (delete-process process))
    (kill-buffer buffer)))

(if (require 'vterm nil t)
    (let* ((vterm-shell (getenv "NSHELL_SMOKE_SHELL"))
           (buffer (vterm "*nshell-smoke-vterm*"))
           (process (get-buffer-process buffer)))
      (unwind-protect
          (progn
            (unless (process-live-p process) (error "vterm did not start nshell"))
            (with-current-buffer buffer
              (vterm-send-string "printf 'EMACS_%s\\n' VTERM_READY")
              (vterm-send-return))
            (nshell-smoke-wait buffer process "EMACS_VTERM_READY"))
        (when (process-live-p process) (delete-process process))
        (when (buffer-live-p buffer) (kill-buffer buffer))))
  (princ "nshell-host-smoke: vterm is unavailable in batch Emacs; skipped\n"))
