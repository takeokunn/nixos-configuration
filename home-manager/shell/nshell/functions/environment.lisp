(export "TMPDIR=/tmp")
(export "FZF_CTRL_R_COMMAND=")
(export ,(format nil "EMACS_SOCKET_NAME=~a"
                 (if (uiop:os-macosx-p)
                     (format nil "/tmp/emacs~a/server" (sb-posix:getuid))
                     (format nil "~a/emacs/server" (or (uiop:getenv "XDG_RUNTIME_DIR") "")))))

(let ((path (or (uiop:getenv "PATH") "")))
  (dolist (directory (list (format nil "/etc/profiles/per-user/~a/bin" (or (uiop:getenv "USER") ""))
                           "/run/current-system/sw/bin"))
    (when (and (probe-file directory)
               (not (member directory (uiop:split-string path :separator '(#\:)) :test #'string=)))
      (setf path (concatenate 'string directory ":" path))))
  (export ,(concatenate 'string "PATH=" path)))

(let* ((result (multiple-value-list
                 (uiop:run-program '("gpgconf" "--list-dirs" "agent-ssh-socket")
                                   :output :string :error-output nil :ignore-error-status t)))
       (socket (string-trim '(#\Newline #\Return) (first result))))
  (when (and (eql (third result) 0) (uiop:string-prefix-p "/" socket))
    (sb-posix:setenv "SSH_AUTH_SOCK" socket 1)
    (export ,(concatenate 'string "SSH_AUTH_SOCK=" socket))))

(abbr -a cat bat)
(progn
  (abbr -a eza "eza --git")
  (abbr -a ls "eza --git")
  (abbr -a ll "eza -la --git")
  (abbr -a la "eza -a --git")
  (abbr -a lt "eza --tree --git")
  (abbr -a lla "eza -la --git"))
(abbr -a cdd "cd ~/Desktop")
(abbr -a make "make -j8")
(abbr -a magit "emacsclient -nw --alternate-editor='' -e '(magit-status)'")
