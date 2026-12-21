(let* ((config-home (or (uiop:getenv "XDG_CONFIG_HOME")
                        (format nil "~a/.config" (uiop:getenv "HOME"))))
       (private (format nil "~a/nshell/private.lisp" config-home)))
  (when (probe-file private) (source ,private)))
