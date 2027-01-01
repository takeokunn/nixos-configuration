(defun just-recipe-names (process)
  (unwind-protect
       (let ((names (read-line (sb-ext:process-output process) nil "")))
         (sb-ext:process-wait process)
         (when (zerop (sb-ext:process-exit-code process))
           (remove "" (uiop:split-string names) :test #'string=)))
    (sb-ext:process-close process)))

(defun project-completion-targets (directory source)
  (if (eq source :recipe)
      (just-recipe-names
       (sb-ext:run-program
        "@coreutils@/bin/timeout"
        (list "1" "@coreutils@/bin/env" "-i" "@just@/bin/just"
              "--no-dotenv" "--color" "never" "--summary")
        :directory (uiop:ensure-directory-pathname directory)
        :input nil :output :stream :error nil :wait nil))
      (nshell.presentation::%seed-project-targets directory source)))

(setf nshell.domain.completion::*project-target-lister* (function project-completion-targets))
