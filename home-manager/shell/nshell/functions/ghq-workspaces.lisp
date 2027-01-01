(defcmd __fzf_ghq_worktree_paths (repo)
  (if (test -d ,(concatenate 'string repo "/.jj"))
      (^jj -R ,repo --ignore-working-copy workspace list -T "if(name != \"default\", root ++ \"\\n\")")
      (true)))

(defcmd __fzf_ghq_jj_refresh (repo prefix)
  (let ((remotes (run (^jj -R ,repo --ignore-working-copy git remote list))))
    (when (and (zerop (getf remotes :status))
               (some (lambda (line) (uiop:string-prefix-p "origin " line))
                     (uiop:split-string (getf remotes :stdout) :separator '(#\Newline))))
      (let ((fetch (run (^jj -R ,repo git fetch --remote origin --branch "glob:*"))))
        (unless (zerop (getf fetch :status))
          (format *error-output* "~a: fetch of origin failed (~a); using existing local refs~%"
                  prefix (getf fetch :stderr)))))
    (let ((import-result (run (^jj -R ,repo git import))))
      (if (zerop (getf import-result :status))
          (true)
          (progn
            (format *error-output* "~a: jj git import failed (~a)~%"
                    prefix (getf import-result :stderr))
            (false))))))

(defun ghq-find-ref (repo candidates)
  (when candidates
    (if (plusp (length (uiop:run-program
                         (list "jj" "-R" repo "--ignore-working-copy" "log" "--no-graph"
                               "-r" (format nil "present(~a)" (first candidates)) "-T" "commit_id")
                         :output :string :error-output :interactive :ignore-error-status t)))
        (first candidates)
        (ghq-find-ref repo (rest candidates)))))

(defun ghq-default-ref (repo)
  (or (ghq-find-ref repo '("main@origin" "master@origin" "trunk@origin"))
      (let ((head (string-trim '(#\Space #\Tab #\Newline #\Return)
                               (uiop:run-program
                                 (list "git" "-C" repo "symbolic-ref" "--quiet" "--short" "HEAD")
                                 :output :string :error-output :interactive
                                 :ignore-error-status t))))
        (when (plusp (length head))
          (ghq-find-ref repo (list head))))))

(defcmd __fzf_ghq_resolve_default_ref (repo)
  (let ((selected (ghq-default-ref repo)))
    (if selected (echo ,selected) (false))))

(defun ghq-init-store (repo)
  (let* ((scratch (string-trim '(#\Newline #\Return)
                               (uiop:run-program
                                 (list "mktemp" "-d" (concatenate 'string repo "/.jj-init.XXXXXX"))
                                 :output :string :error-output :interactive)))
         (store (concatenate 'string repo "/.jj"))
         (moved nil)
         (complete nil))
    (unwind-protect
         (progn
           (uiop:run-program (list "jj" "git" "init" "--git-repo" repo scratch)
                             :output :string :error-output :interactive)
           (uiop:run-program (list "jj" "-R" scratch "sparse" "set" "--clear")
                             :output :string :error-output :interactive)
           (when (probe-file store)
             (error "concurrent jj init in '~a'" repo))
           (rename-file (concatenate 'string scratch "/.jj") store)
           (setf moved t)
           (with-open-file (stream (concatenate 'string store "/repo/store/git_target")
                                   :direction :output :if-exists :supersede)
             (write-string "../../.." stream))
           (uiop:run-program (list "jj" "-R" repo "--ignore-working-copy" "workspace" "list")
                             :output :string :error-output :interactive)
           (setf complete t))
      (uiop:delete-directory-tree (uiop:ensure-directory-pathname scratch) :validate t)
      (when (and moved (not complete))
        (uiop:delete-directory-tree (uiop:ensure-directory-pathname store) :validate t)))))

(defcmd __fzf_ghq_init_jj (repo)
  (cond
    ((zerop (length repo))
     (format *error-output* "fzf_ghq: no repository given~%")
     (false))
    ((test -e ,(concatenate 'string repo "/.jj")) (true))
    ((not (__fzf_ghq_bare_p ,repo))
     (format *error-output* "fzf_ghq: '~a' is not a bare repository~%" repo)
     (false))
    (t
     (let ((problem (handler-case (progn (ghq-init-store repo) nil)
                      (error (condition) (princ-to-string condition)))))
       (if problem
           (progn (format *error-output* "fzf_ghq: ~a~%" problem) (false))
           (true))))))

