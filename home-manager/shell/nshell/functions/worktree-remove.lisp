(defun ghq-remove-workspace (path force)
  (unless (uiop:file-exists-p (concatenate 'string path "/.jj/repo"))
    (error "'~a' is not a secondary jj workspace" path))
  (let ((empty (ghq-command-output (list "jj" "-R" path "log" "--no-graph" "-r" "@" "-T" "empty"))))
    (unless (or (string= empty "true") (equal force "force"))
      (error "'~a' has changes in its working-copy commit; use --force to remove it anyway" path)))
  (ghq-command-output (list "jj" "-R" path "workspace" "forget"))
  (uiop:delete-directory-tree (uiop:ensure-directory-pathname path) :validate t)
  nil)

(defcmd __fzf_ghq_remove_jj_workspace (path &optional force)
  (let ((problem (handler-case (ghq-remove-workspace path force)
                   (error (condition) (princ-to-string condition)))))
    (if problem (progn (echo ,problem) (false)) (true))))

(defcmd worktree_rm (&rest args)
  (let ((root (or (ghq-optional-output (list "jj" "workspace" "root")) "")))
    (if (and (plusp (length root)) (__fzf_ghq_jj_workspace_p ,root))
        (let ((repo (or (ghq-optional-output (list "jj" "workspace" "root" "--name" "default")) "")))
          (if (zerop (length repo))
              (progn
                (format *error-output* "worktree_rm: cannot find the default workspace~%")
                (false))
              (let ((problem (handler-case
                                 (ghq-remove-workspace root
                                                       (if (or (member "-f" args :test #'string=)
                                                               (member "--force" args :test #'string=))
                                                           "force" ""))
                               (error (condition) (princ-to-string condition)))))
                (if problem
                    (progn (format *error-output* "worktree_rm: ~a~%" problem) (false))
                    (progn
                      (format *error-output* "worktree_rm: removed jj workspace ~a~%" root)
                      (cd ,repo))))))
        (progn (format *error-output* "worktree_rm: not inside a jj workspace~%") (false)))))
