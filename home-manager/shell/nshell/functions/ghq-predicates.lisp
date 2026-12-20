(defcmd __fzf_ghq_bare_p (repo)
  (let ((git-entry (concatenate 'string repo "/.git")))
    (if (or (test -e ,git-entry) (^test -L ,git-entry))
        (false)
        (true))))

(defcmd __fzf_ghq_jj_workspace_p (path)
  (test -f ,(concatenate 'string path "/.jj/repo")))
