(defun ghq-merged-parents-p (repo base parents)
  (if (null parents)
      t
      (let ((outside (ghq-optional-output
                       (list "jj" "-R" repo "--ignore-working-copy" "log" "--no-graph"
                             "-r" (format nil "~a ~~ ::~a" (first parents) base) "-T" "commit_id"))))
        (and outside (zerop (length outside))
             (ghq-merged-parents-p repo base (rest parents))))))

(defun ghq-clean-signal (repo base path now)
  (when (uiop:file-exists-p (concatenate 'string path "/.jj/repo"))
    (let* ((fields (ghq-optional-output
                     (list "jj" "-R" path "log" "--no-graph" "-r" "@" "-T"
                           "if(empty, parents.map(|c| c.commit_id()).join(\" \")) ++ \"\\t\" ++ committer.timestamp().format(\"%s\")")))
           (tab (position #\Tab fields))
           (parents (and tab (remove "" (uiop:split-string (subseq fields 0 tab) :separator '(#\Space))
                                     :test #'string=)))
           (timestamp (and tab (parse-integer (subseq fields (1+ tab)) :junk-allowed t)))
           (merged (and parents (ghq-merged-parents-p repo base parents)))
           (idle (and timestamp (> (- now timestamp) 259200))))
      (cond ((and merged idle) "merged,idle")
            (merged "merged")
            (idle "idle")))))

(defun ghq-clean-paths (repo own now base paths candidates)
  (if (null paths)
      (nreverse candidates)
      (let ((signal (unless (or (zerop (length (first paths))) (string= (first paths) own))
                      (ghq-clean-signal repo base (first paths) now))))
        (ghq-clean-paths repo own now base (rest paths)
                         (if signal (cons (cons signal (first paths)) candidates) candidates)))))

(defun ghq-clean-repo (repo own now)
  (unless (or (ghq-path-exists-p (concatenate 'string repo "/.git"))
              (not (probe-file (concatenate 'string repo "/.jj"))))
    (ghq-refresh-store repo)
    (let* ((ref (ghq-default-ref repo))
           (base (and ref (ghq-command-output
                            (list "jj" "-R" repo "--ignore-working-copy" "log" "--no-graph"
                                  "-r" ref "-T" "commit_id ++ \"\\n\"")))))
      (when (and base (plusp (length base)) (not (cl:find #\Newline base)))
        (ghq-clean-paths repo own now base
                         (uiop:split-string (ghq-workspace-list repo) :separator '(#\Newline)) nil)))))

(defun ghq-clean-repo-safe (repo own now)
  (handler-case (ghq-clean-repo repo own now)
    (error (condition)
      (format *error-output* "worktree_clean: ~a; skipping '~a'~%" condition repo)
      nil)))

(defun ghq-clean-repos (repos own now)
  (when repos
    (append (unless (zerop (length (first repos)))
              (ghq-clean-repo-safe (first repos) own now))
            (ghq-clean-repos (rest repos) own now))))

(defun ghq-clean-candidates (own now)
  (ghq-clean-repos (uiop:split-string (ghq-command-output (list "ghq" "list" "--full-path"))
                                     :separator '(#\Newline))
                   own now))

(defun ghq-clean-one (line)
  (let ((tab (position #\Tab line)))
    (when tab
      (handler-case (progn (ghq-remove-workspace (subseq line (1+ tab)) nil) t)
        (error (condition) (format *error-output* "worktree_clean: ~a~%" condition) nil)))))

(defun ghq-clean-selected (lines removed skipped)
  (if (null lines)
      (format *error-output* "worktree_clean: removed ~d, skipped ~d~%" removed skipped)
      (if (ghq-clean-one (first lines))
          (ghq-clean-selected (rest lines) (1+ removed) skipped)
          (ghq-clean-selected (rest lines) removed (1+ skipped)))))

(defun ghq-clean-lines (candidates)
  (if candidates
      (format nil "~a~c~a~%~a" (caar candidates) #\Tab (cdar candidates)
              (ghq-clean-lines (rest candidates)))
      ""))

(defun ghq-clean-pick (candidates)
  (if (null candidates)
      (format *error-output* "worktree_clean: no stale worktrees found~%")
      (let ((selected (ghq-pick (ghq-clean-lines candidates)
                                (list "--multi" "--delimiter" (cl:string #\Tab) "--with-nth" "1,2"
                                      "--preview" "eza --tree --level=2 --color=always {2} 2>/dev/null"
                                      "--prompt" "stale worktree(s) to remove> "))))
        (when selected (ghq-clean-selected (uiop:split-string selected :separator '(#\Newline)) 0 0)))))

(defun ghq-clean-workspaces ()
  (let* ((own (string-trim '(#\Newline #\Return)
                           (uiop:run-program (list "jj" "workspace" "root")
                                             :output :string :error-output :interactive
                                             :ignore-error-status t)))
         (now (parse-integer (ghq-command-output (list "date" "+%s")))))
    (ghq-clean-pick (ghq-clean-candidates own now))))

(defcmd worktree_clean ()
  (let ((problem (handler-case (progn (ghq-clean-workspaces) nil)
                   (error (condition) (princ-to-string condition)))))
    (if problem
        (progn (format *error-output* "worktree_clean: ~a~%" problem) (false))
        (true))))
