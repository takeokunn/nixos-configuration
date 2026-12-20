(defun ghq-command-output (arguments)
  (string-trim '(#\Newline #\Return)
               (uiop:run-program arguments :output :string :error-output :interactive)))

(defun ghq-optional-output (arguments)
  (handler-case
      (string-trim '(#\Newline #\Return)
                   (uiop:run-program arguments :output :string :error-output nil))
    (error () nil)))

(defun ghq-origin-p (lines)
  (and lines (or (uiop:string-prefix-p "origin " (first lines))
                 (ghq-origin-p (rest lines)))))

(defun ghq-fetch-origin (repo)
  (unless (zerop (nth-value 2
                   (uiop:run-program (list "jj" "-R" repo "git" "fetch" "--remote" "origin" "--branch" "glob:*")
                                     :output :string :error-output :interactive :ignore-error-status t)))
    (format *error-output* "fzf_ghq: fetch of origin failed; using existing local refs~%")))

(defun ghq-refresh-store (repo)
  (when (ghq-origin-p
          (uiop:split-string
            (or (ghq-optional-output (list "jj" "-R" repo "--ignore-working-copy" "git" "remote" "list")) "")
            :separator '(#\Newline)))
    (ghq-fetch-origin repo))
  (ghq-command-output (list "jj" "-R" repo "git" "import")))

(defun ghq-unique-workspace-name (directory base)
  (loop for suffix from 1
        for name = (if (= suffix 1) base (format nil "~a-~d" base suffix))
        unless (probe-file (concatenate 'string directory "/" name))
          return name))

(defun ghq-path-exists-p (path)
  (or (probe-file path)
      (zerop (nth-value 2 (uiop:run-program (list "test" "-L" path)
                                           :output :interactive :error-output :interactive
                                           :ignore-error-status t)))))

(defun ghq-program-exists-p (name)
  (zerop (nth-value 2 (uiop:run-program (list "which" name)
                                        :output :string :error-output nil
                                        :ignore-error-status t))))

(defun ghq-allow-direnv (target)
  (unless (zerop (nth-value 2 (uiop:run-program (list "direnv" "allow" target)
                                                 :output :interactive :error-output :interactive
                                                 :ignore-error-status t)))
    (format *error-output* "fzf_ghq: direnv allow failed for '~a'~%" target)))

(defun ghq-copy-state-file (state target name)
  (let ((source (concatenate 'string state "/" name))
        (destination (concatenate 'string target "/" name)))
    (cond
      ((ghq-path-exists-p destination)
       (format *error-output* "fzf_ghq: ~a is provided by the checkout; leaving it un-copied~%" name))
      ((uiop:file-exists-p source)
       (uiop:run-program (list "cp" "-n" source destination) :output :interactive :error-output :interactive)
       (when (and (string= name ".envrc") (ghq-program-exists-p "direnv"))
         (ghq-allow-direnv target))))))

(defun ghq-copy-mcp (repo target)
  (unless (zerop (nth-value 2 (uiop:run-program (list "copy-local-mcp-servers" repo target)
                                                :output nil :error-output :interactive
                                                :ignore-error-status t)))
    (format *error-output* "fzf_ghq: local MCP servers were not fully copied to '~a'~%" target)))

(defun ghq-prepare-state (repo target)
  (let* ((state (concatenate 'string repo "/.state"))
         (source (concatenate 'string state "/.claude"))
         (destination (concatenate 'string target "/.claude")))
    (ensure-directories-exist (concatenate 'string source "/"))
    (if (ghq-path-exists-p destination)
        (format *error-output* "fzf_ghq: .claude is provided by the checkout; leaving it unlinked~%")
        (uiop:run-program (list "ln" "-s" source destination) :output :interactive :error-output :interactive))
    (ghq-copy-state-file state target ".envrc")
    (ghq-copy-state-file state target ".env")
    (if (ghq-program-exists-p "copy-local-mcp-servers")
        (ghq-copy-mcp repo target)
        (format *error-output* "fzf_ghq: copy-local-mcp-servers not found~%"))))

(defun ghq-prepare-state-safe (repo target)
  (handler-case (ghq-prepare-state repo target)
    (error (condition) (format *error-output* "fzf_ghq: state preparation failed: ~a~%" condition))))

(defun ghq-create-workspace (repo base-ref naming-mode)
  (let* ((repo-path (if (and repo (plusp (length repo)))
                        repo
                        (ghq-command-output (list "jj" "workspace" "root" "--name" "default"))))
         (store (concatenate 'string repo-path "/.jj")))
    (unless (probe-file store)
      (if (or (ghq-path-exists-p (concatenate 'string repo-path "/.git"))
              (not (probe-file repo-path)))
          (error "'~a' has no jj repository" repo-path)
          (ghq-init-store repo-path)))
    (if (and base-ref (plusp (length base-ref)))
        (ghq-command-output (list "jj" "-R" repo-path "git" "import"))
        (setf base-ref (progn (ghq-refresh-store repo-path) (ghq-default-ref repo-path))))
    (unless base-ref (error "cannot resolve a base ref in '~a'" repo-path))
    (let* ((commits (remove "" (uiop:split-string
                                (ghq-command-output
                                  (list "jj" "-R" repo-path "--ignore-working-copy" "log" "--no-graph"
                                        "-r" base-ref "-T" "commit_id ++ \"\\n\""))
                                :separator '(#\Newline))
                            :test #'string=))
           (commit (if (= (length commits) 1)
                       (first commits)
                       (error "base ref '~a' does not resolve to exactly one commit" base-ref)))
           (timestamp (ghq-command-output (list "date" "+%Y%m%dT%H%M%S")))
           (branch (if (and naming-mode (string= naming-mode "branch"))
                       (substitute #\- #\/ (if (uiop:string-suffix-p base-ref "@origin")
                                                (subseq base-ref 0 (- (length base-ref) 7))
                                                base-ref))
                       (subseq commit 0 8)))
           (directory (concatenate 'string repo-path "/.worktrees"))
           (name (ghq-unique-workspace-name directory (format nil "~a-~a" timestamp branch)))
           (target (concatenate 'string directory "/" name)))
      (ensure-directories-exist (concatenate 'string directory "/"))
      (ghq-command-output (list "jj" "-R" repo-path "workspace" "add" "--no-colocate"
                                "--sparse-patterns" "full" "--name" name "-r" commit target))
      (ghq-prepare-state-safe repo-path target)
      (format *error-output* "fzf_ghq: created worktree ~a~%" target)
      target)))

(defcmd __fzf_ghq_new_worktree (&optional repo base-ref naming-mode)
  (let ((result (handler-case (ghq-create-workspace repo base-ref naming-mode)
                  (error (condition)
                    (format *error-output* "fzf_ghq: ~a~%" condition)
                    nil))))
    (if result (echo ,result) (false))))

(defcmd worktree_new (&optional repo base-ref naming-mode)
  (let ((target (capture (__fzf_ghq_new_worktree ,repo ,base-ref ,naming-mode))))
    (cd ,target)))

(defcmd worktree_default_branch ()
  (let ((target (capture (__fzf_ghq_new_worktree "" "" branch))))
    (cd ,target)))
