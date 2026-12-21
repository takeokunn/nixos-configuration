(defun ghq-pick (input arguments)
  (let ((selected
          (string-trim '(#\Newline #\Return)
                       (uiop:run-program
                         (append (list "sh" "-c"
                                       "input=$1; shift; printf '%s' \"$input\" | SHELL=$(command -v sh) fzf \"$@\""
                                       "nshell-fzf" input)
                                 arguments)
                         :input :interactive :output :string :error-output :interactive
                         :ignore-error-status t))))
    (unless (zerop (length selected)) selected)))

(defun ghq-workspace-list (repo)
  (if (probe-file (concatenate 'string repo "/.jj"))
      (or (ghq-optional-output
            (list "jj" "-R" repo "--ignore-working-copy" "workspace" "list" "-T"
                  "if(name != \"default\", root ++ \"\\n\")"))
          "")
      ""))

(defun ghq-switch-target ()
  (let* ((repo (ghq-command-output (list "jj" "workspace" "root" "--name" "default")))
         (paths (ghq-workspace-list repo)))
    (when (zerop (length paths))
      (error "no worktrees found for this repository"))
    (ghq-pick paths (list "--preview" "eza --tree --level=2 --color=always {} 2>/dev/null"
                          "--prompt" "worktree> "))))

(defcmd worktree_switch ()
  (let ((target (handler-case (ghq-switch-target)
                  (error (condition)
                    (format *error-output* "worktree_switch: ~a~%" condition)
                    :error))))
    (cond ((eq target :error) (false))
          (target (cd ,target))
          (t (true)))))

(defun ghq-select-repository ()
  (ghq-pick
    (ghq-command-output (list "ghq" "list" "--full-path"))
    (list "--preview"
          "p=$(find {} -maxdepth 1 -iname 'README*' 2>/dev/null | head -n1); if [ -z \"$p\" ]; then p=$(find {}/.worktrees -maxdepth 3 -iname 'README*' 2>/dev/null | head -n1); fi; [ -z \"$p\" ] || bat --color=always --style=header,grid --line-range :80 \"$p\"")))

(defun ghq-select-workspace (repo)
  (if (ghq-path-exists-p (concatenate 'string repo "/.git"))
      repo
      (let ((paths (ghq-workspace-list repo)))
        (if (zerop (length paths))
            (ghq-create-workspace repo nil nil)
            (let ((choice (ghq-pick (format nil "[new worktree]~%~a~%" paths)
                                    (list "--preview" "eza --tree --level=2 --color=always {} 2>/dev/null"
                                          "--prompt" "worktree> "))))
              (cond ((null choice) nil)
                    ((string= choice "[new worktree]") (ghq-create-workspace repo nil nil))
                    (t choice)))))))

(defun ghq-session-name (repo)
  (let* ((name (car (last (remove "" (uiop:split-string repo :separator '(#\/)) :test #'string=))))
         (without-extension (if (uiop:string-suffix-p name ".git")
                                (subseq name 0 (- (length name) 4))
                                name)))
    (substitute #\_ #\. without-extension)))

(defun ghq-tmux-enter (repo target)
  (let* ((name (ghq-session-name repo))
         (tmux (uiop:getenv "TMUX"))
         (inside (and tmux (plusp (length tmux))))
         (current (if inside (ghq-command-output (list "tmux" "display-message" "-p" "#S")) "")))
    (if (and inside (string= name current))
        t
        (let ((exists (zerop (nth-value 2
                               (uiop:run-program (list "tmux" "has-session" (concatenate 'string "-t=" name))
                                                 :output :string :error-output :interactive
                                                 :ignore-error-status t)))))
          (if inside
              (progn
                (unless exists
                  (uiop:run-program (list "tmux" "new-session" "-d" "-s" name "-c" target)
                                    :output :interactive :error-output :interactive))
                (uiop:run-program (list "tmux" "switch-client" "-t" name)
                                  :output :interactive :error-output :interactive))
              (uiop:run-program (if exists
                                    (list "tmux" "attach" "-t" name)
                                    (list "tmux" "new-session" "-s" name "-c" target))
                                :input :interactive :output :interactive :error-output :interactive))
          nil))))

(defun ghq-select-and-enter ()
  (let ((repo (ghq-select-repository)))
    (when repo
      (let ((target (ghq-select-workspace repo)))
        (when (and target (ghq-tmux-enter repo target))
          target)))))

(defcmd fzf_ghq ()
  (let ((target (handler-case (ghq-select-and-enter)
                  (error (condition)
                    (format *error-output* "fzf_ghq: ~a~%" condition)
                    :error))))
    (cond ((eq target :error) (false))
          (target (cd ,target))
          (t (true)))))

(bind ctrl-o fzf_ghq)
