set -eu

export HOME="$TMPDIR/home"
export XDG_CONFIG_HOME="$HOME/config"
export XDG_STATE_HOME="$HOME/state"
export JJ_CONFIG="$XDG_CONFIG_HOME/jj/config.toml"
mkdir -p "$XDG_CONFIG_HOME/jj" "$XDG_STATE_HOME"
cat >"$JJ_CONFIG" <<'EOF'
[user]
name = "Test"
email = "test@example.invalid"
EOF

seed="$TMPDIR/seed"
repo="$TMPDIR/ghq/example.invalid/owner/repo.git"
mkdir -p "$(dirname "$repo")"
export GIT_CONFIG_COUNT=1
export GIT_CONFIG_KEY_0=ghq.root
export GIT_CONFIG_VALUE_0="$TMPDIR/ghq"
jj git init --no-colocate "$seed"
printf 'initial\n' >"$seed/README"
printf '.claude\n' >"$seed/.gitignore"
jj -R "$seed" bookmark create main -r @
jj -R "$seed" git export
cp -R "$seed/.jj/repo/store/git" "$repo"

export TEST_REPO="$repo"
export TEST_DEFINITIONS="$TMPDIR/functions.lisp"
cat "$NSHELL_FUNCTIONS/ghq-predicates.lisp" \
        "$NSHELL_FUNCTIONS/ghq-workspaces.lisp" \
        "$NSHELL_FUNCTIONS/worktree-create.lisp" \
        "$NSHELL_FUNCTIONS/worktree-remove.lisp" \
        "$NSHELL_FUNCTIONS/worktree-select.lisp" \
        "$NSHELL_FUNCTIONS/worktree-clean.lisp" >"$TEST_DEFINITIONS"

nshell --command '(progn (source $TEST_DEFINITIONS) (__fzf_ghq_init_jj $TEST_REPO))'
jj -R "$repo" git remote add origin "$seed/.jj/repo/store/git"
nshell --command '(progn (source $TEST_DEFINITIONS) (__fzf_ghq_jj_refresh $TEST_REPO "test"))'
ref="$(nshell --command '(progn (source $TEST_DEFINITIONS) (__fzf_ghq_resolve_default_ref $TEST_REPO))')"
test "$ref" = main@origin

workspace="$(nshell --command '(progn (source $TEST_DEFINITIONS) (worktree_new $TEST_REPO "main@origin") (pwd))')"
if ! test "$(dirname "$(dirname "$workspace")")" -ef "$repo"; then
        printf 'workspace is outside the repository: %s\n' "$workspace" >&2
        exit 1
fi
if ! test -f "$workspace/README"; then
        printf 'workspace has no checked-out README: %s\n' "$workspace" >&2
        exit 1
fi
if ! test -L "$workspace/.claude"; then
        printf 'workspace has no shared state link: %s\n' "$workspace" >&2
        exit 1
fi
export TEST_OWN="$(jj -R "$workspace" workspace root)"
jj -R "$repo" --ignore-working-copy workspace list -T 'root ++ "\n"' | grep -Fx "$TEST_OWN"
export TEST_WORKSPACE="$workspace"
selected="$(FZF_DEFAULT_OPTS='--filter=.worktrees' nshell --command \
        '(progn (source $TEST_DEFINITIONS) (cd $TEST_REPO) (worktree_switch) (pwd))')"
test "$selected" -ef "$workspace"

mkdir -p "$TMPDIR/bin"
cat >"$TMPDIR/bin/tmux" <<'EOF'
#!/bin/sh
test "$1" = display-message
printf 'repo\n'
EOF
chmod +x "$TMPDIR/bin/tmux"
selected="$(PATH="$TMPDIR/bin:$PATH" TMUX=fixture FZF_DEFAULT_OPTS='--filter=repo' nshell --command \
        '(progn (source $TEST_DEFINITIONS) (fzf_ghq) (pwd))')"
test "$selected" -ef "$workspace"
export TEST_NOW="$(date +%s)"
signal="$(nshell --command '(progn (source $TEST_DEFINITIONS) (echo ,(ghq-clean-signal $TEST_REPO "main@origin" $TEST_WORKSPACE (parse-integer $TEST_NOW))))')"
test "$signal" = merged
nshell --command '(progn (source $TEST_DEFINITIONS) (if (ghq-clean-repo $TEST_REPO "" (parse-integer $TEST_NOW)) (true) (false)))'
nshell --command '(progn (source $TEST_DEFINITIONS) (if (ghq-clean-repo $TEST_REPO $TEST_OWN (parse-integer $TEST_NOW)) (false) (true)))'
second="$(nshell --command '(progn (source $TEST_DEFINITIONS) (__fzf_ghq_new_worktree $TEST_REPO "main@origin"))')"
test -d "$second"
FZF_DEFAULT_OPTS='--filter=merged' nshell --command \
        '(progn (source $TEST_DEFINITIONS) (cd $TEST_WORKSPACE) (worktree_clean))'
test -d "$workspace"
test ! -e "$second"
unnamed="$(nshell --command '(progn (source $TEST_DEFINITIONS) (cd $TEST_WORKSPACE) (worktree_new) (pwd))')"
test -d "$unnamed"
TEST_REMOVE="$unnamed" nshell --command \
        '(progn (source $TEST_DEFINITIONS) (__fzf_ghq_remove_jj_workspace $TEST_REMOVE))'
branch="$(nshell --command '(progn (source $TEST_DEFINITIONS) (cd $TEST_WORKSPACE) (worktree_default_branch) (pwd))')"
case "$branch" in *-main) ;; *) exit 1 ;; esac
TEST_REMOVE="$branch" nshell --command \
        '(progn (source $TEST_DEFINITIONS) (__fzf_ghq_remove_jj_workspace $TEST_REMOVE))'

first="$(jj -R "$seed" --ignore-working-copy log --no-graph -r main -T commit_id)"
jj -R "$seed" new "$first"
printf 'updated\n' >"$seed/README"
jj -R "$seed" bookmark set main -r @
jj -R "$seed" git export
nshell --command '(progn (source $TEST_DEFINITIONS) (__fzf_ghq_jj_refresh $TEST_REPO "test"))'
updated="$(jj -R "$repo" --ignore-working-copy log --no-graph -r main@origin -T commit_id)"
test "$first" != "$updated"

printf 'dirty\n' >"$workspace/uncommitted"
if nshell --command '(progn (source $TEST_DEFINITIONS) (__fzf_ghq_remove_jj_workspace $TEST_WORKSPACE))'; then
        exit 1
fi
test -f "$workspace/uncommitted"
if nshell --command '(progn (source $TEST_DEFINITIONS) (cd $TEST_WORKSPACE) (worktree_rm))'; then
        exit 1
fi
nshell --command '(progn (source $TEST_DEFINITIONS) (cd $TEST_WORKSPACE) (worktree_rm --force))'
test ! -e "$workspace"

if nshell --command '(progn (source $TEST_DEFINITIONS) (__fzf_ghq_new_worktree $TEST_REPO "all()"))'; then
        exit 1
fi

cat >"$TMPDIR/bin/curl" <<'EOF'
#!/bin/sh
case "$2" in
  https://checkip.amazonaws.com) printf '192.0.2.1\n' ;;
  https://issuer.invalid/.well-known/openid-configuration) printf '{"jwks_uri":"https://issuer.invalid/keys"}\n' ;;
  *) exit 1 ;;
esac
EOF
cat >"$TMPDIR/bin/pbcopy" <<'EOF'
#!/bin/sh
cat > "$TMPDIR/clipboard"
EOF
cat >"$TMPDIR/bin/gpg-connect-agent" <<'EOF'
#!/bin/sh
exit 1
EOF
cat >"$TMPDIR/bin/gpgconf" <<'EOF'
#!/bin/sh
printf '%s\n' "$*" > "$TMPDIR/gpgconf-args"
EOF
cat >"$TMPDIR/bin/pass" <<'EOF'
#!/bin/sh
printf '%s\n' "$*" > "$TMPDIR/pass-args"
EOF
cat >"$TMPDIR/bin/openssl" <<'EOF'
#!/bin/sh
case "$1" in
  s_client) printf '%s\n' '-----BEGIN CERTIFICATE-----' fake '-----END CERTIFICATE-----' ;;
  x509)
    certificate="$(cat)"
    case "$certificate" in
      '-----BEGIN CERTIFICATE-----'*'-----END CERTIFICATE-----') printf 'SHA1 Fingerprint=AA:BB\n' ;;
      *) exit 1 ;;
    esac
    ;;
  *) exit 1 ;;
esac
EOF
cat >"$TMPDIR/bin/ps" <<'EOF'
#!/bin/sh
printf 'fixture 123 example\n'
EOF
cat >"$TMPDIR/bin/xargs" <<'EOF'
#!/bin/sh
printf '%s\n' "$*" > "$TMPDIR/xargs-args"
cat > "$TMPDIR/xargs-input"
EOF
chmod +x "$TMPDIR/bin/curl" "$TMPDIR/bin/pbcopy" "$TMPDIR/bin/gpg-connect-agent" \
        "$TMPDIR/bin/gpgconf" "$TMPDIR/bin/pass" "$TMPDIR/bin/openssl" "$TMPDIR/bin/ps" "$TMPDIR/bin/xargs"
export PATH="$TMPDIR/bin:$PATH"
export TEST_UTILITIES="$NSHELL_FUNCTIONS/utilities.lisp"
address="$(nshell --command '(progn (source $TEST_UTILITIES) (myip))')"
test "$address" = '192.0.2.1/32'
test "$(cat "$TMPDIR/clipboard")" = "$address"
nshell --command '(progn (source $TEST_UTILITIES) (pass show example))'
test "$(cat "$TMPDIR/gpgconf-args")" = '--kill scdaemon'
test "$(cat "$TMPDIR/pass-args")" = 'show example'
thumbprint="$(nshell --command '(progn (source $TEST_UTILITIES) (calculate_oidc_thumbprint "issuer.invalid"))')"
test "$thumbprint" = aabb
nshell --command '(progn (source $TEST_UTILITIES) (kill_process example))'
test "$(cat "$TMPDIR/xargs-args")" = 'kill -9'
test "$(cat "$TMPDIR/xargs-input")" = 123
