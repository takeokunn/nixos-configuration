# Stands in for gh and refuses to run it when what gh would send contains a secret. Checked are
# every argument (already expanded by the shell), every regular file an argument names, standard
# input when gh reads it, and the commit and tag messages gh turns into a body. Two checks:
# gitleaks' built-in rules, and an exact match against the secrets this machine actually holds
# (every gh account's token and environment variables named like a secret), which catches values
# whose format gitleaks does not know.
#
# Agent processes (CLAUDECODE or CODEX_THREAD_ID) also refuse repository deletion, token output,
# alias/extension execution, and merges other than an approved `ALLOW_GH_MERGE=1 gh pr merge`.
# REST writes use an endpoint allowlist; GraphQL documents are checked after JSON decoding. auth
# and secret otherwise carry credentials by design, and git's credential helper must remain usable.
# Fails closed; the merge prefix is the only override.
#
# Every run, people's included, also picks the github.com account itself instead of leaving it to
# the active account in hosts.yml, which any session can switch; see choose_account. The owner
# comes from the command (find_target_owner), including GraphQL documents and search qualifiers;
# text inside a document, such as a comment body naming organization(login: "O"), counts too, which
# can only pick another account of this machine, as GH_ACCOUNT can.
# When the guard chose the account and gh fails because the target is not visible to it, a read
# whose output is not a terminal is rerun as each other logged-in account and the first success
# is shown as if it were the only run; any other failure ends with a line naming the account that
# ran and how to choose another (run_gh).
#
# Not covered: secrets split across words, interactive editor input, and commits gh pushes. Agent
# policy does not cover deliberately cleared markers, direct upstream binaries, or other API clients.

set -uo pipefail

real_gh=@GH@
gitleaks=@GITLEAKS@
gitleaks_config=@GITLEAKS_CONFIG@
jq=@JQ@
git=@GIT@

block() {
        cat >&2 <<EOF
gh refused to run (gh-secret-guard): $1

Write the name of the environment variable or credential store instead of its value, and never
paste executed command lines or shell output into a body, comment, or field. If this is wrong,
stop and ask the user.
EOF
        exit 1
}

# direnv sets DIRENV_IN_ENVRC while it loads an environment, so this is an .envrc asking for the
# token. block's advice to stop would have agents investigate an expected refusal on every
# `direnv exec`; the environment loads without the token.
refuse_token_to_direnv() {
        cat >&2 <<'EOF'
gh refused to run (gh-secret-guard): token output is not allowed from agents, so the environment
direnv loads has no GitHub token. This is expected; carry on, and do not obtain the token another
way. gh picks the account for each command itself, so use gh for GitHub access.
EOF
        exit 1
}

agent=0
[[ -n ${CLAUDECODE:-} || -n ${CODEX_THREAD_ID:-} ]] && agent=1

# Agent policy on the command line itself, applied before anything else runs.
check_agent_command() {
        local sub="" sub_args=("${@:2}") i=0 arg
        case "${1-}" in
        "" | --version | -h | --help) ;;
        agent-task | alias | api | attestation | auth | browse | cache | codespace | cs | completion | config | discussion | extension | ext | gist | gpg-key | help | issue | label | licenses | org | pr | preview | project | release | repo | ruleset | run | search | secret | skill | ssh-key | status | variable | version | workflow) ;;
        -*) block "options before the gh command are ambiguous; put them after the subcommand" ;;
        *) block "the command is not a recognised gh built-in; aliases and extensions are not allowed" ;;
        esac
        # api parses its own options in check_agent_api; other commands must name their subcommand
        # unambiguously.
        while [[ ${1-} != api ]] && ((i < ${#sub_args[@]})); do
                case ${sub_args[i]} in
                -R | --repo | --hostname)
                        ((i + 1 < ${#sub_args[@]})) && [[ -n ${sub_args[i + 1]} && ${sub_args[i + 1]} != -* ]] ||
                                block "a pre-subcommand option is missing its value"
                        ((i += 2))
                        continue
                        ;;
                -R?* | --repo=?* | --hostname=?*) ;;
                -h | --help)
                        ((i + 1 == ${#sub_args[@]})) || block "help before a subcommand is ambiguous; put help last"
                        ;;
                -*) block "put command-specific options after the gh subcommand" ;;
                *)
                        sub=${sub_args[i]}
                        break
                        ;;
                esac
                ((i += 1))
        done
        case "${1-} $sub" in
        "pr merge")
                # The variable records the user's approval. An agent can set it unasked, so it stops an
                # accidental merge, not a deliberate one.
                [[ ${ALLOW_GH_MERGE-} == 1 ]] ||
                        block "merging needs approval: a repository under the user's own owners, a grant in the run's brief that names this merge, or the user's word. With one of these, rerun the same command prefixed with ALLOW_GH_MERGE=1. Without one, ask the user; in an unattended run, skip the item and record it"
                for arg in "${sub_args[@]}"; do
                        [[ $arg == --admin || $arg == --admin=* ]] && block "--admin bypasses branch protection and is not allowed from agents"
                done
                ;;
        "repo delete") block "repository deletion requires the user to run gh" ;;
        "alias set" | "alias import") block "gh aliases are not allowed; run the full command" ;;
        "extension install" | "extension exec" | "extension upgrade" | "ext install" | "ext exec" | "ext upgrade") block "extension installation and execution are not allowed from agents" ;;
        "auth token")
                [[ ${DIRENV_IN_ENVRC-} == 1 ]] && refuse_token_to_direnv
                block "token output is not allowed from agents"
                ;;
        # `auth switch` stays allowed: this guard never reads the active account (see choose_account),
        # but tools that call the real gh, such as sprout's credential materialization, do.
        "auth logout") block "logging out removes an account every session shares; ask the user to run it" ;;
        "config get")
                ((i += 1))
                while ((i < ${#sub_args[@]})); do
                        case ${sub_args[i]} in
                        -h | --host)
                                ((i + 1 < ${#sub_args[@]})) || block "config get is missing its host value"
                                ((i += 2))
                                continue
                                ;;
                        -h?* | --host=* | --help) ;;
                        --) ;;
                        -*) block "config get option is not recognised by the guard" ;;
                        oauth_token) block "token output is not allowed from agents" ;;
                        esac
                        ((i += 1))
                done
                ;;
        "auth status")
                for arg in "${sub_args[@]}"; do
                        [[ $arg == --show-token || $arg == --show-token=* || $arg =~ ^-[^-]*t ]] &&
                                block "token output is not allowed from agents"
                done
                ;;
        esac
}

hosts_file="${GH_CONFIG_DIR:-${XDG_CONFIG_HOME:-$HOME/.config}/gh}/hosts.yml"
# Prints "<host> <account>" for every account logged in to gh.
hosts_accounts() {
        [[ -r $hosts_file ]] || return 0
        local line host=""
        while IFS= read -r line; do
                if [[ $line =~ ^([^[:space:]#][^:]*):[[:space:]]*$ ]]; then
                        host=${BASH_REMATCH[1]}
                elif [[ -n $host && $line =~ ^\ {8}([^[:space:]:]+):[[:space:]]*$ ]]; then
                        printf '%s %s\n' "$host" "${BASH_REMATCH[1]}"
                fi
        done <"$hosts_file"
}

# Sets account to the github.com account this process uses for owner $1, in this order: the
# account named by GH_ACCOUNT; none when the caller exported a token or no account is logged in;
# for owner O, the account named A-O where A is another logged-in account; otherwise the account
# the other account names are built on. The A-O rule chooses a work account without its
# organisation being written down here, and requiring A keeps the account someone-example-org from
# also matching an owner named org. The active account in hosts.yml is never consulted: every shell
# and agent session shares it, so a switch in one session would otherwise change the account of
# all the others.
#
# Also sets account_source to how the account was chosen (GH_ACCOUNT, owner, default, or empty
# when none was) and logged_in to the github.com accounts.
choose_account() {
        local owner=$1 host name base count=0 accounts=() bases=()
        account=""
        account_source=""
        while read -r host name; do
                [[ $host == github.com ]] && accounts+=("$name")
        done < <(hosts_accounts)
        logged_in=("${accounts[@]+"${accounts[@]}"}")
        shopt -s nocasematch
        if [[ -n ${GH_ACCOUNT-} ]]; then
                for name in "${accounts[@]+"${accounts[@]}"}"; do
                        [[ $name == "$GH_ACCOUNT" ]] && account=$name
                done
                shopt -u nocasematch
                [[ -n $account ]] || block "GH_ACCOUNT names $GH_ACCOUNT, which is not logged in to github.com"
                account_source=GH_ACCOUNT
                return 0
        fi
        if [[ -n ${GH_TOKEN-}${GITHUB_TOKEN-} ]] || ((${#accounts[@]} == 0)); then
                shopt -u nocasematch
                return 0
        fi
        account_source=owner
        if [[ $owner =~ ^[A-Za-z0-9][A-Za-z0-9-]*$ ]]; then
                for name in "${accounts[@]}"; do
                        for base in "${accounts[@]}"; do
                                if [[ $name == "$base-$owner" ]]; then
                                        account=$name
                                        ((count += 1))
                                        break
                                fi
                        done
                done
        fi
        if ((count == 0)); then
                account_source=default
                if ((${#accounts[@]} == 1)); then
                        account=${accounts[0]}
                else
                        for base in "${accounts[@]}"; do
                                for name in "${accounts[@]}"; do
                                        if [[ $name == "$base"-?* ]]; then
                                                bases+=("$base")
                                                break
                                        fi
                                done
                        done
                        ((${#bases[@]} == 1)) && account=${bases[0]}
                fi
        fi
        shopt -u nocasematch
        ((count <= 1)) || block "more than one logged-in account is named *-$owner, so the account to use is ambiguous"
        [[ -n $account ]] || block "no default github.com account: exactly one logged-in account must be the one the other account names are built on. Choose one with GH_ACCOUNT=<login>"
}

# Prints the stored github.com token of account $1; a token in the environment would override it.
token_of() {
        (unset GH_TOKEN GITHUB_TOKEN && "$real_gh" auth token -h github.com -u "$1" 2>/dev/null)
}

# Exports GH_TOKEN for the account choose_account picks for owner $1.
use_account_for() {
        choose_account "$1"
        [[ -n $account ]] || return 0
        GH_TOKEN=$(token_of "$account") && [[ -n $GH_TOKEN ]] || block "could not read the token of $account"
        export GH_TOKEN
}

# Adds $1 to named_owners unless an owner differing only in case is already there.
add_named_owner() {
        local known
        [[ $1 =~ ^[A-Za-z0-9][A-Za-z0-9-]*$ ]] || return 0
        shopt -s nocasematch
        for known in "${named_owners[@]+"${named_owners[@]}"}"; do
                if [[ $known == "$1" ]]; then
                        shopt -u nocasematch
                        return 0
                fi
        done
        shopt -u nocasematch
        named_owners+=("$1")
}

# Owners named by the search qualifiers org:, user:, and repo:OWNER/NAME in the search text $1.
add_search_owners() {
        local word words
        read -ra words <<<"$1"
        for word in "${words[@]+"${words[@]}"}"; do
                word=${word//\"/}
                if [[ $word =~ ^(org|user):(.+)$ ]]; then
                        add_named_owner "${BASH_REMATCH[2]}"
                elif [[ $word =~ ^repo:([^/]+)/ ]]; then
                        add_named_owner "${BASH_REMATCH[1]}"
                fi
        done
}

# Owners a GraphQL document $1 names literally: repository(owner: "O"), organization(login: "O")
# and repositoryOwner(login: "O"), and the qualifiers of a search(query: "...").
add_graphql_owners() {
        local field rest match value
        # Each pattern captures the whole call as the first group and the quoted value as the last.
        local -A patterns=(
                [owner]='(repository[[:space:]]*[(][^)]*owner[[:space:]]*:[[:space:]]*"([^"]*)")'
                [login]='((organization|repositoryOwner)[[:space:]]*[(][^)]*login[[:space:]]*:[[:space:]]*"([^"]*)")'
                [search]='(search[[:space:]]*[(][^)]*query[[:space:]]*:[[:space:]]*"([^"]*)")'
        )
        for field in owner login search; do
                rest=$1
                while [[ $rest =~ ${patterns[$field]} ]]; do
                        # Saved first: the add_* calls run their own matches and reset BASH_REMATCH.
                        match=${BASH_REMATCH[1]}
                        value=${BASH_REMATCH[${#BASH_REMATCH[@]} - 1]}
                        rest=${rest#*"$match"}
                        if [[ $field == search ]]; then
                                add_search_owners "$value"
                        else
                                add_named_owner "$value"
                        fi
                done
        done
}

# Sets named_owners to the owners a gh api GraphQL or search request, or a gh search, names in its
# fields, document, or query.
collect_named_owners() {
        local i key value text prev="" arg
        named_owners=()
        case ${1-} in
        api)
                ((api_ok)) || return 0
                for i in "${!api_field_values[@]}"; do
                        key=${api_field_values[i]%%=*}
                        value=${api_field_values[i]#*=}
                        if is_graphql; then
                                case $key in
                                owner | login) add_named_owner "$value" ;;
                                query)
                                        text=$value
                                        if is_typed_field "${api_field_options[i]}" && [[ $value == @* ]]; then
                                                text=""
                                                # Not /dev/stdin and the like: reading it here would
                                                # consume the input gh is about to get.
                                                [[ ${value#@} != - && ${value#@} != /dev/* && -f ${value#@} && -r ${value#@} ]] &&
                                                        text=$(<"${value#@}")
                                        fi
                                        add_graphql_owners "$text"
                                        ;;
                                esac
                        elif [[ $api_path == search/* && $key == q ]]; then
                                add_search_owners "$value"
                        fi
                done
                ;;
        search)
                for arg in "${@:2}"; do
                        if [[ $prev == -- ]]; then
                                # After --, every word is search text, including negated qualifiers.
                                add_search_owners "$arg"
                                continue
                        elif [[ $prev == --owner ]]; then
                                add_named_owner "$arg"
                        elif [[ $arg == --owner=* ]]; then
                                add_named_owner "${arg#--owner=}"
                        elif [[ $arg != -* ]]; then
                                add_search_owners "$arg"
                        fi
                        prev=$arg
                done
                ;;
        esac
}

# Sets owner to the owner of the repository a gh run is about: --repo, then GH_REPO, then the
# owners a GraphQL or search request names (collect_named_owners), then a gh api endpoint, an
# OWNER/REPO argument of gh repo, or a github.com URL argument, then the origin remote of the
# current directory. Empty when an explicit repository is not on github.com, or when the request
# names more than one owner: one token cannot serve them all.
find_target_owner() {
        local arg prev="" repo="" url
        owner=""
        named_owners=()
        for arg in "$@"; do
                case $prev in -R | --repo) repo=$arg ;; esac
                case $arg in -R?*) repo=${arg#-R} ;; --repo=*) repo=${arg#--repo=} ;; esac
                prev=$arg
        done
        repo=${repo:-${GH_REPO-}}
        if [[ -n $repo ]]; then
                repo=${repo#https://}
                repo=${repo#github.com/}
                [[ $repo =~ ^([^/]+)/[^/]+/?$ ]] && owner=${BASH_REMATCH[1]}
                return 0
        fi
        collect_named_owners "$@"
        if ((${#named_owners[@]} == 1)); then
                owner=${named_owners[0]}
                return 0
        fi
        ((${#named_owners[@]} == 0)) || return 0
        for arg in "${@:2}"; do
                if [[ ${1-} == api && $arg =~ ^(https://api\.github\.com)?/*(repos|orgs)/+([^/?{}]+) ]]; then
                        owner=${BASH_REMATCH[3]}
                        return 0
                elif [[ ${1-} == repo && $arg =~ ^([A-Za-z0-9][A-Za-z0-9-]*)/[A-Za-z0-9._-]+$ ]]; then
                        owner=${BASH_REMATCH[1]}
                        return 0
                elif [[ $arg =~ ^https://github\.com/([^/?#]+)/ ]]; then
                        owner=${BASH_REMATCH[1]}
                        return 0
                fi
        done
        url=$("$git" remote get-url origin 2>/dev/null) || return 0
        [[ $url =~ github\.com[:/]+([^/]+)/ ]] && owner=${BASH_REMATCH[1]}
        return 0
}

# git asks for a credential with key=value lines on standard input; with credential.useHttpPath
# they carry the repository path, whose first segment is the owner.
serve_git_credential() {
        local request=() line protocol="" host="" path=""
        while IFS= read -r line || [[ -n $line ]]; do
                [[ -n $line ]] || break
                request+=("$line")
        done
        if [[ ${3-} == get ]]; then
                for line in "${request[@]+"${request[@]}"}"; do
                        case $line in
                        protocol=*) protocol=${line#*=} ;;
                        host=*) host=${line#*=} ;;
                        path=*) path=${line#*=} ;;
                        esac
                done
                [[ $protocol == https && $host == github.com ]] && use_account_for "${path%%/*}"
        fi
        exec "$real_gh" "$@" < <(printf '%s\n' "${request[@]+"${request[@]}"}" "")
}

# `gh auth token` naming no account prints the token use_account_for picks for the current
# directory; any other form returns and goes to gh unchanged.
print_directory_token() {
        local token_args=("${@:3}") i=0
        while ((i < ${#token_args[@]})); do
                case ${token_args[i]} in
                -h | --hostname) [[ ${token_args[i + 1]-} == github.com ]] && ((i += 1)) || break ;;
                -hgithub.com | -h=github.com | --hostname=github.com) ;;
                *) break ;;
                esac
                ((i += 1))
        done
        ((i == ${#token_args[@]})) || return 0
        find_target_owner auth token
        use_account_for "$owner"
        if [[ -n ${GH_TOKEN-}${GITHUB_TOKEN-} ]]; then
                printf '%s\n' "${GH_TOKEN:-$GITHUB_TOKEN}"
                exit 0
        fi
}

append() { cat "$@" >>"$content" || block "could not read what gh would send"; }

# Collects into $content what gh would send: the arguments, every regular file an argument names,
# and a copy of standard input when gh reads it.
collect_outgoing() {
        local arg glued path
        work=$(mktemp -d "${TMPDIR:-/tmp}/gh-secret-guard.XXXXXX") || block "could not create a temporary directory"
        trap 'rm -rf "$work"' EXIT
        content="$work/content"
        printf '%s\n' "$@" >"$content" || block "could not record the arguments"

        # Paths given as themselves or after `=`, `@`, a glued short flag, or before a release asset's
        # `#label`. Checking one that gh does not upload costs nothing.
        files=()
        reads_stdin=0
        for arg in "$@"; do
                glued=""
                [[ $arg =~ ^-[A-Za-z] ]] && glued=${arg:2}
                for path in "$arg" "${arg#*=}" "${arg#*@}" "$glued" "${arg%%#*}"; do
                        if [[ $path == - || $path == /dev/stdin ]]; then
                                reads_stdin=1
                        elif [[ -n $path && -e $path && ! -d $path ]]; then
                                [[ -f $path ]] || block "$path is not a regular file; write the content to a file and pass that"
                                files+=("$path")
                        fi
                done
        done
        # gist create with no file to upload reads its content from standard input.
        [[ "${1-} ${2-}" == "gist create" && ${#files[@]} -eq 0 ]] && reads_stdin=1

        # gh gets a copy of standard input, so the bytes checked are the bytes sent. A terminal is left
        # alone: that is a person typing.
        stdin_copy=""
        if ((reads_stdin)) && [[ ! -t 0 ]]; then
                stdin_copy="$work/stdin"
                cat >"$stdin_copy" || block "could not read standard input"
                append "$stdin_copy"
        fi
        ((${#files[@]} == 0)) || append -- "${files[@]}"
}

# Parses the arguments of gh api into api_method, api_endpoint, api_path (the endpoint without host,
# query, or /api/v3), api_input, api_typed_placeholder, and the -f/-F fields as api_field_options
# and api_field_values. Returns 1 with api_error set when an argument does not parse; the guard
# only trusts what it can read.
parse_api_args() {
        local args=("$@") i=0 arg option value has_body=0
        # gh's own pattern for typed fields, (\:(owner|repo|branch)\b|\{[a-z]+\}), with \b spelled out.
        local placeholder='(:(owner|repo|branch)([^A-Za-z0-9_]|$)|[{][a-z]+[}])'
        api_method="" api_endpoint="" api_path="" api_input="" api_typed_placeholder=0 api_error=""
        api_field_options=() api_field_values=()
        while ((i < ${#args[@]})); do
                arg=${args[i]}
                option=${arg%%=*}
                value=""
                case $arg in
                -X?* | -f?* | -F?* | -H?* | -q?* | -t?* | -p?*)
                        option=${arg:0:2}
                        value=${arg:2}
                        value=${value#=}
                        ;;
                --*=*) value=${arg#*=} ;;
                esac
                case $option in
                -X | --method | -f | -F | --raw-field | --field | --input | -H | --header | -q | --jq | -t | --template | -p | --preview | --hostname | --cache)
                        if [[ $arg == "$option" ]]; then
                                ((i += 1))
                                ((i < ${#args[@]})) || { api_error="gh api is missing an option value" && return 1; }
                                value=${args[i]}
                        fi
                        case $option in
                        -X | --method)
                                api_method=$(printf '%s' "$value" | tr '[:lower:]' '[:upper:]') && [[ -n $api_method ]] ||
                                        { api_error="gh api method could not be parsed" && return 1; }
                                ;;
                        --input)
                                has_body=1
                                api_input=$value
                                [[ -n $api_input ]] || { api_error="gh api has an empty input path" && return 1; }
                                ;;
                        -f | -F | --raw-field | --field)
                                has_body=1
                                [[ $value == *=* ]] || { api_error="gh api field could not be parsed" && return 1; }
                                # Filled variables stay data; only the document fields can gain a mutation name.
                                if is_typed_field "$option" && [[ ${value%%=*} == query || ${value%%=*} == operationName ]] &&
                                        [[ ${value#*=} =~ $placeholder ]]; then
                                        api_typed_placeholder=1
                                fi
                                api_field_options+=("$option")
                                api_field_values+=("$value")
                                ;;
                        esac
                        ;;
                -i | --include | --paginate | --slurp | --silent | --verbose | --allow-escape-sequences)
                        [[ $arg == "$option" ]] || { api_error="gh api flag could not be parsed" && return 1; }
                        ;;
                --help | -h) ;;
                -*) api_error="gh api option is not recognised by the guard" && return 1 ;;
                *)
                        [[ -z $api_endpoint ]] || { api_error="gh api has multiple endpoints" && return 1; }
                        api_endpoint=$arg
                        ;;
                esac
                ((i += 1))
        done
        [[ -n $api_endpoint ]] || { api_error="gh api endpoint could not be parsed" && return 1; }
        if [[ -z $api_method ]]; then
                if ((has_body)); then api_method=POST; else api_method=GET; fi
        fi
        case $api_method in GET | HEAD | POST | PATCH | PUT | DELETE | OPTIONS) ;; *) api_error="gh api method could not be parsed" && return 1 ;; esac
        api_path=${api_endpoint#http*://*/}
        api_path=${api_path#/}
        api_path=${api_path%%\?*}
        api_path=${api_path#api/v3/}
}

is_graphql() { [[ $api_path == graphql || $api_path == api/graphql ]]; }

# gh api reads @path in the value of a typed field (-F) as a file, and only there.
is_typed_field() { [[ $1 == -F || $1 == --field ]]; }

# Prints the file gh reads for path $1, which is the copy of standard input for - and /dev/stdin.
# Fails when that file is not readable.
readable_path() {
        local path=$1
        [[ $path == - || $path == /dev/stdin ]] && path=${stdin_copy-}
        [[ -n $path && -f $path && -r $path ]] && printf '%s' "$path"
}

# Writes to $work/graphql the text that can carry the GraphQL document: $content, which holds every
# argument, the files they name, and standard input, plus the strings of the --input JSON body,
# decoded so a \u-escaped name is seen as itself. Returns 1 with graphql_error set when the body
# cannot be read as a JSON query.
write_graphql_doc() {
        local source
        cp "$content" "$work/graphql" || {
                graphql_error="could not record the GraphQL document"
                return 1
        }
        [[ -n $api_input ]] || return 0
        source=$(readable_path "$api_input") || {
                graphql_error="the GraphQL input could not be read"
                return 1
        }
        "$jq" -er 'if type == "object" and (.query | type) == "string" then .. | strings else error("invalid body") end' \
                <"$source" >>"$work/graphql" 2>/dev/null || {
                        graphql_error="the GraphQL input is not a readable JSON query"
                        return 1
                }
}

# Agent policy for gh api: the options must parse, field files must be readable, REST writes must
# be on the allowlist, and a GraphQL document must not merge or delete.
check_agent_api() {
        local i value seg n allowed
        ((api_ok)) || block "$api_error"
        for i in "${!api_field_values[@]}"; do
                value=${api_field_values[i]}
                if is_typed_field "${api_field_options[i]}" && [[ ${value#*=} == @* ]]; then
                        readable_path "${value#*=@}" >/dev/null || block "gh api field file could not be read"
                fi
        done
        if is_graphql; then
                ((api_typed_placeholder == 0)) || block "GraphQL typed-field placeholders cannot be verified; use a literal raw field"
                [[ $api_endpoint != *\?* ]] || block "GraphQL query strings cannot be verified; use a query field or JSON input"
                write_graphql_doc || block "$graphql_error"
                grep -qE '(^|[^A-Za-z0-9_])(mergePullRequest|enablePullRequestAutoMerge|enqueuePullRequest|mergeBranch|deleteRepository)([^A-Za-z0-9_]|$)' "$work/graphql"
                case $? in
                0) block "GraphQL merge, auto-merge, merge queue, and repository deletion are not allowed" ;;
                1) ;;
                *) block "the GraphQL check did not complete" ;;
                esac
        elif [[ $api_method != GET && $api_method != HEAD ]]; then
                seg='[A-Za-z0-9_{}-][A-Za-z0-9_.{}-]*'
                n='[0-9]+'
                allowed="^repos/$seg/$seg/(pulls|issues)(/$n(/(comments|reviews|requested_reviewers|labels|assignees))?)?$"
                allowed+="|^repos/$seg/$seg/pulls/$n/(comments/$n/replies|reviews/$n(/events)?)$"
                allowed+="|^repos/$seg/$seg/(pulls|issues)/comments/$n$"
                allowed+="|^repos/$seg/$seg/git/(refs|tags)$"
                [[ $api_path =~ $allowed ]] || block "the REST write endpoint is not on the agent allowlist; ask the user"
        fi
}

# Text gh can build from git: commit messages (pr create --fill and its spellings) and tag messages
# (release --notes-from-tag). Read whenever the subcommand could use them, since matching the flags
# misses combined shorthands like -fd. Outside a repository there is nothing to read and gh fails
# anyway.
collect_git_text() {
        if [[ ${1-} == pr && " $* " == *" create "* ]]; then
                "$git" log -n 100 --format=%B >>"$content" 2>/dev/null
        fi
        if [[ ${1-} == release && (" $* " == *" create "* || " $* " == *" edit "*) ]]; then
                "$git" tag -l --format='%(contents)' >>"$content" 2>/dev/null
        fi
}

# Adds each line of $1 to the caller's secrets. Lines of at least 16 characters: shorter ones (a
# placeholder, "true", a blank line in a multi-line value) would block ordinary text.
add_secret() {
        local line
        while IFS= read -r line; do
                ((${#line} >= 16)) && secrets+=("$line")
        done <<<"$1"
}

# Refuses when $content holds the value of a credential this machine holds: every gh account's
# token and every environment variable named like a secret.
check_held_secrets() {
        local secrets=() host name held line s
        while read -r host name; do
                held=$("$real_gh" auth token -h "$host" -u "$name" 2>/dev/null) ||
                        block "could not read the token of $name on $host to check against it"
                add_secret "$held"
        done < <(hosts_accounts)
        # `export -p` rather than `compgen -e`: the non-interactive bash this runs under is built without
        # programmable completion, so compgen does not exist.
        shopt -s nocasematch
        while IFS= read -r line; do
                [[ $line =~ ^declare\ -x\ ([A-Za-z_][A-Za-z0-9_]*)= ]] || continue
                name=${BASH_REMATCH[1]}
                [[ $name =~ (TOKEN|SECRET|PASSWORD|PASSWD|API_?KEY|PRIVATE_?KEY|CREDENTIAL) ]] && add_secret "${!name}"
        done < <(export -p)
        shopt -u nocasematch
        for s in "${secrets[@]+"${secrets[@]}"}"; do
                # The value goes in on stdin rather than argv, where `ps` would show it.
                grep -aqF -f - "$content" <<<"$s"
                case $? in
                0) block "what gh would send contains the value of a credential held on this machine. The value is not shown." ;;
                1) ;;
                *) block "the credential check did not complete" ;;
                esac
        done
}

check_gitleaks() {
        local report status rules
        # Leaving the caller's directory keeps a .gitleaksignore there from applying.
        report=$(cd / && "$gitleaks" stdin --no-banner --no-color --redact --log-level error \
                --ignore-gitleaks-allow --exit-code 10 --report-format json --report-path - \
                --config "$gitleaks_config" <"$content")
        status=$?
        if ((status == 10)); then
                rules=$(printf '%s' "$report" | "$jq" -r '[.[].RuleID] | unique | join(", ")' 2>/dev/null)
                block "gitleaks found a secret (${rules:-unknown rule}) in what gh would send. The value is not shown."
        elif ((status != 0)); then
                block "the secret scan did not complete (gitleaks exit $status), so nothing was sent"
        fi
}

invoke_gh() {
        if [[ -n ${stdin_copy-} ]]; then
                "$real_gh" "$@" <"$stdin_copy"
        else
                "$real_gh" "$@"
        fi
}

# The first argument after the command that is not an option, skipping the values of the options
# gh takes before a subcommand.
subcommand_of() {
        local arg prev=""
        for arg in "${@:2}"; do
                case $prev in -R | --repo | --hostname)
                        prev=""
                        continue
                        ;;
                esac
                [[ $arg == -* ]] || {
                        printf '%s' "$arg"
                        return 0
                }
                prev=$arg
        done
}

# Whether running the command again cannot change anything: REST GET and HEAD, GraphQL without a
# mutation, gh search, and the view, list, status, diff, and checks subcommands without --watch or
# --web. Anything the guard cannot classify counts as a write.
is_read_only() {
        local arg
        case ${1-} in
        search) return 0 ;;
        api)
                ((api_ok)) || return 1
                # A retry sends every other account's token; only GitHub's API gets them.
                [[ $api_endpoint != *://* || $api_endpoint == https://api.github.com/* ]] || return 1
                if is_graphql; then
                        [[ $api_endpoint != *\?* ]] && write_graphql_doc || return 1
                        grep -qE '(^|[^A-Za-z0-9_])mutation([^A-Za-z0-9_]|$)' "$work/graphql"
                        (($? == 1))
                        return
                fi
                [[ $api_method == GET || $api_method == HEAD ]]
                return
                ;;
        pr | issue | repo | release | run | workflow | label | gist | ruleset | project)
                case $(subcommand_of "$@") in view | list | status | diff | checks) ;; *) return 1 ;; esac
                for arg in "${@:2}"; do
                        case $arg in --watch | --watch=* | --web | --web=*) return 1 ;; esac
                        # -w and bundles such as -cw; a glued value containing w also lands here, which
                        # only costs the retry.
                        [[ $arg =~ ^-[A-Za-z]*w ]] && return 1
                done
                return 0
                ;;
        esac
        return 1
}

# gh's ways of saying the target does not exist for this token: GraphQL's NOT_FOUND, REST's 404,
# and search's refusal of owners it cannot see.
hidden_from_account() {
        grep -qE 'Could not resolve to a|\(HTTP 404\)|cannot be searched either because the resources do not exist' "$1"
}

# Prints one line to standard error naming the account the guard chose for this failed run, why,
# the accounts tried ($@), and how to choose another. Says nothing when one account is logged in.
report_account() {
        local why tried="" shown
        ((${#logged_in[@]} > 1)) || return 0
        # The owner can come from -R or the origin remote unchecked; keep control bytes off the terminal.
        shown=${owner//[^A-Za-z0-9._-]/?}
        shown=${shown:0:64}
        if [[ $account_source == owner ]]; then
                why="the account for owner $shown"
        elif ((${#named_owners[@]} > 1)); then
                why="the default account; the command names several owners: ${named_owners[*]}"
        elif [[ -n $owner ]]; then
                why="the default account; no logged-in account is named after owner $shown"
        else
                why="the default account; no repository owner was found in the command or the origin remote"
        fi
        (($# < 2)) || tried="; also tried ${*:2}"
        printf 'gh-secret-guard: gh ran as %s (%s)%s. If the target exists, rerun with GH_ACCOUNT=<login>, one of: %s\n' \
                "$1" "$why" "$tried" "${logged_in[*]}" >&2
}

# Runs a read as the chosen account and, when the target is hidden from it, as each other logged-in
# account. Shows only the first successful run, so the caller sees what one run as the right
# account would have shown; when none succeeds, shows the first run and report_account.
run_read_as_each_account() {
        local status tried=("$account") name token
        invoke_gh "$@" >"$work/out" 2>"$work/err"
        status=$?
        if ((status != 0)) && hidden_from_account "$work/err"; then
                for name in "${logged_in[@]}"; do
                        [[ $name == "$account" ]] && continue
                        token=$(token_of "$name") && [[ -n $token ]] || continue
                        tried+=("$name")
                        export GH_TOKEN=$token
                        if invoke_gh "$@" >"$work/retry-out" 2>"$work/retry-err"; then
                                cat "$work/retry-out"
                                cat "$work/retry-err" >&2
                                exit 0
                        fi
                done
        fi
        cat "$work/out"
        cat "$work/err" >&2
        ((status == 0)) || report_account "${tried[@]}"
        exit "$status"
}

# Runs gh. When the guard chose the account itself, a read whose output goes to no terminal is
# retried as the other accounts (run_read_as_each_account); any other failure is followed by
# report_account. Capturing a terminal's output would lose its progress and prompts, and standard
# input can be replayed only when it was copied.
run_gh() {
        local status
        if [[ $account_source == owner || $account_source == default ]]; then
                if ((${#logged_in[@]} > 1)) && [[ ! -t 1 && ! -t 2 ]] &&
                        { ((${reads_stdin:-0} == 0)) || [[ -n ${stdin_copy-} ]]; } && is_read_only "$@"; then
                        run_read_as_each_account "$@"
                fi
                invoke_gh "$@"
                status=$?
                ((status == 0)) || report_account "$account"
                exit "$status"
        fi
        invoke_gh "$@"
        exit
}

api_ok=0
((agent)) && check_agent_command "$@"
[[ "${1-} ${2-}" == "auth git-credential" ]] && serve_git_credential "$@"
[[ "${1-} ${2-}" == "auth token" ]] && print_directory_token "$@"
case "${1-}" in
"" | auth | help | completion | version | --version | -h | --help)
        exec "$real_gh" "$@"
        ;;
esac
[[ ${1-} == api ]] && parse_api_args "${@:2}" && api_ok=1
find_target_owner "$@"
use_account_for "$owner"
# secret carries credentials by design, so what it sends is not scanned.
[[ ${1-} == secret ]] && run_gh "$@"
# An alias runs later with arguments this guard never sees.
[[ ${1-} == alias && (${2-} == set || ${2-} == import) ]] && block "gh aliases are not allowed; run the full command"

collect_outgoing "$@"
((agent)) && [[ ${1-} == api ]] && check_agent_api
collect_git_text "$@"
check_held_secrets
check_gitleaks
run_gh "$@"
