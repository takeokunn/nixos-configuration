{ lib }:
rec {
  commandNames =
    ai-prompts:
    builtins.attrNames (
      lib.filterAttrs (_: type: type == "directory") (builtins.readDir "${ai-prompts}/commands")
    );

  # Where the Open Design launchd agent (home-manager/ai-tools/open-design) serves its daemon.
  openDesign = {
    host = "127.0.0.1";
    port = 7456;
    # MCP tools that delete project data irreversibly; Claude Code denies them and Codex drops them.
    destructiveMcpTools = [
      "delete_project"
      "delete_file"
    ];
    # Read-only MCP tools, allowed so headless `claude -p` can use them. list_plugins is left out: its
    # result (several hundred plugins) exceeds the MCP tool output limit.
    readOnlyMcpTools = [
      "list_projects"
      "list_skills"
      "list_agents"
      "list_files"
      "get_project"
      "get_file"
      "get_artifact"
      "get_active_context"
      "get_run"
      "search_files"
    ];
  };

  mcpServers =
    { nurPkgs, isDarwin }:
    {
      ast-grep = {
        command = "${nurPkgs.ast-grep-mcp}/bin/ast-grep-server";
      };
    }
    # Open Design runs on Darwin only. `od mcp` proxies to the running daemon rather than starting one.
    // lib.optionalAttrs isDarwin {
      open-design = {
        command = lib.getExe nurPkgs.open-design;
        args = [
          "mcp"
          "--daemon-url"
          "http://${openDesign.host}:${toString openDesign.port}"
        ];
      };
    };

  # Handed to Claude Code as NODE_EXTRA_CA_CERTS from two places: the claude wrapper
  # (home-manager/ai-tools/claude-code/default.nix) and the managed-settings env
  # (shared/claude-code-managed-settings.nix at the repository root).
  claudeCodeCaBundle = "/etc/ssl/certs/ca-certificates.crt";

  # Removed from the environment of Claude Code and Codex by their wrappers. Interactive fish puts a
  # gh token into NIX_CONFIG (home-manager/vcs/gh/default.nix), and an agent launched from that shell
  # would otherwise hand it and any GitHub token to every command it runs. CLAUDE_CODE_MESSAGING_TOKEN
  # is left alone: the host app needs it.
  # GitHub owners whose repositories the agents treat as the user's own: Codex trusts their ghq
  # checkouts (codex/ghq-trust.sh), and block-destructive-git lets a push to their default branch
  # through without the override prefix.
  trustedGithubOwners = [
    "takeokunn"
    "nerima-lisp"
    "nerima-games"
    "miseura"
  ];

  agentScrubbedEnvNames = [
    "NIX_CONFIG"
    "GH_TOKEN"
    "GITHUB_TOKEN"
    "GH_ENTERPRISE_TOKEN"
    "GITHUB_ENTERPRISE_TOKEN"
  ];

  # Avoid :* forms because Codex's denyPatternToTokens cannot enforce them. Skip a glob when another
  # covers it already (`rm -rf ~*` covers `rm -rf ~/.ssh*`).
  #
  # Git writes are denied and read-only git is not: agents use jj for every VCS write. Prefix lists miss
  # commands run as `/usr/bin/git`, `env git`, or `bash -c 'git ...'`, and writes whose words begin a
  # read (`git tag v1`, `git config k v`, `git branch x` vs `git tag -l`, `git config --get`,
  # `git branch --list`). block-destructive-git covers both for Claude Code and Codex by allowing only
  # read-only subcommands.
  #
  # The gh wrapper guards GitHub operations and alias/extension execution. Keep token-output
  # prefix denials as an additional Claude Code boundary.
  gitWriteSubcommands = [
    "commit"
    "commit-tree"
    "push"
    "reset"
    "checkout"
    "switch"
    "rebase"
    "merge"
    "stash push"
    "stash pop"
    "stash apply"
    "stash drop"
    "stash clear"
    "clean"
    "restore"
    "add"
    "rm"
    "mv"
    "pull"
    "clone"
    "init"
    "am"
    "apply"
    "cherry-pick"
    "revert"
    "tag -d"
    "tag -a"
    "tag -f"
    "tag --delete"
    "branch -d"
    "branch -D"
    "branch -m"
    "branch -M"
    "branch -f"
    "branch -c"
    "branch --delete"
    "update-ref"
    "gc"
    "prune"
    "bisect"
    "submodule"
    "filter-branch"
    "reflog expire"
    "reflog delete"
    "worktree add"
    "worktree remove"
    "worktree move"
    "worktree prune"
    "remote add"
    "remote remove"
    "remote set-url"
    "config --add"
    "config --unset"
    "notes"
    "symbolic-ref"
    "update-index"
    "read-tree"
    "hash-object"
    "sparse-checkout"
    "checkout-index"
    "format-patch"
  ];

  # Subcommands that never write the working tree, the index, or a local branch. Codex uses them to
  # drop a deny prefix that would also forbid a read. `fetch` only updates remote-tracking refs when
  # block-destructive-git vets its URL, option, and refspec forms. Claude Code and Codex run that hook.
  gitReadSubcommands = [
    "fetch"
    "status"
    "log"
    "diff"
    "show"
    "blame"
    "rev-parse"
    "ls-files"
    "ls-tree"
    "ls-remote"
    "merge-base"
    "rev-list"
    "cat-file"
    "grep"
    "describe"
    "shortlog"
    "name-rev"
    "for-each-ref"
    "show-ref"
    "count-objects"
    "check-ignore"
    "remote -v"
    "remote show"
    "remote get-url"
    "config --get"
    "config --get-all"
    "branch --list"
    "branch --show-current"
    "tag -l"
    "tag --list"
    "stash list"
    "worktree list"
    "--version"
  ];

  # A bare `git stash` pushes, and `git push` with no arguments pushes the current branch, so each
  # subcommand is denied with and without arguments. The `-C dir` and `-c k=v` forms are the global
  # options agents add most; Claude Code matches `*` at any position, Codex lists the
  # non-prefix forms as unenforced.
  gitWriteDenyPatterns = [
    "git stash"
  ]
  ++ lib.concatMap (sub: [
    "git ${sub}"
    "git ${sub} *"
    "git -C * ${sub}"
    "git -C * ${sub} *"
    "git -c * ${sub}"
    "git -c * ${sub} *"
  ]) gitWriteSubcommands;

  # System subdirectories of /var (macOS and Linux) that `rm -rf` must not reach. /var/folders and
  # /var/tmp are left out on purpose: they hold per-user temp files that agents clean up routinely.
  varSystemDirs = [
    "account"
    "agentx"
    "at"
    "audit"
    "backups"
    "boot"
    "cache"
    "containers"
    "crash"
    "db"
    "dextcores"
    "dirs_cleaner"
    "empty"
    "games"
    "install"
    "jabberd"
    "lib"
    "local"
    "lock"
    "log"
    "logs"
    "ma"
    "mail"
    "msgs"
    "netboot"
    "networkd"
    "OOPJit"
    "opt"
    "personalized_factory"
    "protected"
    "root"
    "rpc"
    "run"
    "select"
    "sntpd"
    "spool"
    "vm"
    "www"
    "yp"
  ];

  # `rm -rf /*` cannot be listed: a Claude Code glob `*` also matches `/tmp/x`, which
  # agents delete routinely. Every top-level directory except /tmp, /private/tmp, and /var/folders is
  # listed instead, with `*` so paths below it are covered (relative paths pass). /Users and /home are
  # not listed: `*` would also cover worktrees under a home directory, so a regex rule in
  # ai-prompts/hooks/rules.toml denies them down to a home directory's direct children. That rule also
  # catches the literal `/*`, `/`, `~`, and `$HOME/*` forms for Claude Code.
  bashDenyPatterns = [
    "rm -rf /"
    "rm -rf //*"
    "rm -rf /bin*"
    "rm -rf /sbin*"
    "rm -rf /etc*"
    "rm -rf /usr*"
    "rm -rf /System*"
    "rm -rf /Library*"
    "rm -rf /Applications*"
    "rm -rf /nix*"
    "rm -rf /opt*"
    "rm -rf /boot*"
    "rm -rf /lib*"
    "rm -rf /root*"
    "rm -rf /dev*"
    "rm -rf /proc*"
    "rm -rf /sys*"
    "rm -rf /Volumes*"
    "rm -rf /cores*"
    "rm -rf /srv*"
    "rm -rf /mnt*"
    "rm -rf /media*"
    "rm -rf /var"
    "rm -rf /var/"
    "rm -rf /private"
    "rm -rf /private/"
    "rm -rf /private/var"
    "rm -rf /private/var/"
    "rm -rf /private/etc*"
  ]
  ++ map (d: "rm -rf /var/${d}*") varSystemDirs
  ++ map (d: "rm -rf /private/var/${d}*") varSystemDirs
  ++ [
    "rm -rf ~*"
    "rm -rf $HOME*"
    "sudo rm -*"
    "chmod 777 /*"
    "chmod -R 777 /*"
    "dd if=*"
    "mkfs.*"
    "fdisk *"
    "format -*"
    "shutdown *"
    "reboot *"
    "halt *"
    "poweroff *"
    "killall *"
    "pkill -*"
    "nc -l -*"
    "ncat -l -*"
    "netcat -l -*"
    # A trailing ` *` also matches the bare command in Claude Code and is the form Codex's
    # denyPatternToTokens turns into a prefix rule. The two status patterns have a mid-pattern `*`,
    # so Codex drops them; shared/codex-managed-settings.nix adds their prefix forms.
    "gh auth token *"
    "gh auth status *-t*"
    "gh auth status *--show-token*"
    "gh auth git-credential *"
    "gh config get oauth_token *"
    "security find-generic-password *"
    "security find-internet-password *"
    "security dump-keychain *"
    "security export *"
  ]
  ++ gitWriteDenyPatterns;

  # The catalog of guardrail scripts, not the wiring. Both Codex and Claude Code wire every name here.
  guardrailHookNames = [
    "block-destructive-git"
  ];

  agentIsReadOnly =
    frontmatterLines:
    let
      tools =
        prefix:
        let
          line = lib.findFirst (lib.hasPrefix prefix) null frontmatterLines;
        in
        if line == null then null else map lib.trim (lib.splitString "," (lib.removePrefix prefix line));
      allowed = tools "tools:";
      denied = tools "disallowedTools:";
    in
    lib.all
      (
        tool:
        (allowed != null && !(builtins.elem tool allowed)) || (denied != null && builtins.elem tool denied)
      )
      [
        "Write"
        "Edit"
        "NotebookEdit"
      ];

  parseFrontmatter =
    content:
    let
      lines = lib.splitString "\n" content;
      len = builtins.length lines;
      findClosing =
        i:
        if i >= len then
          null
        else if builtins.elemAt lines i == "---" then
          i
        else
          findClosing (i + 1);
      closingIndex = findClosing 1;
    in
    assert lib.hasPrefix "---" (builtins.head lines);
    assert closingIndex != null;
    {
      frontmatterLines = lib.sublist 1 (closingIndex - 1) lines;
      body = lib.concatStringsSep "\n" (lib.drop (closingIndex + 1) lines);
    };

  decodeFrontmatterScalar =
    value: if lib.hasPrefix "\"" value then builtins.fromJSON value else value;

  findLineWithPrefix =
    prefix: lines:
    let
      found = lib.findFirst (l: lib.hasPrefix prefix l) null lines;
    in
    assert found != null;
    found;
}
