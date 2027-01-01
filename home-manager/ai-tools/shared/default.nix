{ lib }:
rec {
  # Claude Code slash commands, from the claude-code target of github:takeokunn/ai-prompts.
  commandNames =
    ai-prompts:
    map (lib.removeSuffix ".md") (
      builtins.attrNames (
        lib.filterAttrs (name: type: type == "regular" && lib.hasSuffix ".md" name) (
          builtins.readDir "${ai-prompts}/claude-code/commands"
        )
      )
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

  slite = {
    destructiveMcpTools = [
      "archive-note"
      "remove-blocks"
    ];
  };

  clickup = {
    destructiveMcpTools = [
      "clickup_delete_task"
      "clickup_delete_comment"
      "clickup_delete_chat_message"
      "clickup_merge_tasks"
    ];
  };

  nixMcpServers =
    {
      mcp-servers-nix,
      pkgs,
      homeDirectory,
    }:
    (mcp-servers-nix.lib.evalModule pkgs {
      imports = [ (browserMcpModule { inherit homeDirectory; }) ];
      programs.slite.enable = true;
      programs.clickup.enable = true;
    }).config.settings.servers;

  # Tool names of nshell's `run`: Codex and a user-configured server, then Claude Code's "hm" plugin.
  nshellToolMatcher = "^mcp__(plugin_hm_)?nshell__run$";

  # Longest wait of a nshell tool call, above the 20 minutes a run may ask for. Claude Code would
  # otherwise cut it at MCP_TOOL_TIMEOUT, Codex at its own default.
  nshellTimeouts = {
    claude.timeout = 1260000;
    codex.tool_timeout_sec = 1260;
  };

  # `nshell --mcp` behind hooks/nshell-mcp-proxy.py, which redacts results and keeps each run on its
  # own. Only for an agent whose PreToolUse hooks cover nshellToolMatcher.
  mkNshellMcpProxy =
    {
      pkgs,
      nshellPackage,
      agent,
      # Where the system modules put the hooks on `run`. The proxy drops --approve without them.
      policy ?
        {
          claude =
            if pkgs.stdenv.hostPlatform.isDarwin then
              "/Library/Application Support/ClaudeCode/managed-settings.json"
            else
              "/etc/claude-code/managed-settings.json";
          codex = "/etc/codex/requirements.toml";
        }
        .${agent},
    }:
    let
      redactor = pkgs.writeShellScript "nshell-redact" ''
        PATH=${pkgs.jq}/bin:$PATH exec ${pkgs.bash}/bin/bash ${../ai-prompts/hooks/redact-secrets.sh} filter
      '';
    in
    pkgs.writeShellScriptBin "nshell-mcp-proxy" ''
      exec ${pkgs.python3}/bin/python3 -I ${../ai-prompts/hooks/nshell-mcp-proxy.py} \
        --agent ${lib.escapeShellArg agent} --redactor ${redactor} \
        --policy ${lib.escapeShellArg (toString policy)} --matcher ${lib.escapeShellArg nshellToolMatcher} \
        ${
          lib.concatMapStringsSep " " (name: "--scrub ${lib.escapeShellArg name}") agentScrubbedEnvNames
        } \
        -- ${nshellPackage}/bin/nshell "$@"
    '';

  mcpServers =
    {
      nurPkgs,
      isDarwin,
      nshell,
      # `{ pkgs, agent }` for Claude Code and Codex, which run nshell's sh input without asking.
      # Other agents have no hooks on it, so their server keeps asking.
      guardedNshell ? null,
    }:
    {
      ast-grep = {
        command = "${nurPkgs.ast-grep-mcp}/bin/ast-grep-server";
      };
    }
    // lib.optionalAttrs (nshell.enable or false) {
      nshell =
        if guardedNshell == null then
          {
            command = "${nshell.package}/bin/nshell";
            args = [ "--mcp" ];
          }
        else
          {
            command = "${
              mkNshellMcpProxy {
                inherit (guardedNshell) pkgs agent;
                nshellPackage = nshell.package;
              }
            }/bin/nshell-mcp-proxy";
            args = [
              "--mcp"
              "--approve"
              "confirm"
            ];
          }
          // nshellTimeouts.${guardedNshell.agent};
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

  # Relative to the home directory. Holds session cookies, so ai-tools/default.nix creates it mode 600.
  playwrightStorageState = ".local/state/playwright-mcp/storage.json";

  # mcp-servers-nix module for the browser servers. Playwright MCP's default persistent profile is
  # keyed by workspace path, so every new worktree started with an empty, logged-out profile;
  # --isolated keeps the profile in memory and --storage-state seeds it from a file saved with
  # `nix run nixpkgs#playwright-test -- open --channel chrome --save-storage <file> <url>`.
  # chrome-devtools attaches to the user's running Chrome (remote debugging enabled at
  # chrome://inspect/#remote-debugging) for sites behind Google SSO.
  browserMcpModule =
    { homeDirectory }:
    {
      programs.playwright = {
        enable = true;
        args = [
          "--isolated"
          "--storage-state"
          "${homeDirectory}/${playwrightStorageState}"
        ];
      };
      programs.chrome-devtools.enable = true;
      # The server module always passes --executable-path, which chrome-devtools-mcp rejects next to
      # --autoConnect. The two --no-* flags keep page URLs and usage data from being sent to Google.
      settings.servers.chrome-devtools.args = lib.mkForce [
        "--autoConnect"
        "--no-usage-statistics"
        "--no-performance-crux"
      ];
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
    "neriba-works"
    "miseura"
    "takeokunn-private"
  ];

  # Codex's shell_environment_policy.exclude, also applied to the variables forwarded to nshell.
  codexEnvExclude = [
    "NIX_CONFIG"
    "GH_*"
    "GITHUB_*"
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

  # Antigravity's mcp_config.json accepts only static headers, so a stdio bridge reads the token at
  # connection time through headersHelper and keeps it out of mcp_config.json, argv, and agy's env.
  mkGbrainMcpStdio =
    {
      pkgs,
      jq,
      coreutils,
      headersHelper,
      mcpRemoteBin,
      url,
      defaultStateHome,
    }:
    pkgs.writeShellScript "gbrain-mcp-stdio" ''
      set -euo pipefail
      umask 077
      header_json=$(${headersHelper})
      AUTH_HEADER=$(${jq}/bin/jq -er '.Authorization' <<<"$header_json")
      case "$AUTH_HEADER" in
        "Bearer gbrain_"*)
          token=''${AUTH_HEADER#"Bearer "}
          case "$token" in
            gbrain_ | *[!A-Za-z0-9_-]*)
              echo "gbrain-mcp-stdio: malformed token from headersHelper" >&2
              exit 1
              ;;
          esac
          ;;
        *)
          echo "gbrain-mcp-stdio: unexpected Authorization header from headersHelper" >&2
          exit 1
          ;;
      esac
      export AUTH_HEADER
      state_home=''${XDG_STATE_HOME:-}
      if [ -z "$state_home" ]; then
        state_home=${lib.escapeShellArg defaultStateHome}
      fi
      export MCP_REMOTE_CONFIG_DIR="$state_home/gbrain-mcp-remote"
      ${coreutils}/bin/mkdir -p "$MCP_REMOTE_CONFIG_DIR"
      ${coreutils}/bin/chmod 700 "$MCP_REMOTE_CONFIG_DIR"
      exec ${lib.escapeShellArg mcpRemoteBin} ${lib.escapeShellArg url} \
        --allow-http \
        --no-oauth \
        --transport http-only \
        --header 'Authorization:''${AUTH_HEADER}'
    '';

  # CODEX_HOME sits in the wrapper as well as home.sessionVariables so callers outside a login shell
  # (launchd services and GUI orchestrators) resolve the XDG config directory instead of ~/.codex.
  mkCodexWrapper =
    {
      pkgs,
      makeWrapper,
      version,
      codexPkg,
      codexGhqTrust,
      codexForcedFlags,
      codexHome,
      # Codex starts an MCP server with only HOME, PATH, SHELL, and TMPDIR. With this, the nshell
      # server gets the names of the variables its shell commands get. The names go on the command
      # line only where config.toml declares the server: `env_vars` alone is an invalid transport
      # and stops Codex from starting.
      forwardEnvToNshell ? false,
    }:
    pkgs.symlinkJoin {
      name = "codex-${version}";
      paths = [ codexPkg ];
      nativeBuildInputs = [ makeWrapper ];
      postBuild = ''
        rm $out/bin/codex
        makeWrapper ${codexGhqTrust} $out/bin/codex \
          --run ${lib.escapeShellArg ''
            if [ -z "''${CODEX_HOME:-}" ]; then
              export CODEX_HOME=${lib.escapeShellArg codexHome}
            fi''} \
          --add-flags ${lib.escapeShellArg "${codexPkg}/bin/codex ${lib.escapeShellArgs codexForcedFlags}"} ${
            lib.concatMapStringsSep " " (name: "--unset ${lib.escapeShellArg name}") agentScrubbedEnvNames
          } ${lib.optionalString forwardEnvToNshell "--run ${lib.escapeShellArg ''
            if [[ " $* " != *" --ignore-user-config "* ]] &&
              ${pkgs.gnugrep}/bin/grep -qsxF '[mcp_servers.nshell]' "$CODEX_HOME/config.toml"; then
              nshell_env=
              while IFS= read -r -d ''' entry; do
                name=''${entry%%=*}
                case ''${name^^} in ${lib.concatStringsSep " | " codexEnvExclude}) continue ;; esac
                if [[ $name =~ ^[A-Za-z_][A-Za-z0-9_]*$ ]]; then nshell_env+="\"$name\","; fi
              done < <(${pkgs.coreutils}/bin/env -0)
              set -- -c "mcp_servers.nshell.env_vars=[$nshell_env]" "$@"
            fi''}"}
      '';
    };

  # The catalog of guardrail scripts, not the wiring. Both Codex and Claude Code wire every name here.
  guardrailHookNames = [
    "block-destructive-git"
  ];
}
