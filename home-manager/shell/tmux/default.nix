{
  config,
  options,
  pkgs,
  nurPkgs,
  ...
}:
let
  d = import ../../../shared/dracula-roles.nix { inherit config options pkgs; };
  shell =
    if pkgs.stdenv.hostPlatform.isDarwin then
      "/bin/zsh"
    else if config.programs.fish.enable then
      "${pkgs.fish}/bin/fish"
    else
      "${pkgs.zsh}/bin/zsh";
in
{
  programs.tmux.enable = true;
  programs.tmux.terminal = "xterm-256color";
  programs.tmux.baseIndex = 1;
  programs.tmux.escapeTime = 1;
  programs.tmux.historyLimit = 999999999;
  programs.tmux.keyMode = "vi";
  programs.tmux.prefix = "C-q";
  programs.tmux.secureSocket = true;
  programs.tmux.shell = shell;
  programs.tmux.disableConfirmationPrompt = true;

  programs.tmux.plugins = with pkgs; [
    tmuxPlugins.open
    tmuxPlugins.sensible
    tmuxPlugins.urlview
    tmuxPlugins.pain-control
    nurPkgs.tmux-dart
    tmuxPlugins.resurrect
    {
      plugin = tmuxPlugins.continuum;
      extraConfig = ''
        set -g @continuum-restore 'on'
      '';
    }
    {
      plugin = tmuxPlugins.dracula;
      extraConfig = ''
        # Powerline with rounded separators (pill style)
        set -g @dracula-show-powerline true
        set -g @dracula-show-left-sep ""
        set -g @dracula-show-right-sep ""
        set -g @dracula-transparent-powerline-bg true

        # Left icon: session name
        set -g @dracula-show-left-icon " #S"
        set -g @dracula-left-icon-padding 1

        set -g @dracula-plugins "git"
        set -g @dracula-show-flags true
        set -g @dracula-show-empty-plugins false

        # Git widget (branch name only)
        set -g @dracula-git-disable-status true
        set -g @dracula-git-show-current-symbol ""
        set -g @dracula-git-show-diff-symbol ""
        set -g @dracula-git-no-repo-message ""
        set -g @dracula-git-show-remote-status false
        set -g @dracula-git-colors "light_purple dark_gray"

        # Every palette entry the plugin uses, from Stylix; green and yellow take purple to
        # quiet the status line.
        set -g @dracula-colors "white='#${d.foreground}' gray='#${d.selection}' dark_gray='#${d.background}' light_purple='#${d.purple}' dark_purple='#${d.comment}' cyan='#${d.cyan}' green='#${d.purple}' orange='#${d.orange}' red='#${d.red}' pink='#${d.pink}' yellow='#${d.purple}'"

        set -g @dracula-border-contrast true
      '';
    }
  ];

  programs.tmux.extraConfig = ''
    set-option -g default-command "${if config.programs.fish.enable then shell else "exec ${shell} -l"}"
    set-option -g display-panes-time 15000
    set-option -g status-position top
    set-option -g status-interval 1

    # OSC 52 clipboard integration for proper UTF-8/Japanese text handling
    set-option -s set-clipboard on

    # Disable focus events to prevent escape sequences (overrides sensible plugin)
    set-option -g focus-events off

    # OSC 10/11/12 passthrough for active pane only (prevents escape sequence leaks)
    set-option -g allow-passthrough all

    bind-key C-g display-panes

    bind -n WheelUpPane if-shell -F -t = "#{mouse_any_flag}" "send-keys -M" "if -Ft= '#{pane_in_mode}' 'send-keys -M' 'copy-mode -e'"

    bind-key -T copy-mode-vi v     send-keys -X begin-selection
    bind-key -T copy-mode-vi y     send-keys -X copy-selection-and-cancel
    bind-key -T copy-mode-vi Enter send-keys -X copy-selection-and-cancel
  '';
}
