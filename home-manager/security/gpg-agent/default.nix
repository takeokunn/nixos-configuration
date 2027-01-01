{ config, pkgs, ... }:
let
  lib = pkgs.lib;
  gpgconf = "${config.programs.gpg.package}/bin/gpgconf";
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
in
{
  home.sessionVariables.SSH_AUTH_SOCK = "$HOME/.gnupg/S.gpg-agent.ssh";

  services.gpg-agent.enable = true;
  services.gpg-agent.pinentry.package = pkgs.pinentry-curses;
  services.gpg-agent.defaultCacheTtl = 60 * 60 * 24;
  services.gpg-agent.defaultCacheTtlSsh = 60 * 60 * 24;
  services.gpg-agent.maxCacheTtl = 60 * 60 * 24;
  services.gpg-agent.maxCacheTtlSsh = 60 * 60 * 24;
  services.gpg-agent.enableSshSupport = true;
  services.gpg-agent.enableExtraSocket = true;

  # gpgconf starts a detached agent that owns its sockets. launchd only runs the launcher.
  launchd.agents.gpg-agent.config = lib.mkIf isDarwin {
    ProgramArguments = lib.mkForce [
      "/bin/sh"
      "-c"
      "/bin/wait4path /nix/store && exec ${gpgconf} --launch gpg-agent"
    ];
    KeepAlive = lib.mkForce null;
    Sockets = lib.mkForce null;
  };

  home.activation.restartGpgAgent = lib.mkIf isDarwin {
    after = [ "setupLaunchAgents" ];
    before = [ ];
    data = ''
      run ${gpgconf} --kill gpg-agent
      run ${gpgconf} --launch gpg-agent
    '';
  };

  # Backup: fish-specific SSH_AUTH_SOCK initialization
  programs.fish.interactiveShellInit = ''
    set -x SSH_AUTH_SOCK $(gpgconf --list-dirs agent-ssh-socket)
  '';
}
