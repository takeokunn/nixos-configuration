{
  config,
  lib,
  pkgs,
  emacsPkg,
  org-babel,
  ...
}:
let
  tangle = org-babel.lib.tangleOrgBabel { languages = [ "emacs-lisp" ]; };
  inherit (config.stylix) fonts;
  c = config.lib.stylix.colors.withHashtag;
  # The accent at 22% over ground (base00), precomputed: Emacs faces take no alpha.
  selection = "#494161";
in
{
  programs.agent-skills.sources.emacs-lisp.path = ./skills;
  programs.agent-skills.sources.emacs-lisp.filter.maxDepth = 1;
  programs.agent-skills.skills.enableAll = [ "emacs-lisp" ];

  xdg.desktopEntries.emacsclient-gui = lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
    name = "Emacs (Client)";
    genericName = "Text Editor";
    exec = "emacsclient -c -a emacs %F";
    icon = "emacs";
    type = "Application";
    categories = [
      "Development"
      "TextEditor"
    ];
    mimeType = [
      "text/plain"
      "text/x-makefile"
    ];
    startupNotify = true;
  };

  home.sessionVariables.EDITOR = lib.mkForce "emacsclient -t";
  home.sessionVariables.VISUAL = lib.mkForce "emacsclient -c";

  home.file.".emacs.d/init.el".text = tangle (builtins.readFile ./elisp/init.org);
  home.file.".emacs.d/early-init.el".text = tangle (builtins.readFile ./elisp/early-init.org);
  # Loaded by init.el's fontset section; :height is in 1/10 pt.
  home.file.".emacs.d/stylix-fonts.el".text = ''
    ;;; stylix-fonts.el --- Fonts from Stylix -*- lexical-binding: t; -*-
    (defconst my/stylix-monospace-family ${builtins.toJSON fonts.monospace.name})
    (defconst my/stylix-monospace-height ${toString (builtins.floor (fonts.sizes.terminal * 10))})
  '';
  # doom-dracula already shares Stylix's ground and purple; these faces bring its chrome in line
  # with the desktop's colour roles. init.org loads this file once doom-dracula is enabled.
  home.file.".emacs.d/stylix-faces.el".text = ''
    ;;; stylix-faces.el --- doom-dracula chrome in Stylix roles -*- lexical-binding: t; -*-
    (custom-set-faces
     '(region ((t (:background "${selection}" :extend t))))
     '(hl-line ((t (:background "${c.base01}"))))
     '(cursor ((t (:background "${c.base0F}"))))
     '(mode-line ((t (:background "${c.base01}" :box nil))))
     '(mode-line-inactive ((t (:background "${c.base00}" :box nil :overline "#393a45"))))
     '(doom-modeline-bar ((t (:background "${c.base0F}"))))
     '(corfu-current ((t (:background "${selection}"))))
     '(completions-common-part ((t (:foreground "${c.base0F}" :weight semibold)))))
  '';
  home.file.".emacs.d/misc/yasnippet.org".source = ./misc/yasnippet.org;
  home.file.".emacs.d/misc/mu4e-dashboard.org" = lib.mkIf (!pkgs.stdenv.hostPlatform.isDarwin) {
    source = ./misc/mu4e-dashboard.org;
  };

  home.packages = [
    emacsPkg
  ]
  ++ (with pkgs; [
    (emacs-lsp-booster.override { emacs = emacs-unstable; })
    pinentry-emacs
  ]);
}
