{
  lib,
  nurPkgs,
  pkgs,
  ...
}:
{
  imports = [
    ./modules/doggo
    ./cargo
  ];

  # aitools is null on systems nur-packages' upstream flake doesn't build it for
  # (currently anything but x86_64-linux/aarch64-darwin), e.g. OPPO-A79's aarch64-linux.
  home.packages = [
    nurPkgs.kuro
    nurPkgs.paredit-cli
  ]
  ++ (with pkgs; [
    go
    gotools # goimports, used by emacs gofmt-command
    shellcheck
    sqlite
    openssl
    (python3.withPackages (ps: [
      ps.pyyaml
      ps.matplotlib
    ]))
  ])
  ++ lib.optional (nurPkgs.aitools != null) nurPkgs.aitools;
}
