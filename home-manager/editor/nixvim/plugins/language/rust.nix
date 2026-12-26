{ pkgs, ... }:

{
  plugins.rustaceanvim = {
    enable = true;
    package =
      (pkgs.neovimUtils.buildNeovimPlugin {
        luaAttr = pkgs.neovim-unwrapped.lua.pkgs.rustaceanvim.overrideAttrs (_: {
          # Skip the Lua Busted check for rustaceanvim 9.2.2-2 on every platform.
          # spec/integration/lsp_spec.lua races rust-analyzer initialization: it failed on aarch64-darwin and
          # then on x86_64-linux ("Buffer ... newer than edits"). nixvim byte-compiles plugins, so the plugin is
          # always built here rather than substituted from cache.nixos.org. Recheck after version bumps.
          doCheck = false;
          # These inputs serve only the skipped check, and lldb among them fails to build on aarch64-darwin.
          nativeCheckInputs = [ ];
        });
      }).overrideAttrs
        (_: {
          # Keep require/command checks, but skip the outer Busted wrapper because it reruns the same failing integration test.
          doCheck = true;
          dontBustedCheck = true;
          checkInputs = [ pkgs.vimPlugins.neotest ];
        });
  };
}
