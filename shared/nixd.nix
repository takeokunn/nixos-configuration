# nixd 2.9.4 does not compile against LLVM 23 (https://github.com/NixOS/nixpkgs/pull/606829).
# The fixed package takes no llvmPackages argument, so this changes nothing once nixpkgs has it.
pkgs:
pkgs.nixd.override (
  args: pkgs.lib.optionalAttrs (args ? llvmPackages) { llvmPackages = pkgs.llvmPackages_21; }
)
