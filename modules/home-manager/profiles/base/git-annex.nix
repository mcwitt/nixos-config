{
  config,
  lib,
  pkgs,
  ...
}:
{
  # nixos-26.11's git-annex depends on the Haskell blake3 package, which
  # nixpkgs marks x86-only, so it does not evaluate on aarch64-darwin.
  # Drop the platform condition once git-annex evaluates there again:
  #   nix eval nixpkgs#legacyPackages.aarch64-darwin.git-annex.drvPath
  config = lib.mkIf (config.profiles.base.enable && pkgs.stdenv.hostPlatform.isLinux) {
    home.packages = [ pkgs.git-annex ];

    home.shellAliases.ga = "${pkgs.git-annex}/bin/git-annex";

    programs.git.attributes = [
      "* annex.largefiles=largerthan=100kb"
    ];
  };
}
