{
  description = "hurve";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/master";

  outputs = { nixpkgs, ... }:
    let
      systems = [ "aarch64-darwin" "x86_64-darwin" "x86_64-linux" "aarch64-linux" ];
      forAll = f: nixpkgs.lib.genAttrs systems (s: f nixpkgs.legacyPackages.${s});
    in {
      devShells = forAll (pkgs: {
        default = pkgs.mkShell {
          packages = [
            # GHC 9.14.2 is on master before nixos-unstable
            pkgs.haskell.compiler.ghc9142
            pkgs.cabal-install
            pkgs.haskellPackages.fourmolu
            pkgs.zlib
          ];
        };
      });
    };
}
