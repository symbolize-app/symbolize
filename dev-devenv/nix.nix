{ inputs }:
final: prev:

let
  unstable = inputs.nixpkgs-unstable.legacyPackages.${final.stdenv.hostPlatform.system};
in
{
  symbolize-nix = final.symlinkJoin {
    name = "symbolize-nix";
    paths = [
      unstable.nixfmt
      unstable.nil
    ];
  };
}
