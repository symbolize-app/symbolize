{ inputs }:
final: prev:

let
  unstable = inputs.nixpkgs-unstable.legacyPackages.${final.stdenv.hostPlatform.system};
in
{
  symbolize-python = final.symlinkJoin {
    name = "symbolize-python";
    paths = [
      (unstable.python313.withPackages (ps: [
        ps.click
        ps.pytest
        ps.pytest-xdist
        ps.wcwidth
      ]))
      unstable.ruff
      unstable.ty
    ];
  };
}
