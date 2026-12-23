{ inputs, ... }:

{
  imports = [
    ./dev-devenv/packages.nix
    ./dev-devenv/environment.nix
  ];

  overlays = [
    inputs.rust-overlay.overlays.default
    (import ./dev-devenv/assets.nix)
    (import ./dev-devenv/dprint.nix { inherit inputs; })
    (import ./dev-devenv/haskell.nix)
    (import ./dev-devenv/nix.nix { inherit inputs; })
    (import ./dev-devenv/node.nix)
    (import ./dev-devenv/python.nix { inherit inputs; })
    (import ./dev-devenv/rust.nix)
    (import ./dev-devenv/zero.nix)
  ];

  profiles.ci.module.symbolize.ci = true;
}
