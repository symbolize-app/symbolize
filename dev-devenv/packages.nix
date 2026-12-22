{ inputs, pkgs, ... }:

{
  packages = with pkgs; [
    buck2
    curl
    chromium
    dbmate
    easyrsa
    fd
    gcc
    gnumake
    go
    git
    perl
    pkg-config
    symbolize-dprint
    symbolize-nix
    symbolize-python
    tcl
    symbolize-haskell
    symbolize-node
    symbolize-relude-hlint-path
    symbolize-font-literata-path
    symbolize-font-path
    overmind
    symbolize-rust
    sqlfluff
    sqlite-interactive
    unzip
    watchman
    woff2
    zero
    inputs.nixpkgs-unstable.legacyPackages.${pkgs.stdenv.hostPlatform.system}.gleam
  ];
}
