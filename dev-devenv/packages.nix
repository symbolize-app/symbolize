{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:

let
  unstable = inputs.nixpkgs-unstable.legacyPackages.${pkgs.stdenv.hostPlatform.system};
in
{
  options.symbolize.ci = lib.mkEnableOption "slim CI environment omitting interactive and browser tools";

  config = {
    packages =
      with pkgs;
      [
        unstable.buck2
        curl
        dbmate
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
        (if config.symbolize.ci then symbolize-haskell-ci else symbolize-haskell)
        (if config.symbolize.ci then symbolize-node-ci else symbolize-node)
        symbolize-relude-hlint-path
        symbolize-font-literata-path
        symbolize-font-path
        (if config.symbolize.ci then symbolize-rust-ci else symbolize-rust)
        sqlfluff
        sqlite-interactive
        unzip
        woff2
        zero
        unstable.gleam
      ]
      ++ lib.optionals config.symbolize.ci [
        unstable.bazel-remote
      ]
      ++ lib.optionals (!config.symbolize.ci) [
        chromium
        easyrsa
        overmind
        watchman
      ];
  };
}
