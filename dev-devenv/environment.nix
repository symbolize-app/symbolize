{
  config,
  lib,
  pkgs,
  ...
}:

let
  nodePkg = if config.symbolize.ci then pkgs.symbolize-node-ci else pkgs.symbolize-node;
in
{
  env = {
    EASYRSA_PKI = "${config.devenv.root}/.pki";
    EASYRSA_NO_PASS = "1";

    NODE_OPTIONS_PRODUCTION = "--unhandled-rejections strict";
    NODE_OPTIONS = "--experimental-json-modules --unhandled-rejections strict --import ${config.devenv.root}/dev-node-loader/register.mjs";

    DBMATE_MIGRATIONS_DIR = "svc-gateway-host-store/migrate";
    DBMATE_SCHEMA_FILE = "svc-gateway-host-store/schema.sql";
    DBMATE_MIGRATIONS_TABLE = "migration";

    RUST_BACKTRACE = "1";

    LC_ALL = "C.UTF-8";

    OVERMIND_SOCKET = "build/overmind.socket";

    ZERO_GEN_MODE = "release";
    ZERO_WATCHMAN_CLIENT_MODE = "release";
  }
  // lib.optionalAttrs (!config.symbolize.ci) {
    SYMBOLIZE_CHROMIUM_EXECUTABLE = "${pkgs.chromium}/bin/chromium";
  };

  scripts."devenv-tool-versions" = {
    exec = ./tool-versions.sh;
    description = "Print the versions of the development tools";
  };

  enterShell = ''
    unset NODE_PATH
    unset PYTHONPATH

    if [ -f "$DEVENV_ROOT/.env" ]; then
      set -a
      . "$DEVENV_ROOT/.env"
      set +a
    fi

    mkdir -p "$DEVENV_ROOT/build"

    mkdir -p "$DEVENV_ROOT/dev-hlint"
    ln -sf "$(${pkgs.symbolize-relude-hlint-path}/bin/symbolize-relude-hlint-path)" "$DEVENV_ROOT/dev-hlint/relude-hlint.yaml"

    mkdir -p "$DEVENV_ROOT/svc-gateway-guest-run/.font"
    symbolize_font_dir="$(${pkgs.symbolize-font-literata-path}/bin/symbolize-font-literata-path)"
    for f in "$symbolize_font_dir"/*; do
      ln -sf "$f" "$DEVENV_ROOT/svc-gateway-guest-run/.font/$(basename "$f")"
    done

    symbolize_clean_path=""
    old_ifs="$IFS"
    IFS=:
    for symbolize_path_entry in $PATH; do
      case "$symbolize_path_entry" in
        */symbolize-node/*|*-symbolize-node/*|*/symbolize-node-ci/*|*-symbolize-node-ci/*) ;;
        *)
          if [ -n "$symbolize_clean_path" ]; then
            symbolize_clean_path="$symbolize_clean_path:$symbolize_path_entry"
          else
            symbolize_clean_path="$symbolize_path_entry"
          fi
          ;;
      esac
    done
    IFS="$old_ifs"
    export PATH="${nodePkg}/bin:${nodePkg}/lib/node_modules/.bin:$symbolize_clean_path"

    echo "Run devenv-tool-versions to list development tool versions."
  '';
}
