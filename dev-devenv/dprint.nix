{ inputs }:
final: prev:

let
  unstable = inputs.nixpkgs-unstable.legacyPackages.${final.stdenv.hostPlatform.system};

  dprintPlugins = unstable.dprint-plugins.getPluginList (p: [
    p.dprint-plugin-typescript
    p.dprint-plugin-json
    p.dprint-plugin-markdown
    p.dprint-plugin-toml
    p.g-plane-malva
    p.g-plane-markup_fmt
    p.g-plane-pretty_yaml
  ]);
in
{
  symbolize-dprint = final.writeShellScriptBin "dprint" ''
    subcmd=""
    skip_next=0
    has_override=0
    for arg in "$@"; do
      if [ "$skip_next" -eq 1 ]; then
        skip_next=0
        continue
      fi
      case "$arg" in
        --)
          break
          ;;
        --plugins|--plugins=*|-h|--help|-V|--version|-v)
          has_override=1
          break
          ;;
        -c|--config|-L|--log-level|--stdin)
          skip_next=1
          ;;
        -*)
          ;;
        *)
          if [ -z "$subcmd" ]; then
            subcmd="$arg"
          fi
          ;;
      esac
    done

    if [ "$has_override" -eq 0 ]; then
      case "$subcmd" in
        fmt|check|file-paths|resolved-config|format-times|incremental-state|output-file-paths|output-resolved-config|output-format-times|lsp|editor-info|editor-service)
          before=()
          after=()
          seen_sep=0
          for arg in "$@"; do
            if [ "$seen_sep" -eq 0 ] && [ "$arg" = "--" ]; then
              seen_sep=1
              after+=("$arg")
            elif [ "$seen_sep" -eq 0 ]; then
              before+=("$arg")
            else
              after+=("$arg")
            fi
          done
          exec ${unstable.dprint}/bin/dprint "''${before[@]}" --plugins ${final.lib.escapeShellArgs dprintPlugins} "''${after[@]}"
          ;;
      esac
    fi
    exec ${unstable.dprint}/bin/dprint "$@"
  '';
}
