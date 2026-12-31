{
  jq,
  lib,
  nix,
  writeShellApplication,
  writeText,
  updatablePkgs ? { },
}:

let
  # Map each package name to its updateScript argv list.
  # nixpkgs allows passthru.updateScript to be a string, a list of strings,
  # or an attrset with a `command` attribute.
  manifest = writeText "updatable-packages.json" (
    builtins.toJSON (
      lib.mapAttrs (
        _name: pkg: map toString (lib.toList (pkg.updateScript.command or pkg.updateScript))
      ) updatablePkgs
    )
  );
in
writeShellApplication {
  name = "update-my-packages";
  runtimeInputs = [
    jq
    nix
  ];
  text = # sh
    ''
      manifest=${lib.escapeShellArg manifest}

      usage() {
        printf '%s\n' \
          "Usage: update-my-packages [options] [package ...]" \
          "" \
          "Updates all custom packages with an updateScript, or only the specified packages." \
          "" \
          "Options:" \
          "  -l, --list  List updatable package names" \
          "  -h, --help  Show this help message"
      }

      contains_item() {
        local needle="$1"
        shift
        local item
        for item in "$@"; do
          if [[ "$item" == "$needle" ]]; then
            return 0
          fi
        done
        return 1
      }

      is_valid_package() {
        jq -e --arg pkg "$1" 'has($pkg)' "$manifest" >/dev/null
      }

      update_package() {
        local pkg="$1"
        local -a cmd=()
        mapfile -d "" -t cmd < <(jq -j --arg pkg "$pkg" '.[$pkg][] | ., "\u0000"' "$manifest")
        if (( ''${#cmd[@]} == 0 )); then
          >&2 echo "Empty updateScript for package: $pkg"
          return 1
        fi
        UPDATE_NIX_FLAKE=1 UPDATE_NIX_ATTR_PATH="$pkg" "''${cmd[@]}"
      }

      list_only=0
      raw_selected=()
      while (( $# > 0 )); do
        case "$1" in
          -h | --help)
            usage
            exit 0
            ;;
          -l | --list)
            list_only=1
            shift
            ;;
          --)
            shift
            raw_selected+=("$@")
            break
            ;;
          -*)
            >&2 echo "Unknown option: $1"
            >&2 usage
            exit 1
            ;;
          *)
            raw_selected+=("$1")
            shift
            ;;
        esac
      done

      if (( list_only )); then
        if (( ''${#raw_selected[@]} > 0 )); then
          >&2 echo "Cannot combine --list with package names."
          >&2 usage
          exit 1
        fi
        jq -r 'keys[]' "$manifest"
        exit 0
      fi

      selected=()
      if (( ''${#raw_selected[@]} == 0 )); then
        mapfile -t selected < <(jq -r 'keys[]' "$manifest")
      else
        unknown=()
        for pkg in "''${raw_selected[@]}"; do
          if is_valid_package "$pkg"; then
            if ! contains_item "$pkg" "''${selected[@]}"; then
              selected+=("$pkg")
            fi
          elif ! contains_item "$pkg" "''${unknown[@]}"; then
            unknown+=("$pkg")
          fi
        done

        if (( ''${#unknown[@]} > 0 )); then
          >&2 printf 'Unknown updatable package(s):'
          >&2 printf ' %q' "''${unknown[@]}"
          >&2 printf '\n'
          >&2 echo "Run 'update-my-packages --list' to see available packages."
          exit 1
        fi
      fi

      failed=()
      for pkg in "''${selected[@]}"; do
        echo "Updating $pkg..."
        # TODO(pope): Remove after https://github.com/Mic92/nix-update/issues/687 is fixed
        if ! nix flake prefetch >/dev/null || ! update_package "$pkg"; then
          failed+=("$pkg")
        fi
      done

      if (( ''${#failed[@]} > 0 )); then
        >&2 echo "Failed to update packages: ''${failed[*]}"
        exit 1
      fi
    '';
}
