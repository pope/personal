{
  lib,
  nix,
  writeShellApplication,
  updatablePkgs ? { },
}:

writeShellApplication {
  name = "update-my-packages";
  runtimeInputs = [ nix ];
  text = ''
    failed=()

    ${lib.concatStringsSep "\n" (
      lib.mapAttrsToList (
        name: pkg:
        let
          cmd = lib.escapeShellArgs (lib.toList (pkg.updateScript.command or pkg.updateScript));
        in
        ''
          echo "Updating ${name}..."
          # TODO(pope): Remove after https://github.com/Mic92/nix-update/issues/687 is fixed
          nix flake prefetch >/dev/null
          if ! UPDATE_NIX_FLAKE=1 UPDATE_NIX_ATTR_PATH=${lib.escapeShellArg name} ${cmd}; then
            failed+=("${name}")
          fi
        ''
      ) updatablePkgs
    )}

    if (( ''${#failed[@]} > 0 )); then
      >&2 echo "Failed to update packages: ''${failed[*]}"
      exit 1
    fi
  '';
}
