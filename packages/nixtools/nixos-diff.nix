{
  coreutils,
  findutils,
  fzf,
  gnugrep,
  lib,
  nvd,
  writeShellApplication,
}:

writeShellApplication {
  name = "nixos-diff";
  runtimeInputs = [
    coreutils
    findutils
    fzf
    gnugrep
    nvd
  ];
  text = # sh
    ''
      FZF_OPTS=(--border --layout=reverse --height 40% --tmux "100%,40%" --margin 2)

      GENS=$(find /nix/var/nix/profiles \
          -name "system-*-link" \
          -printf "%CF %CH:%CM : %f -> %l\n" \
        | sort -rV)

      GEN_CUR=$(fzf "''${FZF_OPTS[@]}" --border-label "Select current generation" <<< "$GENS" \
        | cut -d' ' -f6)
      GEN_PREV=$(grep -Fv -- "$GEN_CUR" <<< "$GENS" \
        | fzf "''${FZF_OPTS[@]}" --border-label "Select previous generation" \
        | cut -d' ' -f6)

      nvd diff "$GEN_PREV" "$GEN_CUR"
    '';
  meta.platforms = lib.platforms.linux;
}
