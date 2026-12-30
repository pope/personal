{
  findutils,
  fzf,
  fzf-preview,
  kitty,
  lib,
  awww,
  writeShellApplication,
}:

writeShellApplication {
  name = "pick-background";
  runtimeInputs = [
    findutils
    fzf
    fzf-preview
    kitty
    awww
  ];
  text = # sh
    ''
      if [[ -v GHOSTTY_BIN_DIR ]]; then
        export FZF_PREVIEW_IMAGE_HANDLER=kitty
      else
        export FZF_PREVIEW_IMAGE_HANDLER=sixel
      fi

      selected=""
      IFS= read -r -d "" selected < <(
        find "$HOME/Pictures/backgrounds" \( -type f -o -type l \) \
          \( -iname '*.jpg' -o -iname '*.jpeg' -o -iname '*.png' -o -iname '*.webp' -o -iname '*.gif' \) \
          -print0 |
          fzf --read0 --print0 --preview='fzf-preview {}' --margin=2 --layout=reverse --border
      ) || true

      if [[ -n "$selected" ]]; then
        awww img -- "$selected"
      fi
    '';
  meta.platforms = lib.platforms.linux;
}
