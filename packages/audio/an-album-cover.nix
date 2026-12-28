{
  bash,
  coreutils,
  findutils,
  imagemagick,
  lib,
  opustags,
  parallel,
  writeShellApplication,
}:

writeShellApplication {
  name = "an-album-cover";
  runtimeEnv = {
    PARALLEL_SHELL = lib.getExe bash;
  };
  runtimeInputs = [
    coreutils
    findutils
    imagemagick
    opustags
    parallel
  ];
  text = # sh
    ''
      processDir() {
        set -euo pipefail

        local dir="$1"
        local cover="$dir/cover.jpg"
        local -a files
        local f extracted=0

        mapfile -d "" -t files < <(find "$dir" -maxdepth 1 -type f -name "*.opus" -print0)
        if (( ''${#files[@]} == 0 )); then
          return 0
        fi

        if [[ -f "$cover" ]]; then
          >&2 echo "$dir: cover art already found. Skipping"
          return 0
        fi

        # Extract album art from the first track that has embedded cover art and
        # reuse it for the whole directory.
        >&2 echo "$dir: processing"
        # Not `local` so Bash 5.3 keeps it in scope when the EXIT trap fires.
        tmp_cover=$(mktemp --tmpdir="$dir" .cover.XXXXXX.jpg)
        trap 'rm -f -- "''${tmp_cover:-}"' EXIT

        for f in "''${files[@]}"; do
          if opustags --output-cover - -- "$f" 2>/dev/null \
            | magick '-[0]' \
              -resize 600x600 \
              -adaptive-sharpen 0x0.5 \
              -strip \
              -interlace none \
              jpg:- > "$tmp_cover" 2>/dev/null \
            && [[ -s "$tmp_cover" ]]; then
            extracted=1
            break
          fi
        done

        if (( extracted == 0 )); then
          >&2 echo "$dir: No cover art"
          return 1
        fi

        chmod --reference="''${files[0]}" -- "$tmp_cover"
        opustags --set-cover "$tmp_cover" -i -- "''${files[@]}"
        mv -- "$tmp_cover" "$cover"
        >&2 echo "$dir: finished"
      }
      export -f processDir

      root="''${1-$HOME/Music}"
      if [[ "$root" == -* ]]; then
        root="./$root"
      fi

      find "$root" -type d -print0 | parallel -0 --max-args 1 processDir
    '';
  meta.platforms = lib.platforms.linux;
}
