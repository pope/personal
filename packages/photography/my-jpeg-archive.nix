{
  bash,
  coreutils,
  findutils,
  jpeg-archive,
  lib,
  parallel,
  writeShellApplication,
}:

writeShellApplication {
  name = "my-jpeg-archive";
  runtimeEnv = {
    PARALLEL_SHELL = lib.getExe bash;
  };
  runtimeInputs = [
    coreutils
    findutils
    jpeg-archive
    parallel
  ];
  text = # sh
    ''
      dir="''${1-.}"
      cd -- "$dir"

      tmpdir=$(mktemp -d --tmpdir=. .my-jpeg-archive.XXXXXX)
      export tmpdir
      trap 'rm -rf -- "''${tmpdir:-}"' EXIT

      recompressFile() {
        set -euo pipefail

        local src="$1"
        local base out
        base=$(basename -- "$src")
        out="$tmpdir/$base"

        # --no-copy exits 0 without creating $out when the original is already
        # optimal, so only replace $src when a non-empty output was written.
        jpeg-recompress --quality veryhigh --no-copy "$src" "$out"
        if [[ -s "$out" ]]; then
          chmod --reference="$src" -- "$out"
          touch -r "$src" -- "$out"
          mv -f -- "$out" "$src"
        fi
      }
      export -f recompressFile

      find . -mindepth 1 -maxdepth 1 -type f \( -iname '*.jpg' -o -iname '*.jpeg' \) -print0 \
        | parallel -0 --no-notice --max-args 1 recompressFile
    '';
}
