{
  bash,
  coreutils,
  fd,
  lib,
  opus-tools,
  parallel,
  sox,
  stdenv,
  writeShellApplication,
}:

writeShellApplication {
  name = "convert-to-opus";
  runtimeEnv = {
    PARALLEL_SHELL = lib.getExe bash;
  };
  runtimeInputs = [
    coreutils
    fd
    opus-tools
    parallel
    sox
  ];
  text = # sh
    ''
      convertFile() {
        set -euo pipefail

        local src="$1"
        local out="''${src%.*}.opus"
        local dir

        if [[ -e "$out" ]]; then
          >&2 echo "Skipping $src: $out already exists"
          return 0
        fi

        dir=$(dirname -- "$out")
        # Not `local` so Bash 5.3 keeps it in scope when the EXIT trap fires.
        tmp=$(mktemp --tmpdir="$dir" .convert-to-opus.XXXXXX.opus)
        trap 'rm -f -- "''${tmp:-}"' EXIT

        # Transcode, preserve permissions and timestamp, atomically place
        # output, and only remove the original once everything succeeds.
        sox "$src" --rate 48k --type flac - \
          | opusenc --bitrate 128 --vbr - "$tmp"

        chmod --reference="$src" -- "$tmp"
        touch -r "$src" -- "$tmp"
        mv --update=none-fail -- "$tmp" "$out"
        rm -- "$src"
      }
      export -f convertFile

      declare -A seen_stems=()
      declare -a files=()

      # Prefer lossless .flac over lossy .mp3 (and deduplicate case variants)
      # so parallel jobs never race on the same .opus output path.
      for ext in flac mp3; do
        while IFS= read -r -d "" f; do
          stem="''${f%.*}"
          key="${if stdenv.hostPlatform.isDarwin then "\${stem,,}" else "$stem"}"
          if [[ -n "''${seen_stems["$key"]:-}" ]]; then
            >&2 echo "Skipping $f: duplicate stem already queued"
            continue
          fi
          seen_stems["$key"]=1
          files+=("$f")
        done < <(fd --hidden --strip-cwd-prefix=never -t f --print0 -e "$ext")
      done

      if (( ''${#files[@]} == 0 )); then
        exit 0
      fi

      printf '%s\0' "''${files[@]}" | parallel -0 --max-args 1 convertFile
    '';
}
