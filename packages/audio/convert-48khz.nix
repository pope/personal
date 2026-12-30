{
  coreutils,
  sox,
  writeShellApplication,
}:

writeShellApplication {
  name = "convert-48khz";
  runtimeInputs = [
    coreutils
    sox
  ];
  text = # sh
    ''
      if (( $# == 0 )); then
        echo "usage: convert-48khz <input-file>..." >&2
        exit 2
      fi

      for infile in "$@"; do
        relpath="$(realpath -s -m --relative-to=. -- "$infile")"
        if [[ "$relpath" == ".." || "$relpath" == ../* || "$relpath" == /* ]]; then
          echo "Input must be inside the current directory: $infile" >&2
          exit 1
        fi
        if [[ ! -f "./$relpath" ]]; then
          echo "Input file not found: $infile" >&2
          exit 1
        fi

        dir="$(dirname -- "$relpath")"
        if [[ "$dir" == "." ]]; then
          outdirname="out"
        else
          outdirname="out/$dir"
        fi

        base="$(basename -- "$relpath")"
        if [[ "$base" == ?*.* ]]; then
          stem="''${base%.*}"
        else
          stem="$base"
        fi
        outfile="$outdirname/$stem.wav"

        mkdir -p -- "$outdirname"
        sox "./$relpath" -r 48000 -b 16 -e signed-integer "$outfile"
      done
    '';
}
