{
  lib,
  stdenvNoCC,
  _7zz,
  fetchurl,
  writeShellApplication,
  curl,
  git,
  gnused,
  jq,
  nix,
}:

stdenvNoCC.mkDerivation rec {
  pname = "ocenaudio-bin";
  version = "3.22.6";

  src = fetchurl {
    url = "https://www.ocenaudio.com/downloads/index.php/ocenaudio_universal.dmg?version=v${version}";
    hash = "sha256-QodmEWyARYwyxfRKmc31LvNDmtqNc1YeSVlVXL27Ecw=";
  };

  sourceRoot = ".";

  nativeBuildInputs = [
    _7zz
  ];

  unpackPhase = ''
    runHook preUnpack
    7zz -snld x $src
    runHook postUnpack
  '';

  installPhase = ''
    runHook preInstall
    mkdir -p $out/Applications
    cp -r ocenaudio/*.app $out/Applications
    runHook postInstall
  '';

  passthru.updateScript = lib.getExe (writeShellApplication {
    name = "update-ocenaudio-bin";
    runtimeInputs = [
      curl
      git
      gnused
      jq
      nix
    ];
    text = ''
      repo_root="$(git rev-parse --show-toplevel 2>/dev/null || pwd)"
      file="$repo_root/packages/audio/ocenaudio-bin.nix"
      if [ ! -f "$file" ]; then
        echo "Target file not found: $file" >&2
        exit 1
      fi

      current_version=$(sed -n 's|^[[:space:]]*version = "\([^"]*\)";$|\1|p; T; q' "$file")
      if [ -z "$current_version" ]; then
        echo "Failed to read current ocenaudio version from $file" >&2
        exit 1
      fi

      html=$(curl -fsSL https://www.ocenaudio.com/changelog)
      version_re='href="/download\?version=v([0-9]+(\.[0-9]+)+)"'
      if [[ "$html" =~ $version_re ]]; then
        latest_version="''${BASH_REMATCH[1]}"
      else
        echo "Failed to determine latest ocenaudio version" >&2
        exit 1
      fi

      if [ "$latest_version" = "$current_version" ]; then
        exit 0
      fi

      url="https://www.ocenaudio.com/downloads/index.php/ocenaudio_universal.dmg?version=v$latest_version"
      hash=$(nix store prefetch-file --json --hash-type sha256 "$url" | jq -r '.hash // empty')
      if [[ ! "$hash" =~ ^sha256-[A-Za-z0-9+/=]+$ ]]; then
        echo "Failed to compute valid sha256 hash for ocenaudio $latest_version" >&2
        exit 1
      fi

      sed -i \
        -e "s|^\([[:space:]]*\)version = \"[^\"]*\";$|\1version = \"$latest_version\";|" \
        -e "s|^\([[:space:]]*\)hash = \"[^\"]*\";$|\1hash = \"$hash\";|" \
        "$file"
    '';
  });

  meta = {
    platforms = lib.platforms.darwin;
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
  };
}
