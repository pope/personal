{
  lib,
  stdenvNoCC,
  _7zz,
  fetchurl,
  writeShellApplication,
  curl,
  gnused,
  jq,
  nix,
}:

stdenvNoCC.mkDerivation rec {
  pname = "ocenaudio-bin";
  version = "3.22.5";

  src = fetchurl {
    url = "https://www.ocenaudio.com/downloads/index.php/ocenaudio_universal.dmg?version=v${version}";
    hash = "sha256-W7MXD+ilP4ib61Da1INyd1y/4/JlUUeY2RsMY040QGQ=";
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
      gnused
      jq
      nix
    ];
    text = ''
      html=$(curl -fsSL https://www.ocenaudio.com/changelog)
      latest_version=$(sed -n 's%.*href="/download?version=v\([^"]*\)".*%\1%p' <<< "$html" | head -n1)
      if [ -z "$latest_version" ]; then
        echo "Failed to determine latest ocenaudio version" >&2
        exit 1
      fi
      url="https://www.ocenaudio.com/downloads/index.php/ocenaudio_universal.dmg?version=v''${latest_version}"
      hash=$(nix store prefetch-file --json --hash-type sha256 "$url" | jq -r .hash)
      file="packages/audio/ocenaudio-bin.nix"
      sed -i \
        -e "s|version = \"[^\"]*\";|version = \"$latest_version\";|" \
        -e "s|hash = \"[^\"]*\";|hash = \"$hash\";|" \
        "$file"
    '';
  });

  meta = {
    platforms = lib.platforms.darwin;
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
  };
}
