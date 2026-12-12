{
  lib,
  stdenvNoCC,
  _7zz,
  fetchurl,
  writeShellApplication,
  curl,
  gnused,
  nix-update,
}:

stdenvNoCC.mkDerivation rec {
  pname = "ocenaudio-bin";
  version = "3.22.3";

  src = fetchurl {
    url = "https://www.ocenaudio.com/downloads/index.php/ocenaudio_universal.dmg?version=v${version}";
    hash = "sha256-F33WEMSOAeFBlTqT1W/DuGpbOUFH8YGuhHgfXM9BCfM=";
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
      nix-update
    ];
    text = ''
      html=$(curl -fsSL https://www.ocenaudio.com/changelog)
      latest_version=$(sed -n 's%.*href="/download?version=v\([^"]*\)".*%\1%p' <<< "$html" | head -n1)
      if [ -z "$latest_version" ]; then
        echo "Failed to determine latest ocenaudio version" >&2
        exit 1
      fi
      exec nix-update --flake --system aarch64-darwin --version="$latest_version" ocenaudio-bin
    '';
  });

  meta = {
    platforms = lib.platforms.darwin;
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
  };
}
