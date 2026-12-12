{
  bitwig-studio6,
  curl,
  fetchurl,
  gnused,
  lib,
  nix-update,
  writeShellApplication,
}:

bitwig-studio6.overrideAttrs (
  finalAttrs: _prevAttrs: {
    version = "6.1.10";

    src = fetchurl {
      name = "bitwig-studio-${finalAttrs.version}.deb";
      url = "https://www.bitwig.com/dl/Bitwig%20Studio/${finalAttrs.version}/installer_linux";
      hash = "sha256-nw9YWDZ4ZJWQmT2DFHFyi4zf6nDglYCinod3mzLrEOg=";
    };

    passthru.updateScript = lib.getExe (writeShellApplication {
      name = "update-bitwig-studio";
      runtimeInputs = [
        curl
        gnused
        nix-update
      ];
      text = ''
        html=$(curl -fsSL https://www.bitwig.com/download/)
        latest_version=$(sed -n -E 's|.*/dl/Bitwig%20Studio/([0-9.]+)/installer_linux/.*|\1|p' <<< "$html" | head -n1)
        if [ -z "$latest_version" ]; then
          echo "Failed to determine latest Bitwig Studio version" >&2
          exit 1
        fi
        exec nix-update --flake --version="$latest_version" bitwig-studio
      '';
    });
  }
)
