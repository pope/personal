{
  fetchurl,
  lib,
  stdenvNoCC,
  unzip,
}:

stdenvNoCC.mkDerivation rec {
  pname = "valhalla-supermassive";
  version = "5_0_0";

  src = fetchurl {
    url = "https://valhallaproduction.s3.us-west-2.amazonaws.com/supermassive/ValhallaSupermassiveWin_V${version}.zip";
    hash = "sha256-Z+DO2+2eaAsR37WCYY3SV+LbqLjRAYnVmBHkwQQUkR0=";
  };

  dontUnpack = true;

  nativeBuildInputs = [ unzip ];

  installPhase = ''
    runHook preInstall
    mkdir -p $out
    unzip $src -d $out
    runHook postInstall
  '';

  # https://valhalladsp.com/demos-downloads/ is gated behind a Cloudflare challenge,
  # so automated scraping isn't possible. Check the download link in a browser
  # and update manually with:
  #   nix-update --flake --version=<version> valhalla-supermassive

  meta = with lib; {
    homepage = "https://valhalladsp.com/demos-downloads/";
    description = "Valhalla Supermassive Delay/Reverb Plugin (Windows Installer)";
    license = licenses.unfree;
    platforms = platforms.all;
  };
}
