{
  fetchurl,
  lib,
  stdenvNoCC,
  unzip,
}:

stdenvNoCC.mkDerivation rec {
  pname = "valhalla-supermassive";
  version = "6_0_1";

  src = fetchurl {
    url = "https://valhallaproduction.s3.us-west-2.amazonaws.com/supermassive/ValhallaSupermassiveWin_V${version}.zip";
    hash = "sha256-YOObNijH9uD+Xw5eWjTpa63PpaMUsuBiH1cSwx0ywaY=";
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
