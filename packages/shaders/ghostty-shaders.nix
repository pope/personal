{
  fetchFromGitHub,
  stdenvNoCC,
  nix-update-script,
}:

stdenvNoCC.mkDerivation rec {
  pname = "ghostty-shaders";
  version = "0-unstable-2026-11-03";

  src = fetchFromGitHub {
    owner = "hackrdotsh";
    repo = "ghostty-shaders";
    rev = "6b3e4d1c88e62989e5fa626a9fa59b4a8664ce6f";
    hash = "sha256-ixShV7afxxD1k9+gCeLBTfsGGxHuNZjKM5OwAkdtiqw=";
  };

  dontConfigure = true;
  dontBuild = true;

  installPhase = ''
    runHook preInstall
    mkdir -p $out/share/${pname}
    cp *.glsl $out/share/${pname}/
    runHook postInstall
  '';

  passthru.updateScript = nix-update-script {
    extraArgs = [ "--version=branch" ];
  };
}
