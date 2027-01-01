{
  fetchFromGitHub,
  stdenvNoCC,
  nix-update-script,
}:

stdenvNoCC.mkDerivation rec {
  pname = "ghostty-cursor-trails";
  version = "0-unstable-2026-04-14";

  src = fetchFromGitHub {
    owner = "hced";
    repo = "ghostty-cursor-trails";
    rev = "78f597cf66427bc382077e5e33f26981a86bb207";
    hash = "sha256-NHeCd/avyJ8SaYW8pYWcetwVroFQNokN7saiWCMu3TM=";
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
