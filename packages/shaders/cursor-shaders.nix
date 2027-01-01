{
  fetchFromGitHub,
  stdenvNoCC,
  nix-update-script,
}:

stdenvNoCC.mkDerivation rec {
  pname = "cursor-shaders";
  version = "0-unstable-2026-10-03";

  src = fetchFromGitHub {
    owner = "sahaj-b";
    repo = "cursor-shaders";
    rev = "9ad9158a93c0de0c045e1c6b27df37da698bc8af";
    hash = "sha256-TnoQvptwjs6P5/JfJO1CR3yhCfCcaw5wvPr5oEhn4Ho=";
  };

  dontConfigure = true;
  dontBuild = true;

  installPhase = ''
    runHook preInstall
    mkdir -p $out/share/${pname}/ghostty
    cp ghostty/*.glsl $out/share/${pname}/ghostty/
    runHook postInstall
  '';

  passthru.updateScript = nix-update-script {
    extraArgs = [ "--version=branch" ];
  };
}
