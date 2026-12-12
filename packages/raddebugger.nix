{
  clangStdenv,
  copyDesktopItems,
  fetchFromGitHub,
  freetype,
  lib,
  libGL,
  libx11,
  libxext,
  libxfixes,
  libxrandr,
  llvmPackages,
  makeDesktopItem,
  makeWrapper,
  nix-update-script,
  pkg-config,
  xdg-utils,
  zenity,
}:

clangStdenv.mkDerivation (finalAttrs: {
  pname = "raddebugger";
  version = "0.9.29-alpha-unstable-2026-12-11";

  src = fetchFromGitHub {
    owner = "EpicGames";
    repo = "raddebugger";
    rev = "1a7aa6ca98a101918d3c509d2d670b2872d4c662";
    hash = "sha256-b9kw3uWXeyamF85oboT/Pl0yFfY344/Osb84U7s6TnY=";
  };

  # TODO(pope): Drop once upstream handles DW_EH_PE_omit in eh_parse_frame_hdr.
  patches = [
    ./patches/raddebugger-eh-frame-hdr-omit.patch
  ];

  strictDeps = true;

  nativeBuildInputs = [
    copyDesktopItems
    makeWrapper
    pkg-config
  ];

  buildInputs = [
    freetype
    libGL
    libx11
    libxext
    libxfixes
    libxrandr
  ];

  env = {
    RADDBG_GIT_HASH = builtins.substring 0 10 finalAttrs.src.rev;
    RADDBG_GIT_HASH_FULL = finalAttrs.src.rev;
  };

  dontConfigure = true;

  # Preserve debug symbols so raddbg's built-in crash reporter (via llvm-symbolizer)
  # can emit symbolized callstacks for alpha bug reports.
  dontStrip = true;

  buildPhase = ''
    runHook preBuild

    bash ./build.sh release raddbg radbin radlink

    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall

    install -Dm755 build/raddbg "$out/libexec/raddebugger/raddbg"
    install -Dm755 build/radbin -t "$out/bin"
    install -Dm755 build/radlink -t "$out/bin"
    install -Dm644 src/lib_raddbg_markup/raddbg_markup.h -t "$out/include"
    install -Dm644 data/logo.png "$out/share/icons/hicolor/256x256/apps/raddbg.png"

    # Expose only llvm-symbolizer (used by raddbg's fatal signal handler) without
    # adding the rest of llvm/bin to PATH for debugged processes.
    mkdir -p "$out/libexec/raddbg-tools"
    ln -s "${lib.getExe' llvmPackages.llvm "llvm-symbolizer"}" "$out/libexec/raddbg-tools/llvm-symbolizer"

    # Pass the real ELF path as argv[0] so dladdr() in raddbg's crash handler
    # hands llvm-symbolizer the ELF binary instead of the bash wrapper script.
    makeWrapper "$out/libexec/raddebugger/raddbg" "$out/bin/raddbg" \
      --argv0 "$out/libexec/raddebugger/raddbg" \
      --suffix PATH : "$out/libexec/raddbg-tools:${
        lib.makeBinPath [
          xdg-utils
          zenity
        ]
      }"

    runHook postInstall
  '';

  desktopItems = [
    (makeDesktopItem {
      name = "raddbg";
      desktopName = "RAD Debugger";
      comment = "A native, user-mode, multi-process, graphical debugger";
      exec = "raddbg %F";
      icon = "raddbg";
      terminal = false;
      categories = [
        "Development"
        "Debugger"
      ];
    })
  ];

  passthru.updateScript = nix-update-script {
    extraArgs = [ "--version=branch" ];
  };

  meta = {
    description = "Native, user-mode, multi-process, graphical debugger";
    homepage = "https://github.com/EpicGames/raddebugger";
    license = lib.licenses.mit;
    mainProgram = "raddbg";
    platforms = [ "x86_64-linux" ];
  };
})
