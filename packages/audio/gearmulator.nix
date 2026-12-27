{
  alsa-lib,
  cmake,
  curl,
  fetchFromGitHub,
  fontconfig,
  freetype,
  lib,
  libGL,
  libjack2,
  libx11,
  libxcomposite,
  libxcursor,
  libxext,
  libxfixes,
  libxinerama,
  libxrandr,
  libxrender,
  ninja,
  nix-update-script,
  pkg-config,
  stdenv,
}:

stdenv.mkDerivation (finalAttrs: {
  pname = "gearmulator";
  version = "2.2.32";

  src = fetchFromGitHub {
    owner = "dsp56300";
    repo = "gearmulator";
    tag = finalAttrs.version;
    fetchSubmodules = true;
    hash = "sha256-9HtgPsG2xM7WdqyxVQrrsLC6f4rkMam0xhiEmtuNXqA=";
  };

  nativeBuildInputs = [
    cmake
    ninja
    pkg-config
  ];

  # TODO(pope): Remove once upstream adds #include <cstdint> to novaModMatrix.h.
  postPatch = ''
    substituteInPlace source/nova/novaJucePlugin/novaModMatrix.h \
      --replace-fail '#include "baseLib/event.h"' $'#include <cstdint>\n#include "baseLib/event.h"'
  '';

  buildInputs = [
    alsa-lib
    curl
    fontconfig
    freetype
    libGL
    libjack2
    libx11
    libxcomposite
    libxcursor
    libxext
    libxfixes
    libxinerama
    libxrandr
    libxrender
  ];

  cmakeFlags = [
    (lib.cmakeBool "gearmulator_BUILD_JUCEPLUGIN" true)
    (lib.cmakeBool "gearmulator_BUILD_JUCEPLUGIN_CLAP" true)
    (lib.cmakeBool "gearmulator_BUILD_JUCEPLUGIN_VST3" true)
    (lib.cmakeBool "gearmulator_BUILD_JUCEPLUGIN_Standalone" true)
    (lib.cmakeBool "gearmulator_BUILD_JUCEPLUGIN_VST2" false)
    (lib.cmakeBool "gearmulator_BUILD_JUCEPLUGIN_LV2" false)
    (lib.cmakeBool "gearmulator_BUILD_INSTALLER" false)
    (lib.cmakeBool "gearmulator_COMPONENT_DSPBRIDGE" false)
  ];

  postInstall = ''
    mkdir -p $out/bin $out/lib/clap $out/share/doc/gearmulator
    for f in "$out"/*; do
      [ -f "$f" ] || continue
      case "$(basename "$f")" in
        *.clap)
          mv "$f" "$out/lib/clap/"
          ;;
        *.txt | LICENSE.md | README.md)
          mv "$f" "$out/share/doc/gearmulator/"
          ;;
        start_*.sh | *TestConsole | mqPerformanceTest)
          rm -f "$f"
          ;;
        *)
          if [ -x "$f" ]; then
            mv "$f" "$out/bin/"
          fi
          ;;
      esac
    done

    # Remove bundled third-party static libraries and headers (RmlUi, lunasvg, plutovg)
    # so they don't collide with other packages in a user profile.
    rm -rf "$out/include" "$out/lib/cmake" "$out"/lib/*.a
  '';

  postFixup =
    let
      rpath = lib.makeLibraryPath [
        fontconfig
        freetype
        libGL
        libx11
        libxcomposite
        libxcursor
        libxext
        libxfixes
        libxinerama
        libxrandr
        libxrender
      ];
    in
    ''
      for bin in "$out"/bin/* "$out"/lib/clap/*.clap "$out"/lib/vst3/*.vst3/Contents/*/*.so; do
        [ -f "$bin" ] && patchelf --add-rpath "${rpath}" "$bin"
      done
    '';

  passthru.updateScript = nix-update-script { };

  meta = {
    description = "Emulation of classic VA synthesizers and effects of the late 90s/2000s";
    homepage = "https://github.com/dsp56300/gearmulator";
    license = lib.licenses.gpl3Only;
    platforms = [ "x86_64-linux" ];
  };
})
