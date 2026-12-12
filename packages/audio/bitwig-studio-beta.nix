{
  alsa-lib,
  bitwig-studio6,
  bubblewrap,
  fetchurl,
  fontconfig,
  freetype,
  graphene,
  gtk4,
  lib,
  wayland,
  wrapGAppsHook3,
  wrapGAppsHook4,
}:

let
  version = "6.2-beta-2";
  debName = "bitwig-studio-${version}.deb";
in
bitwig-studio6.overrideAttrs (oldAttrs: {
  pname = "bitwig-studio-beta";
  inherit version;

  src = fetchurl {
    name = debName;
    url = "https://skrapnel.gumiho-matrix.ts.net/nix-files/software/${debName}";
    hash = "sha256-IEqVqUteqFNQ2swbsMbTHEi/MK42lapkDfSDXW3Xpoo=";
  };

  nativeBuildInputs = (lib.remove wrapGAppsHook3 oldAttrs.nativeBuildInputs) ++ [ wrapGAppsHook4 ];

  buildInputs = oldAttrs.buildInputs ++ [
    graphene
    gtk4
    wayland
  ];

  postFixup = (oldAttrs.postFixup or "") + ''
    rm "$out/bin/bitwig-studio"
    mv "$out/bin/.bitwig-studio-wrapped" "$out/bin/bitwig-studio-beta"
    wrapProgram "$out/bin/bitwig-studio-beta" \
      --prefix PATH : ${lib.makeBinPath [ bubblewrap ]} \
      --prefix LD_LIBRARY_PATH : "${
        lib.makeLibraryPath [
          alsa-lib
          fontconfig
          freetype
          wayland
        ]
      }"

    # Avoid file collisions with stable bitwig-studio in the same profile.
    rm -rf "$out/share/mime" "$out/share/metainfo" "$out/share/icons"
    if [ -f "$out/share/applications/com.bitwig.BitwigStudio.desktop" ]; then
      sed \
        -e 's|^Name=Bitwig Studio$|Name=Bitwig Studio (Beta)|' \
        -e 's|^Exec=bitwig-studio|Exec=bitwig-studio-beta|' \
        "$out/share/applications/com.bitwig.BitwigStudio.desktop" \
        > "$out/share/applications/bitwig-studio-beta.desktop"
      rm "$out/share/applications/com.bitwig.BitwigStudio.desktop"
    fi
  '';

  passthru = removeAttrs (oldAttrs.passthru or { }) [ "updateScript" ];

  meta = oldAttrs.meta // {
    description = "${oldAttrs.meta.description} (Beta)";
    mainProgram = "bitwig-studio-beta";
  };
})
