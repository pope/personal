{
  alsa-lib,
  at-spi2-core,
  autoPatchelfHook,
  brotli,
  cairo,
  copyDesktopItems,
  cups,
  curl,
  dbus,
  expat,
  fetchurl,
  fontconfig,
  freetype,
  git,
  glib,
  gnused,
  gtk3,
  jq,
  lib,
  libgbm,
  libglvnd,
  libpulseaudio,
  libva,
  libx11,
  libxcb,
  libxcomposite,
  libxcursor,
  libxdamage,
  libxext,
  libxfixes,
  libxi,
  libxkbcommon,
  libxrandr,
  makeDesktopItem,
  makeWrapper,
  nix,
  nspr,
  nss,
  pango,
  pciutils,
  pipewire,
  stdenv,
  systemdLibs,
  vulkan-loader,
  wayland,
  writeShellApplication,
  zlib,
}:

let
  version = "2.0.100825";
  url = "https://development.dl2.discordapp.net/distro/phoenix/development/linux/x64/${version}/full.distro";
  hash = "sha256-DXwvix5nLvluDtKT46Urf/IEvJfuE2pXh/3+V73aVAI=";

  # Phoenix 2.0.100825+ stopped bundling hicolor icons in full.distro.
  fallbackIcon = fetchurl {
    name = "com.discord.libdiscord-512.png";
    url = "https://aur.archlinux.org/cgit/aur.git/plain/com.discord.libdiscord-512.png?h=discord-phoenix-sunbird&id=70290e17c0d9c9cba24472db7588939235c0e957";
    hash = "sha256-WcsiXe1TcQ433S4YR+fJ40ykl7xIh6KPBoK+VCG3wQc=";
  };

  runtimeLibs = [
    alsa-lib
    libgbm
    libglvnd
    libpulseaudio
    libva
    libxkbcommon
    pciutils
    pipewire
    systemdLibs
    vulkan-loader
    wayland
  ];
in
stdenv.mkDerivation (_finalAttrs: {
  pname = "discord-phoenix";
  inherit version;

  src = fetchurl {
    inherit url hash;
  };

  unpackPhase = ''
    runHook preUnpack
    mkdir -p source
    brotli -dc "$src" | tar -x -C source --strip-components=1 files
    runHook postUnpack
  '';

  sourceRoot = "source";

  strictDeps = true;

  nativeBuildInputs = [
    autoPatchelfHook
    brotli
    copyDesktopItems
    makeWrapper
  ];

  buildInputs = [
    alsa-lib
    at-spi2-core
    cairo
    cups
    dbus
    expat
    fontconfig
    freetype
    glib
    gtk3
    libgbm
    libglvnd
    libpulseaudio
    libva
    libx11
    libxcb
    libxcomposite
    libxcursor
    libxdamage
    libxext
    libxfixes
    libxi
    libxkbcommon
    libxrandr
    nspr
    nss
    pango
    pciutils
    (lib.getLib stdenv.cc.cc)
    systemdLibs
    vulkan-loader
    wayland
    zlib
  ];

  dontConfigure = true;
  dontBuild = true;
  dontStrip = true;

  appendRunpaths = [
    "${placeholder "out"}/libexec/discord-phoenix/lib/discord-phoenix"
    "${placeholder "out"}/libexec/discord-phoenix/lib/discord-phoenix/modules/discord_cef-0/discord_cef"
  ]
  ++ map (pkg: "${lib.getLib pkg}/lib") runtimeLibs;

  desktopItems = [
    (makeDesktopItem {
      # Named after the Wayland window app_id so compositors match the launcher.
      name = "com.discord.libdiscord";
      desktopName = "Discord Phoenix";
      genericName = "Internet Messenger";
      comment = "Native Rust Discord client (alpha)";
      exec = "discord-phoenix %u";
      icon = "com.discord.libdiscord";
      startupWMClass = "com.discord.libdiscord";
      categories = [
        "Network"
        "InstantMessaging"
      ];
      mimeTypes = [ "x-scheme-handler/discord" ];
      startupNotify = true;
    })
  ];

  installPhase = ''
    runHook preInstall

    mkdir -p "$out/libexec/discord-phoenix" "$out/bin" "$out/share"
    cp -a . "$out/libexec/discord-phoenix/"

    if [ -d "$out/libexec/discord-phoenix/share/icons" ]; then
      mv "$out/libexec/discord-phoenix/share/icons" "$out/share/icons"
    else
      install -Dm644 "${fallbackIcon}" "$out/share/icons/hicolor/512x512/apps/com.discord.libdiscord.png"
    fi
    if [ -d "$out/libexec/discord-phoenix/share/doc" ]; then
      mv "$out/libexec/discord-phoenix/share/doc" "$out/share/doc"
    fi
    rm -rf "$out/libexec/discord-phoenix/share"

    makeWrapper "$out/libexec/discord-phoenix/bin/discord-phoenix" "$out/bin/discord-phoenix"

    runHook postInstall
  '';

  preFixup = ''
    addAutoPatchelfSearchPath "$out/libexec/discord-phoenix/lib/discord-phoenix"
    addAutoPatchelfSearchPath "$out/libexec/discord-phoenix/lib/discord-phoenix/modules/discord_cef-0/discord_cef"
  '';

  passthru.updateScript = lib.getExe (writeShellApplication {
    name = "update-discord-phoenix";
    runtimeInputs = [
      curl
      git
      gnused
      jq
      nix
    ];
    text = ''
      REPO_ROOT="$(git rev-parse --show-toplevel 2>/dev/null || pwd)"
      TARGET_FILE="$REPO_ROOT/packages/discord-phoenix.nix"

      manifest=$(curl -fsSL "https://update.sunbird.tools/discord.json")
      latest_version=$(jq -r '.distros."linux-x86_64".version // empty' <<< "$manifest")
      latest_url=$(jq -r '.distros."linux-x86_64".url // empty' <<< "$manifest")
      latest_sha256=$(jq -r '.distros."linux-x86_64".sha256 // empty' <<< "$manifest")

      if [ -z "$latest_version" ] || [ -z "$latest_url" ] || [ -z "$latest_sha256" ]; then
        echo "Failed to determine latest Discord Phoenix linux-x86_64 release" >&2
        exit 1
      fi

      if [ "$latest_version" != "${version}" ]; then
        sri_hash=$(nix hash convert --hash-algo sha256 --to sri "$latest_sha256")
        sed -i "s|^  version = \"[^\"]*\";|  version = \"$latest_version\";|" "$TARGET_FILE"
        sed -i "s|^  url = \"[^\"]*\";|  url = \"$latest_url\";|" "$TARGET_FILE"
        sed -i "s|^  hash = \"[^\"]*\";|  hash = \"$sri_hash\";|" "$TARGET_FILE"
      fi
    '';
  });

  meta = {
    description = "Native Rust Discord client (alpha)";
    homepage = "https://discord.com/";
    license = lib.licenses.unfree;
    mainProgram = "discord-phoenix";
    platforms = [ "x86_64-linux" ];
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
  };
})
