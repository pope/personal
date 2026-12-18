{
  fetchurl,
  pipewire,
  renoise,
  stdenv,
}:

let
  version = "355";
  releasePath =
    if stdenv.hostPlatform.system == "x86_64-linux" then
      fetchurl rec {
        name = "rns_${version}_linux_x86_64.tar.gz";
        url = "https://skrapnel.gumiho-matrix.ts.net/nix-files/software/${name}";
        hash = "sha256-hu/QGUqaazKYmNzSv4PsBGxQiU8IyyQwbl0vya4rAXc=";
      }
    else
      fetchurl rec {
        name = "rns_${version}_linux_arm64.tar.gz";
        url = "https://skrapnel.gumiho-matrix.ts.net/nix-files/software/${name}";
        hash = "sha256-2yO7k5FnbTUl31gB3SpvdfXQbtBMPnAld1X5niJOHjU=";
      };
in
# Use PipeWire's JACK library directly instead of libjack2 so Renoise connects
# to PipeWire JACK natively (equivalent to running under pw-jack) from both CLI
# and the .desktop launcher without polluting LD_LIBRARY_PATH.
(renoise.override {
  inherit releasePath;
  libjack2 = pipewire.jack;
}).overrideAttrs
  (oldAttrs: {
    version = "3.5.5";
    __intentionallyOverridingVersion = true;
    passthru = removeAttrs (oldAttrs.passthru or { }) [ "updateScript" ];
  })
