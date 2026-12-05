{
  pkgs,
  config,
  lib,
  ...
}:

let
  cfg = config.my.home.multimedia.audio;
in
{
  options.my.home.multimedia.audio = {
    enable = lib.mkEnableOption "Audio tool home options";
  };

  config = lib.mkIf cfg.enable {
    home.packages =
      with pkgs;
      [
        convert-48khz
        convert-to-opus
      ]
      ++ lib.optionals stdenv.hostPlatform.isLinux [
        amigo-sampler
        bitwig-studio
        bitwig-connect-control-panel
        chow-tape-model
        distrho-ports
        (withCpuTuning gearmulator)
        lsp-plugins
        qpwgraph
        reaper
        renoise-mine
        surge
        tytools
        vcv-rack-pro
        vital-latest
        wiremix
        zenity # For VCV Rack plugins
      ];

    home.sessionVariables = lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
      RACK_SYSTEM_DIR = "${pkgs.vcv-rack-pro}/opt/VCV";
    };
  };
}
