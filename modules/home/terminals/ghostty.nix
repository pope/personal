{
  config,
  pkgs,
  lib,
  ...
}:

let
  cfg = config.my.home.terminals.ghostty;

  inherit (config.my.home.shell) loginShell;
  inherit (config.my.home.theme) colorScheme;
in
{
  options.my.home.terminals.ghostty = {
    enable = lib.mkEnableOption "Ghostty terminal home options";
    fontSize = lib.mkOption {
      type = lib.types.number;
      default = 12;
      description = ''
        The font size to use
      '';
    };
    shaders = {
      enable = lib.mkEnableOption "Ghostty custom shaders";
      animation = lib.mkOption {
        type = lib.types.enum [
          "true"
          "false"
          "always"
          "cursor"
        ];
        default = if pkgs.stdenv.hostPlatform.isDarwin then "true" else "cursor";
        description = ''
          Value for Ghostty's custom-shader-animation setting.
          "cursor" (patched Linux builds only) animates for ~600ms after cursor
          movement and then parks the render timer at 0 FPS while idle.
          Using "always" avoids paused cursor-trail frames on unfocus when
          using a line cursor, at the cost of higher GPU/battery usage on
          unfocused surfaces.
        '';
      };
      files = lib.mkOption {
        type = lib.types.listOf (lib.types.either lib.types.path lib.types.str);
        default = [
          "${pkgs.ghostty-cursor-trails}/share/ghostty-cursor-trails/boo-cursor.glsl"
        ];
        description = ''
          List of GLSL shader paths to load via Ghostty's custom-shader setting.
        '';
      };
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = !cfg.shaders.enable || cfg.shaders.files != [ ];
        message = "my.home.terminals.ghostty.shaders.files must not be empty when shaders.enable is true.";
      }
    ];

    programs.ghostty = {
      enable = true;
      package =
        if pkgs.stdenv.hostPlatform.isDarwin then pkgs.ghostty-bin else config.lib.nixGL.wrap pkgs.ghostty;
      enableFishIntegration = config.my.home.shell.fish.enable;
      enableZshIntegration = config.my.home.shell.zsh.enable;
      installBatSyntax = !pkgs.stdenv.hostPlatform.isDarwin;
      settings =
        let
          themes = {
            rose-pine = "Rose Pine";
            catppuccin = "Catppuccin Mocha";
            dracula = "Dracula";
            tokyonight = "TokyoNight Storm";
          };
        in
        {
          theme = themes.${colorScheme};
          adjust-cell-height = "40%";
          gtk-toolbar-style = "flat";
          background-blur = true;
          background-opacity = 0.85;
          command = lib.mkIf (loginShell != null) loginShell;
          config-file = [ "?overrides" ];
          cursor-style = "bar";
          custom-shader = lib.mkIf cfg.shaders.enable cfg.shaders.files;
          custom-shader-animation = lib.mkIf cfg.shaders.enable cfg.shaders.animation;
          font-family = [
            ""
            "monospace"
          ];
          font-size = cfg.fontSize;
          window-decoration = "auto";
          window-theme = "ghostty";
        };
    };

    # Adding these so if we want to play around with shaders in the override,
    # it's available. For tuning any of these, we have to make a copy and load that.
    xdg.configFile = {
      "ghostty/shaders/cursor-shaders".source = "${pkgs.cursor-shaders}/share/cursor-shaders/ghostty";
      "ghostty/shaders/ghostty-cursor-trails".source =
        "${pkgs.ghostty-cursor-trails}/share/ghostty-cursor-trails";
      "ghostty/shaders/ghostty-shaders".source = "${pkgs.ghostty-shaders}/share/ghostty-shaders";
    };
  };
}
