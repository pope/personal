{
  pkgs,
  config,
  lib,
  osConfig ? null,
  ...
}:

let
  cfg = config.my.home.gtk;
  fontResolution =
    if osConfig != null && osConfig.my.nixos.fonts.enable then
      osConfig.my.nixos.fonts.resolution
    else
      "default";
  xftHinting = if fontResolution == "high" then 0 else 1;
  xftHintStyle =
    if fontResolution == "high" then
      "hintnone"
    else if fontResolution == "low" then
      "hintfull"
    else
      "hintslight";
  xftRgba = if fontResolution == "high" then "none" else "rgb";
in
{
  imports = [
    ./breeze.nix
    ./catppuccin.nix
    ./dracula.nix
    ./tokyonight.nix
  ];

  options.my.home.gtk = {
    enable = lib.mkEnableOption "GTK home options";
    disableQt = lib.mkEnableOption "Disable QT settings";

    darkTheme = lib.mkEnableOption "dark theme settings";
    theme = lib.mkOption {
      type = lib.types.enum [
        "catppuccin"
        "dracula"
        "tokyonight"
        "breeze"
      ];
      default = "breeze";
      description = ''
        Which theme to use with GTK.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    home.packages = with pkgs; [
      adwaita-icon-theme
      gnome-themes-extra
    ];

    dconf.settings."org/gnome/desktop/interface" = {
      color-scheme = if cfg.darkTheme then "prefer-dark" else "prefer-light";
    };

    gtk = {
      enable = true;

      cursorTheme = {
        inherit (config.home.pointerCursor) name size package;
      };

      font = {
        name = "Work Sans";
        package = pkgs.work-sans;
        size = 11;
      };

      gtk2 = {
        configLocation = "${config.xdg.configHome}/gtk-2.0/gtkrc";
        extraConfig = ''
          gtk-xft-antialias=1
          gtk-xft-hinting=${toString xftHinting}
          gtk-xft-hintstyle="${xftHintStyle}"
          gtk-xft-rgba="${xftRgba}"
        '';
        # Add a force here since using Plasma de-symlink-ifies this.
        # See https://github.com/nix-community/home-manager/pull/7073
        force = true;
      };

      gtk3.extraConfig = {
        gtk-xft-antialias = 1;
        gtk-xft-hinting = xftHinting;
        gtk-xft-hintstyle = xftHintStyle;
        gtk-xft-rgba = xftRgba;

        gtk-application-prefer-dark-theme = if cfg.darkTheme then 1 else 0;
      };

      gtk4 = {
        inherit (config.gtk) theme;
        extraConfig = {
          gtk-application-prefer-dark-theme = if cfg.darkTheme then 1 else 0;
        };
      };
    };

    home.pointerCursor = {
      enable = true;
      size = 24;
      gtk.enable = true;
      x11.enable = true;
    };

    # When this is enabled, KDE and Plasma don't work for Wayland.
    # But this is the style I like for non-KDE stuff, so will re-work later.
    qt = {
      enable = !cfg.disableQt;
      platformTheme.name = "gtk3";
    };

    services.xsettingsd = {
      enable = true;
      settings = {
        "Gtk/CursorThemeName" = "${config.gtk.cursorTheme.name}";
        "Net/IconThemeName" = "${config.gtk.iconTheme.name}";
        "Net/ThemeName" = "${config.gtk.theme.name}";
      };
    };

    # Only run standalone xsettingsd in Hyprland; KDE manages its own via kded6.
    systemd.user.services.xsettingsd.Service.ExecCondition = ''
      ${pkgs.systemd}/lib/systemd/systemd-xdg-autostart-condition "wlroots:Hyprland" ""
    '';
  };
}
