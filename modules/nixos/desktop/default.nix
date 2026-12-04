{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.my.nixos.desktop;
in
{
  imports = [
    ./autologin.nix
    ./hyprland.nix
  ];

  options.my.nixos.desktop = {
    enable = lib.mkEnableOption "desktop system options";

    displayManager = lib.mkOption {
      default = "gdm";
      description = "Which display manager to use";
      example = "sddm";
      type = lib.types.enum [
        "gdm"
        "sddm"
        "lightdm"
        "none"
      ];
    };

    autoLogin.enable = lib.mkEnableOption "auto login of display manager";

    hyprland.enable = lib.mkEnableOption "Hyprland";
    gnome.enable = lib.mkEnableOption "GNOME";
    kde = {
      enable = lib.mkEnableOption "KDE";
      kdeconnect.enable = lib.mkEnableOption "KDE Connect";
      pim.enable = lib.mkEnableOption "KDE PIM";
    };
    pantheon.enable = lib.mkEnableOption "Pantheon";
  };

  config = lib.mkIf cfg.enable {
    environment = {
      sessionVariables = {
        # Hint electron apps to use wayland. Otherwise Discord will be janky.
        NIXOS_OZONE_WL = "1";

        # Trying this out to see if Plasma requires less power
        KWIN_USE_OVERLAYS = "1";

        CLUTTER_BACKEND = "wayland";
        GDK_BACKEND = "wayland";
        QT_QPA_PLATFORM = "wayland";
        SDL_VIDEODRIVER = "wayland";
      };

      systemPackages = with pkgs; [
        gparted
        nvtop
      ];
    };

    programs = lib.mkIf cfg.kde.enable {
      kde-pim.enable = cfg.kde.pim.enable;
      kdeconnect.enable = cfg.kde.kdeconnect.enable;
      partition-manager.enable = true;
    };

    services = {
      displayManager = {
        gdm = {
          enable = cfg.displayManager == "gdm";
        };
        sddm = {
          enable = cfg.displayManager == "sddm";
          wayland.enable = true;
        };
      };
      desktopManager = {
        gnome.enable = cfg.gnome.enable;
        pantheon.enable = cfg.pantheon.enable;
        plasma6.enable = cfg.kde.enable;
      };

      xserver = {
        enable = true;

        displayManager.lightdm = {
          enable = cfg.displayManager == "lightdm";
          greeters.pantheon.enable = cfg.pantheon.enable;
        };

        # Configure keymap in X11
        xkb = {
          layout = "us";
          variant = "";
        };
      };
    };
  };
}
