{
  pkgs,
  config,
  lib,
  ...
}:

let
  cfg = config.my.nixos.desktop;
  # Defer to KWallet when KDE is also enabled.
  enableGnomeKeyring = !cfg.kde.enable;
in
{
  config = lib.mkIf (cfg.enable && cfg.hyprland.enable) {
    assertions = [
      {
        assertion = config.hardware.graphics.enable;
        message = "Hardware Graphics must be enabled";
      }
    ];

    hardware.acpilight.enable = true;

    programs = {
      dconf.enable = true;

      hyprland = {
        enable = true;
        withUWSM = true;
      };

      thunar = {
        enable = true;
        plugins = with pkgs; [
          thunar-archive-plugin
          thunar-media-tags-plugin
          thunar-volman
        ];
      };

      xwayland.enable = true;
    };

    security = {
      pam.services = {
        greetd = {
          inherit enableGnomeKeyring;
        };
        hyprlock = { };
      };
      polkit.enable = true;
    };

    services = {
      dbus = {
        enable = true;
        packages = with pkgs; [
          dconf
          gcr_4
        ];
      };
      geoclue2.enable = true;
      gnome.gnome-keyring.enable = enableGnomeKeyring;
      graphical-desktop.enable = true;
      gvfs.enable = true;
      power-profiles-daemon.enable = lib.mkDefault true;
      tumbler.enable = true;
      udev.packages = with pkgs; [
        gnome-settings-daemon
      ];
      udisks2.enable = true;
      upower.enable = true;
      xserver.desktopManager.runXdgAutostartIfNone = true;
    };

    xdg.portal = {
      enable = true;
      extraPortals = [ pkgs.xdg-desktop-portal-gtk ];
      config.hyprland = {
        default = [ "hyprland" ] ++ lib.optional cfg.kde.enable "kde" ++ [ "gtk" ];
      }
      // lib.optionalAttrs cfg.kde.enable {
        "org.freedesktop.impl.portal.Secret" = [ "kwallet" ];
        "org.freedesktop.impl.portal.Settings" = [
          "gtk"
          "kde"
        ];
      };
    };
  };
}
