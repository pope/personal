# Edit this configuration file to define what should be installed on
# your system.  Help is available in the configuration.nix(5) man page
# and in the NixOS manual (accessible by running ‘nixos-help’).

{
  inputs,
  lib,
  pkgs,
  ...
}:

{
  imports = [
    inputs.musnix.nixosModules.musnix
    inputs.nixos-hardware.nixosModules.common-cpu-amd
    inputs.nixos-hardware.nixosModules.common-cpu-amd-pstate
    inputs.nixos-hardware.nixosModules.common-gpu-amd
    inputs.nixos-hardware.nixosModules.common-pc
    inputs.nixos-hardware.nixosModules.common-pc-ssd
    # Include the results of the hardware scan.
    ./hardware-configuration.nix
  ];

  boot = {
    # Bootloader.
    loader = {
      systemd-boot.enable = false;
      efi.canTouchEfiVariables = true;
      grub = rec {
        enable = true;

        configurationLimit = 10;
        default = "saved";
        device = "nodev";
        efiSupport = true;
        extraEntries = ''
          menuentry "Firmware" { fwsetup }
          submenu "Reboot / Shutdown" {
            menuentry "Reboot" { reboot }
            menuentry "Shut Down" { halt }
          }
        '';
        splashImage = "${theme}/background.png";
        theme = "${pkgs.p5r-grub}/joker";
        useOSProber = true;
      };
    };

    # resumeDevice = (builtins.head config.swapDevices).device;
    #
    supportedFilesystems = [ "ntfs" ];

    binfmt.emulatedSystems = [ "aarch64-linux" ];

    # Removes the following warning:
    #     warning: mdadm: Neither MAILADDR nor PROGRAM has been set.
    #     This will cause the `mdmon` service to crash.
    # See https://github.com/NixOS/nixpkgs/issues/254807
    swraid.enable = false;
  };

  fileSystems = {
    # "/media/win-cyberia" = {
    #   device = "/dev/disk/by-label/Cyberia";
    #   fsType = "ntfs-3g";
    #   options = [ "rw" "noauto,uid=1000,gid=100" "noatime" ];
    # };
    "/media/games" = {
      device = "/dev/disk/by-uuid/4E6C34A7471DA75A";
      fsType = "ntfs";
      options = [
        "rw"
        "uid=1000"
        "gid=100"
        # Do not stall or halt boot if the NTFS drive is absent or hibernated by Windows.
        "nofail"
        "x-systemd.device-timeout=10s"
      ];
    };
  };

  services.fwupd.enable = true;

  services.sunshine = {
    enable = true;
    autoStart = false;
    capSysAdmin = true;
    openFirewall = true;
  };

  # TODO(pope): Remove after PR #576824 lands in nixpkgs/nixos-unstable.
  services.avahi = {
    publish = {
      enable = lib.mkForce null;
      userServices = lib.mkForce null;
    };
    settings.publish = {
      disable-publishing = false;
      disable-user-service-publishing = false;
      publish-addresses = true;
    };
  };

  networking = {
    hostName = "unicron"; # Define your hostname.

    # networking.wireless.enable = true;  # Enables wireless support via wpa_supplicant.

    # Configure network proxy if necessary
    # proxy = {
    #   default = "http://user:password@proxy:port/";
    #   noProxy = "127.0.0.1,localhost,internal.domain";
    # };

    firewall.enable = true;
    firewall.allowedTCPPorts = [ 24800 ];

    interfaces.eno1.wakeOnLan.enable = true;
  };

  time.hardwareClockInLocalTime = true;

  virtualisation.docker.enable = true;
  users.users.${config.my.nixos.mainUser}.extraGroups = [ "docker" ];

  musnix.enable = true;
  my.nixos = {
    bluetooth.enable = true;
    desktop = {
      enable = true;
      autoLogin.enable = false;
      displayManager = "sddm";
      gnome.enable = false;
      kde = {
        enable = true;
        kdeconnect.enable = true;
        pim.enable = true;
      };
      hyprland.enable = true;
    };
    displaycal.enable = true;
    flatpak.enable = true;
    foldingathome.enable = false;
    fonts = {
      enable = true;
      resolution = "high";
    };
    gaming = {
      enable = true;
      steam.enable = true;
      ntsync.enable = true;
      scx.enable = true;
      preferredOutput = "HDMI-A-2";
    };
    gpu.amd = {
      enable = true;
      rocm.enable = true;
    };
    keyboards.enable = true;
    nfs.client.enable = true;
    nix = {
      enable = true;
      binaryCacheSubstitutor.enable = true;
      binaryCacheUploader = {
        enable = true;
        automatic = true;
        host = "skrapnel.lan";
      };
    };
    onepassword.enable = true;
    printing.enable = true;
    sops.enable = true;
    sound.enable = true;
    system.enable = true;
    tailscale.enable = true;
    v4l2loopback.enable = true;
    virtualization.enable = true;
    yabridge.enable = true;
  };

  # This value determines the NixOS release from which the default
  # settings for stateful data, like file locations and database versions
  # on your system were taken. It‘s perfectly fine and recommended to leave
  # this value at the release version of the first install of this system.
  # Before changing this value read the documentation for this option
  # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html).
  system.stateVersion = "24.05"; # Did you read the comment?
}
