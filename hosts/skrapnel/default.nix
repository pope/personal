# Edit this configuration file to define what should be installed on
# your system.  Help is available in the configuration.nix(5) man page
# and in the NixOS manual (accessible by running ‘nixos-help’).

{
  inputs,
  ...
}:

{
  imports = [
    inputs.nixos-hardware.nixosModules.common-cpu-intel
    inputs.nixos-hardware.nixosModules.common-gpu-intel
    inputs.nixos-hardware.nixosModules.common-pc
    inputs.nixos-hardware.nixosModules.common-pc-ssd
    # Include the results of the hardware scan.
    ./hardware-configuration.nix
    ./backup.nix
    ./webservices.nix
  ];

  boot = {
    # Bootloader.
    loader = {
      systemd-boot = {
        enable = true;
        configurationLimit = 10;
      };
      efi.canTouchEfiVariables = true;
    };

    supportedFilesystems = [ "ntfs" ];
  };

  documentation = {
    nixos.enable = false;
    doc.enable = false;
    info.enable = false;
  };

  networking = {
    hostName = "skrapnel"; # Define your hostname.
    firewall = {
      enable = true;
      allowPing = true;
    };
  };

  fileSystems = {
    "/mnt/Cyberia" = {
      device = "/dev/disk/by-label/T5-EVO";
      fsType = "ext4";
      options = [
        "rw"
        "noatime"
        "nodev"
        "noexec"
        "nosuid"
        "nofail"
        "x-systemd.before=local-fs.target"
        "x-systemd.device-timeout=30s"
      ];
    };
  };

  services.fwupd.enable = true;

  systemd.oomd.enableSystemSlice = true;

  zramSwap.enable = true;

  my.nixos = {
    gpu.intel.enable = true;
    nfs.host.enable = true;
    nix = {
      enable = true;
      # Managed by services.harmonia.gc in webservices.nix so recently uploaded
      # cache paths are retained via keepRecent.
      gc.enable = false;
    };
    samba = {
      enable = true;
      shares = {
        Cyberia.path = "/mnt/Cyberia";
      };
    };
    sops.enable = true;
    system.enable = true;
    tailscale = {
      enable = true;
      exitNode.enable = true;
    };
    vyprvpn.enable = true;
  };

  # This value determines the NixOS release from which the default
  # settings for stateful data, like file locations and database versions
  # on your system were taken. It‘s perfectly fine and recommended to leave
  # this value at the release version of the first install of this system.
  # Before changing this value read the documentation for this option
  # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html).
  system.stateVersion = "24.05"; # Did you read the comment?
}
