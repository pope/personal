{
  config,
  pkgs,
  lib,
  ...
}:

let
  cfg = config.my.nixos.bluetooth;
in
{
  options.my.nixos.bluetooth = {
    enable = lib.mkEnableOption "bluetooth system options";
  };

  config = lib.mkIf cfg.enable {
    environment.systemPackages = with pkgs; [
      bluetui
    ];

    # enable bluetooth & gui paring tools - blueman
    # or you can use cli:
    # $ bluetoothctl
    # [bluetooth] # power on
    # [bluetooth] # agent on
    # [bluetooth] # default-agent
    # [bluetooth] # scan on
    # ...put device in pairing mode and wait [hex-address] to appear here...
    # [bluetooth] # pair [hex-address]
    # [bluetooth] # connect [hex-address]
    # Bluetooth devices automatically connect with bluetoothctl as well:
    # [bluetooth] # trust [hex-address]
    hardware.bluetooth = {
      enable = true;
      settings = {
        General = {
          # Enables BlueZ experimental features like battery reporting.
          Experimental = true;
          # Enables kernel ISO sockets required by BAP (Bluetooth LE Audio).
          KernelExperimental = "6fbaf188-05e0-496a-9885-d6ddfdb4e03e";
        };
      };
    };
  };
}
