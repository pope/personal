{ config, lib, ... }:

let
  cfg = config.my.nixos.arrs;
  user = config.my.nixos.mainUser;
  inherit (cfg) group;
in
{
  imports = [
    ./sabnzbd.nix
  ];

  options.my.nixos.arrs = {
    enable = lib.mkEnableOption "*arr system options";

    group = lib.mkOption {
      type = lib.types.str;
      default = "users";
      description = "The user group to use for the servers";
    };

    requiresMountsFor = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Mount paths that media *arr services require before starting";
    };
  };

  config = lib.mkIf cfg.enable {
    services = {
      lidarr = {
        inherit group user;
        enable = true;
        openFirewall = false; # 8686
        settings.server.bindaddress = "127.0.0.1";
      };
      prowlarr = {
        enable = true;
        openFirewall = false; # 9696
        settings.server.bindaddress = "127.0.0.1";
      };
      radarr = {
        inherit group user;
        enable = true;
        openFirewall = false; # 7878
        settings.server.bindaddress = "127.0.0.1";
      };
      readarr = {
        inherit group user;
        enable = false;
        openFirewall = false; # 8787
      };
      sonarr = {
        inherit group user;
        enable = true;
        openFirewall = false; # 8989
        settings.server.bindaddress = "127.0.0.1";
      };
      whisparr = {
        inherit group user;
        enable = false;
        openFirewall = false; # 6969
      };
    };

    # Harden privileges and isolate home directory access since the services run as mainUser.
    systemd.services =
      lib.genAttrs
        (builtins.filter (name: config.services.${name}.enable) [
          "lidarr"
          "prowlarr"
          "radarr"
          "readarr"
          "sonarr"
          "whisparr"
        ])
        (name: {
          serviceConfig = {
            NoNewPrivileges = true;
            PrivateTmp = true;
            ProtectHome = true;
            RestrictSUIDSGID = true;
          };
          unitConfig = lib.mkIf (name != "prowlarr" && cfg.requiresMountsFor != [ ]) {
            RequiresMountsFor = cfg.requiresMountsFor;
          };
        });
  };
}
