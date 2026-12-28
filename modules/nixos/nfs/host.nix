{ config, lib, ... }:

let
  cfg = config.my.nixos.nfs.host;
in
{
  options.my.nixos.nfs.host = {
    enable = lib.mkEnableOption "NFS host system options";
  };

  config = lib.mkIf cfg.enable {
    networking.firewall.allowedTCPPorts = [
      2049 # nfs (NFSv4)
    ];

    services.nfs = {
      server = {
        enable = true;
        exports =
          let
            opts = "rw,mp,nohide,insecure,no_subtree_check,root_squash";
          in
          ''
            /mnt/Cyberia 192.168.86.0/24(${opts}) 100.64.0.0/10(${opts})
          '';
      };
      settings.nfsd = {
        udp = false;
        vers3 = false;
      };
    };

    systemd.services.nfs-server.unitConfig.RequiresMountsFor = [ "/mnt/Cyberia" ];
  };
}
