{ config, lib, ... }:

let
  cfg = config.my.nixos.idrive;
in
{
  options.my.nixos.idrive = {
    enable = lib.mkEnableOption "IDrive backup options";
  };

  config = lib.mkIf cfg.enable {
    virtualisation = {
      podman.enable = true;

      oci-containers = {
        backend = "podman";

        containers.idrive = {
          image = "ghcr.io/snorre-k/idrive-docker:3.10.0";
          volumes = [
            "idrive:/opt/IDriveForLinux/idriveIt"
            "/mnt/Cyberia:/N:ro"
          ];
          autoRemoveOnStop = false;
          autoStart = true;
          environment = {
            TZ = config.time.timeZone;
          };
        };
      };
    };

    # Prevent IDrive from starting against an empty /mnt/Cyberia directory if
    # the external drive is unavailable (since /mnt/Cyberia uses nofail).
    systemd.services.podman-idrive = {
      unitConfig = {
        ConditionPathIsMountPoint = "/mnt/Cyberia";
        RequiresMountsFor = [ "/mnt/Cyberia" ];
      };
      serviceConfig = {
        Nice = 19;
        CPUSchedulingPolicy = "idle";
        IOSchedulingClass = "idle";
      };
    };
  };
}
