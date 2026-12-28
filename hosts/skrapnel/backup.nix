{ pkgs, ... }:

{
  fileSystems = {
    "/mnt/Backup" = {
      device = "/dev/disk/by-label/Cyberia";
      fsType = "ext4";
      options = [
        "rw"
        "noatime"
        "nodev"
        "noexec"
        "nosuid"
        "nofail"
        "x-systemd.device-timeout=30s"
      ];
    };
  };

  my.nixos.idrive.enable = true;

  systemd = {
    services.cyberia-backup = {
      description = "Cyberia rsync daily backup service";
      path = with pkgs; [
        coreutils
        findutils
        rsync
        util-linux
      ];
      script = ''
        if ! mountpoint -q /mnt/Cyberia || ! mountpoint -q /mnt/Backup; then
          echo "Required mountpoint (/mnt/Cyberia or /mnt/Backup) is not mounted. Aborting." >&2
          exit 1
        fi

        LASTBACKUP=$(find /mnt/Backup/ -maxdepth 1 -iname "Cyberia.*" -type d | sort | tail -1)
        BACKUP="/mnt/Backup/Cyberia.$(date -d today +"%Y%m%d")"

        TO_CLEANUP="/mnt/Backup/Cyberia.$(date -d "7 days ago" +"%Y%m%d")"

        if [ -d "$BACKUP" ]; then
          echo "$BACKUP is already backed up. Skipping."
        else
          echo "Backing up $BACKUP from $LASTBACKUP"
          rsync -av --exclude=lost+found/ --link-dest="$LASTBACKUP" /mnt/Cyberia/ "$BACKUP"
          # If the sync succeeds, then clean up the backup 7 days ago, unless
          # that backup was from the 1st or 15th.
          if [ $? -eq 0 ] && [[ ! "$TO_CLEANUP" =~ (01|15)$ ]]; then
            echo "Removing $TO_CLEANUP from 7 days ago"
            rm -rf "$TO_CLEANUP"
          else
            echo "Keeping $TO_CLEANUP from 7 days ago"
          fi
          echo "$BACKUP done."
        fi
      '';
      unitConfig.RequiresMountsFor = [
        "/mnt/Backup"
        "/mnt/Cyberia"
      ];
      serviceConfig.Type = "oneshot";
    };

    timers.cyberia-backup = {
      description = "Cyberia rsync daily backup timer";
      wantedBy = [ "timers.target" ];
      timerConfig = {
        # Use OnCalendar instead of OnUnitActiveSec so an initial missing-drive
        # failure does not leave the oneshot timer permanently elapsed.
        OnCalendar = "00/6:00:00";
      };
    };
  };
}
