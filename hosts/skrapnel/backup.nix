{ lib, pkgs, ... }:

let
  backupScript = pkgs.writeShellApplication {
    name = "cyberia-backup";
    runtimeInputs = with pkgs; [
      coreutils
      rsync
      util-linux
    ];
    text = ''
      shopt -s nullglob

      if ! mountpoint -q /mnt/Cyberia || ! mountpoint -q /mnt/Backup; then
        echo "Required mountpoint (/mnt/Cyberia or /mnt/Backup) is not mounted. Aborting." >&2
        exit 1
      fi

      today=$(date +"%Y%m%d")
      cutoff=$(date -d "$today 12:00 7 days ago" +"%Y%m%d")
      readonly backup="/mnt/Backup/Cyberia.$today"
      readonly cutoff
      if [ -d "$backup" ]; then
        echo "$backup is already backed up. Skipping."
        exit 0
      fi

      # Fixed-width YYYYMMDD names sort chronologically in glob order.
      last_backup=""
      for snap in /mnt/Backup/Cyberia.[0-9][0-9][0-9][0-9][0-9][0-9][0-9][0-9]; do
        if [ -d "$snap" ] && [ ! -L "$snap" ]; then
          last_backup="$snap"
        fi
      done
      readonly last_backup

      rsync_args=(-av --exclude=lost+found/)
      if [ -n "$last_backup" ]; then
        echo "Backing up $backup using link-dest $last_backup"
        rsync_args+=(--link-dest="$last_backup")
      else
        echo "Backing up $backup (no previous snapshot)"
      fi

      rsync "''${rsync_args[@]}" /mnt/Cyberia/ "$backup"

      # Prune non-1st/15th snapshots from 7+ days ago so snapshots missed
      # while skrapnel was offline do not accumulate.
      for snap in /mnt/Backup/Cyberia.[0-9][0-9][0-9][0-9][0-9][0-9][0-9][0-9]; do
        if [ "$snap" = "$backup" ] || [ ! -d "$snap" ] || [ -L "$snap" ]; then
          continue
        fi
        snap_date="''${snap##*.}"
        if [[ ! "$snap_date" > "$cutoff" ]]; then
          if [[ "$snap_date" =~ (01|15)$ ]]; then
            echo "Keeping $snap (1st/15th snapshot)"
          else
            echo "Removing $snap (at or before cutoff $cutoff)"
            rm -rf -- "$snap"
          fi
        fi
      done

      echo "$backup done."
    '';
  };
in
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
      unitConfig.RequiresMountsFor = [
        "/mnt/Backup"
        "/mnt/Cyberia"
      ];
      serviceConfig = {
        Type = "oneshot";
        ExecStart = lib.getExe backupScript;
      };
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
