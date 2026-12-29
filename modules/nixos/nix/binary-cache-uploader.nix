{
  config,
  lib,
  pkgs,
  ...
}:

let
  nixCfg = config.my.nixos.nix;
  cfg = nixCfg.binaryCacheUploader;
  tailscaleCacheHost = "skrapnel.gumiho-matrix.ts.net";
  localCacheHost = "skrapnel.lan";
  queueDir = "/run/nix-cache-upload";

  uploadHookScript = pkgs.writeShellApplication {
    name = "nix-cache-upload-hook";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.util-linux
    ];
    text = ''
      # Non-daemon / chroot-store builds invoke post-build-hook as the calling
      # user rather than root; skip them so permission errors never abort builds.
      if [ "$(id -u)" -ne 0 ] || [ -z "''${OUT_PATHS:-}" ]; then
        exit 0
      fi

      IFS=' ' read -ra out_paths <<< "$OUT_PATHS"

      mkdir -p "${queueDir}"
      (
        flock 9
        printf '%s\n' "''${out_paths[@]}" >> "${queueDir}/queue"
      ) 9>"${queueDir}/lock"
    '';
  };

  uploadWorkerScript = pkgs.writeShellApplication {
    name = "nix-cache-upload-worker";
    runtimeEnv = {
      NIX_SSHOPTS = "-i ${config.sops.secrets.nix-cache-upload-key.path} -o ConnectTimeout=5 -o BatchMode=yes -o ServerAliveInterval=15 -o ServerAliveCountMax=3";
    };
    runtimeInputs = [
      config.nix.package
      pkgs.coreutils
      pkgs.openssh
      pkgs.util-linux
    ];
    text = ''
      remote="ssh-ng://nix-cache-upload@${cfg.host}"
      copy_args=(
        --no-check-sigs
        --substitute-on-destination
        --to "$remote"
      )

      mkdir -p "${queueDir}"

      while true; do
        # 1. Drain `queue` into `batch` under lock. Kept outside an `if`
        # condition so `set -e` stays active (never unlink `queue` on error).
        (
          flock 9
          if [ -e "${queueDir}/queue" ]; then
            cat "${queueDir}/queue" >> "${queueDir}/batch"
            rm -f "${queueDir}/queue"
          fi
        ) 9>"${queueDir}/lock"

        if [ ! -s "${queueDir}/batch" ]; then
          rm -f "${queueDir}/batch"
          break
        fi

        # 2. Deduplicate and drop paths removed by GC (keep dangling symlinks).
        mapfile -t raw_paths < <(sort -u "${queueDir}/batch")
        paths=()
        for p in "''${raw_paths[@]}"; do
          if [ -e "$p" ] || [ -L "$p" ]; then
            paths+=("$p")
          fi
        done

        if [ "''${#paths[@]}" -eq 0 ]; then
          rm -f "${queueDir}/batch"
          continue
        fi

        # Rewrite `batch` atomically so retries stay compact and survive signals.
        printf '%s\n' "''${paths[@]}" > "${queueDir}/batch.tmp"
        mv -f "${queueDir}/batch.tmp" "${queueDir}/batch"

        # 3. Copy the batch; on failure, check if the remote is reachable.
        if ! nix copy "''${copy_args[@]}" "''${paths[@]}"; then
          if ! nix store ping --store "$remote" >/dev/null 2>&1; then
            # Remote offline: keep `batch` intact for retry and back off briefly.
            sleep 2
            exit 1
          fi

          # Remote reachable: retry one path at a time so one bad path cannot
          # wedge the queue, while saving remaining paths if the remote drops.
          remaining=()
          failed_remote=0
          for p in "''${paths[@]}"; do
            if [ "$failed_remote" -eq 1 ]; then
              remaining+=("$p")
              continue
            fi
            if ! nix copy "''${copy_args[@]}" "$p"; then
              if ! nix store ping --store "$remote" >/dev/null 2>&1; then
                remaining+=("$p")
                failed_remote=1
              else
                echo "Dropping uncopyable store path: $p" >&2
              fi
            fi
          done

          if [ "$failed_remote" -eq 1 ]; then
            printf '%s\n' "''${remaining[@]}" > "${queueDir}/batch.tmp"
            mv -f "${queueDir}/batch.tmp" "${queueDir}/batch"
            sleep 2
            exit 1
          fi
        fi

        # 4. Clear `batch` only after upload completes, then loop for new work.
        rm -f "${queueDir}/batch"
      done
    '';
  };

  nixCached = pkgs.writeShellApplication {
    name = "nix-cached";
    runtimeInputs = [ config.nix.package ];
    text = ''
      exec nix --option post-build-hook ${lib.getExe uploadHookScript} "$@"
    '';
  };
in
{
  options.my.nixos.nix.binaryCacheUploader = {
    enable = lib.mkEnableOption "binary cache upload hook and nix-cached helper";
    automatic = lib.mkEnableOption "automatically upload all local builds via post-build-hook";
    host = lib.mkOption {
      type = lib.types.str;
      default = tailscaleCacheHost;
      description = "Hostname to upload Nix store paths to via ssh-ng.";
    };
  };

  config = lib.mkIf (nixCfg.enable && cfg.enable) {
    assertions = [
      {
        assertion = config.my.nixos.sops.enable;
        message = "my.nixos.nix.binaryCacheUploader requires my.nixos.sops.enable = true";
      }
    ];

    environment.systemPackages = [ nixCached ];

    nix.settings.post-build-hook = lib.mkIf cfg.automatic (lib.getExe uploadHookScript);

    programs.ssh.knownHosts.skrapnel = {
      hostNames = [
        tailscaleCacheHost
        localCacheHost
        "skrapnel"
      ];
      # Skrapnel's SSH host key (/etc/ssh/ssh_host_ed25519_key.pub on skrapnel).
      publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIKzMsPAOwFsEfnVIRE05tPeRu/XR6LfV+XL4YJ5UxySw";
    };

    sops.secrets.nix-cache-upload-key = { };

    systemd = {
      tmpfiles.rules = [
        "d ${queueDir} 0755 root root -"
      ];

      paths.nix-cache-upload = {
        description = "Watch Nix binary cache upload queue";
        wantedBy = [ "paths.target" ];
        pathConfig = {
          PathExists = "${queueDir}/queue";
          Unit = "nix-cache-upload.service";
        };
      };

      services.nix-cache-upload = {
        description = "Upload queued Nix store paths to skrapnel";
        # Disable start rate limiting on the service so bursts of builds do not
        # hit StartLimitBurst=5/10s and propagate permanent failure to the path unit.
        unitConfig.StartLimitIntervalSec = 0;
        serviceConfig = {
          Type = "oneshot";
          ExecStart = lib.getExe uploadWorkerScript;
        };
      };
    };
  };
}
