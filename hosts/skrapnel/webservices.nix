{
  config,
  pkgs,
  lib,
  ...
}:

let
  arrsConfig =
    map
      (name: rec {
        inherit name;
        service = lib.strings.toLower name;
        inherit (config.services."${service}".settings.server) port;
      })
      [
        "Prowlarr"
        "Radarr"
        "Lidarr"
        "Sonarr"
      ];
  jellyfinConfig = {
    name = "Jellyfin";
    service = "jellyfin";
    port = 8096;
  };
  sabnzbdConfig = {
    name = "SABnzbd";
    service = "sabnzbd";
    inherit (config.my.nixos.arrs.sabnzbd) port;
  };

  tailscaleHost = "${config.networking.hostName}.gumiho-matrix.ts.net";
  # Second HTTPS port (mnemonic: [0]443 -> 1443) for Resilio Sync, whose WebUI
  # hardcodes /gui/ and does not support custom subpaths.
  resilioHttpsPort = 1443;
  # Third HTTPS port (mnemonic: 2443) for Owncast, which also expects to live
  # at the domain root.
  owncastHttpsPort = 2443;

  configToLink =
    { name, service, ... }:
    {
      "${name}" = rec {
        href = "https://${tailscaleHost}/${service}/";
        icon = service;
        siteMonitor = href;
      };

    };
in
{
  my.nixos.arrs = {
    enable = true;
    requiresMountsFor = [ "/mnt/Cyberia" ];
  };

  networking.firewall.interfaces."tailscale0".allowedTCPPorts = [
    80
    443
    resilioHttpsPort
    owncastHttpsPort
  ];

  services = {
    caddy = {
      enable = true;
      virtualHosts = {
        "${tailscaleHost}".extraConfig = ''
          encode
          reverse_proxy 127.0.0.1:${toString config.services.homepage-dashboard.listenPort}

        ''
        + (lib.strings.concatMapStrings
          (
            { service, port, ... }:
            ''
              redir /${service} /${service}/
              handle /${service}/* {
                reverse_proxy 127.0.0.1:${toString port}
              }
            ''
          )
          (
            arrsConfig
            ++ [
              jellyfinConfig
              sabnzbdConfig
            ]
          )
        )
        + ''

          redir /syncthing /syncthing/
          handle /syncthing/* {
            uri strip_prefix /syncthing
            reverse_proxy ${config.services.syncthing.guiAddress}
          }

          redir /nix-files /nix-files/
          handle /nix-files/* {
            uri strip_prefix /nix-files
            root * /mnt/Cyberia/nix-files
            file_server browse
          }

          handle_path /nix-cache/* {
            reverse_proxy ${config.services.harmonia.cache.settings.bind}
          }
        '';

        "${tailscaleHost}:${toString resilioHttpsPort}".extraConfig = ''
          encode
          reverse_proxy 127.0.0.1:${toString config.services.resilio.httpListenPort}
        '';

        "${tailscaleHost}:${toString owncastHttpsPort}".extraConfig = ''
          encode
          reverse_proxy 127.0.0.1:${toString config.services.owncast.port}
        '';
      };
    };

    glances.enable = true;
    homepage-dashboard = {
      enable = true;
      allowedHosts =
        (lib.strings.concatMapStringsSep ","
          (x: "${x}:${toString config.services.homepage-dashboard.listenPort}")
          [
            "localhost"
            "127.0.0.1"
          ]
        )
        + ",${tailscaleHost}";
      openFirewall = false;
      settings = {
        title = "Skrapnel Homepage";
        background = {
          # Shout out to Pawel Czerwinski
          image = "https://images.unsplash.com/photo-1613327986042-63d4425a1a5d?auto=format&fit=crop&w=2560&q=80";
          blur = "md";
        };
        cardBlur = "sm";
        layout = [
          {
            Glances = {
              columns = 4;
              header = true;
              style = "row";
            };
          }
          {
            Arrs = {
              columns = 4;
              header = true;
              style = "row";
            };
          }
          {
            Misc = {
              columns = 4;
              header = true;
              style = "row";
            };
          }
        ];
      };
      services = [
        {
          Glances =
            let
              port = toString config.services.glances.port;
              graphs = [
                # Row 1
                {
                  name = "Info";
                  metric = "info";
                }
                {
                  name = "CPU";
                  metric = "cpu";
                }
                {
                  name = "CPU Temp";
                  metric = "sensor:Package id 0";
                }
                {
                  name = "Processes";
                  metric = "process";
                }
                # Row 2
                {
                  name = "Network";
                  metric = "network:enp2s0";
                }
                {
                  name = "Memory";
                  metric = "memory";
                }
                {
                  name = "Cyberia I/O";
                  metric = "disk:sda";
                }
                {
                  name = "Cyberia Space";
                  metric = "fs:/mnt/Cyberia";
                }
              ];
            in
            map (
              { name, metric }:
              {
                "${name}" = {
                  widget = {
                    inherit metric;
                    type = "glances";
                    chart = true;
                    refreshInterval = 5000;
                    url = "http://localhost:${port}";
                    version = 5;
                  };
                };
              }
            ) graphs;
        }
        {
          Arrs = map configToLink arrsConfig;
        }
        {
          Misc =
            (map configToLink [
              jellyfinConfig
              sabnzbdConfig
            ])
            ++ [
              {
                "Nix Files" = rec {
                  href = "https://${tailscaleHost}/nix-files/";
                  icon = "nixos";
                  siteMonitor = href;
                };
              }
              {
                "Resilio Sync" = rec {
                  href = "https://${tailscaleHost}:${toString resilioHttpsPort}";
                  icon = "resiliosync";
                  siteMonitor = href;
                };
              }
              {
                "Owncast" = rec {
                  href = "https://${tailscaleHost}:${toString owncastHttpsPort}/";
                  icon = "owncast";
                  siteMonitor = href;
                };
              }
              {
                "Owncast Admin" = {
                  href = "https://${tailscaleHost}:${toString owncastHttpsPort}/admin";
                  icon = "owncast";
                  siteMonitor = "https://${tailscaleHost}:${toString owncastHttpsPort}/";
                };
              }
            ];
        }
      ];
    };

    owncast = {
      enable = true;
      listen = "127.0.0.1";
      # Opens RTMP port (1935) only when listen == "127.0.0.1".
      openFirewall = true;
      port = 8088;
    };

    # # Jellyfin
    jellyfin = {
      enable = true;
      openFirewall = true;
      group = "users";
    };
    seerr = {
      enable = false;
      port = 5055;
      openFirewall = true;
    };

    resilio = {
      enable = true;
      enableWebUI = true;
      httpListenAddr = "127.0.0.1";
      httpListenPort = 8383;
    };

    syncthing = {
      enable = true;
      guiAddress = "127.0.0.1:8384";
      guiPasswordFile = config.sops.secrets.syncthing-password.path;
      openDefaultPorts = true;
      settings = {
        gui = {
          user = "pope";
        };
        folders = {
          "Sync" = {
            path = "/mnt/Cyberia/Sync";
          };
        };
      };
    };

    harmonia = {
      cache = {
        enable = true;
        signKeyPaths = [ config.sops.secrets.cache-priv-key.path ];
        settings = {
          bind = "127.0.0.1:5000";
        };
      };
      gc = {
        enable = true;
        automatic = true;
        dates = "weekly";
        deleteOlderThan = "30d";
        keepRecent = "30d";
      };
    };
  };

  nix.settings.trusted-users = [ "nix-cache-upload" ];

  users = {
    groups.nix-cache-upload = { };
    users.nix-cache-upload = {
      isSystemUser = true;
      group = "nix-cache-upload";
      shell = pkgs.bash;
      openssh.authorizedKeys.keys = [
        # Public key matching sops.secrets.nix-cache-upload-key in secrets/default.yaml.
        ''restrict,command="${lib.getExe' config.nix.package "nix-daemon"} --stdio" ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIMePz3ESgwR93QdA2su1RL5g+fPmKCX0+6Gnw3GCOUPN nix-cache-upload''
      ];
    };
  };

  sops.secrets.syncthing-password = {
    owner = config.services.syncthing.user;
  };
  sops.secrets.cache-priv-key = { };

  systemd.services = {
    homepage-dashboard.environment.HOSTNAME = "127.0.0.1";
    jellyfin.unitConfig.RequiresMountsFor = [ "/mnt/Cyberia" ];
    resilio.unitConfig.RequiresMountsFor = [ "/mnt/Cyberia" ];
    syncthing.unitConfig.RequiresMountsFor = [ "/mnt/Cyberia" ];
    tailscaled.environment.TS_PERMIT_CERT_UID = config.services.caddy.user;
  };
}
