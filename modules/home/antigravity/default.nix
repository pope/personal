{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.my.home.antigravity;
  inherit (pkgs.stdenv.hostPlatform) system;

  # Auto-discover skill/plugin subdirectories placed in ./skills/ and ./plugins/,
  # excluding Python bytecode caches from local script runs.
  discoverDirs =
    dir:
    if builtins.pathExists dir then
      lib.mapAttrs (
        name: _:
        lib.cleanSourceWith {
          src = dir + "/${name}";
          filter =
            path: type:
            let
              base = baseNameOf path;
            in
            !(type == "directory" && base == "__pycache__")
            && !(lib.hasSuffix ".pyc" base)
            && !(lib.hasSuffix ".pyo" base);
        }
      ) (lib.filterAttrs (_: type: type == "directory") (builtins.readDir dir))
    else
      { };

  skills = discoverDirs ./skills;
  plugins = discoverDirs ./plugins;

  agyPkgs = inputs.antigravity-nix.packages.${system};

  codePaths = [
    {
      path = "~/Code";
      readwrite = false;
    }
    "~/Code/personal"
    {
      path = "~/Code/peng";
      optional = true;
    }
    {
      path = "~/Code/termui";
      optional = true;
    }
  ];

  extraPackages = with pkgs; [
    deadnix
    fd
    nixfmt
    python3
    statix
  ];

  mkJailed =
    {
      name,
      package,
    }:
    inputs.jailed-antigravity.lib.${system}.makeJailedAntigravity {
      inherit
        codePaths
        extraPackages
        name
        package
        pkgs
        ;
      inherit (cfg.jail) allowNixDaemon;
      enableGitWorktrees = true;
    };

  cliPkg = mkJailed {
    name = "agy";
    package = agyPkgs.google-antigravity-cli;
  };

  appPkg = mkJailed {
    name = "antigravity";
    package = agyPkgs.google-antigravity-no-fhs;
  };
in
{
  options.my.home.antigravity = {
    enable = lib.mkEnableOption "Google Antigravity (CLI and desktop app) with jailed sandbox";

    jail.allowNixDaemon = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = ''
        Expose `/nix/var/nix/daemon-socket`, `/etc/nix`, `NIX_REMOTE=daemon`,
        and `pkgs.nix` inside the jail so `nix flake check` / `nix build` work.
        Note: if your user is a Nix `trusted-user`, this allows escaping the
        sandbox via Nix build hooks and should be treated as an accident
        guardrail rather than a hard security boundary.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = pkgs.stdenv.hostPlatform.isLinux;
        message = "my.home.antigravity is only supported on Linux.";
      }
    ];

    home = {
      packages = [
        cliPkg
        appPkg
      ];

      file =
        (lib.mapAttrs' (
          name: src: lib.nameValuePair ".gemini/config/skills/${name}" { source = src; }
        ) skills)
        // (lib.mapAttrs' (
          name: src: lib.nameValuePair ".gemini/config/plugins/${name}" { source = src; }
        ) plugins);
    };
  };
}
