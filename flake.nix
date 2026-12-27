{
  description = "NixOS Flake for pope";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    nixpkgs-stable.url = "github:NixOS/nixpkgs/release-26.11";

    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixos-hardware.url = "github:NixOS/nixos-hardware/master";
    nix-colors.url = "github:misterio77/nix-colors";
    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixvim = {
      url = "github:nix-community/nixvim";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    tree-sitter-soy = {
      url = "git+https://p0.pe/my-git-repos/tree-sitter-soy.git";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        treefmt-nix.follows = "treefmt-nix";
      };
    };
    antigravity-nix = {
      url = "github:jacopone/antigravity-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    jailed-antigravity = {
      url = "git+https://p0.pe/my-git-repos/jailed-antigravity.git";
      inputs = {
        antigravity-nix.follows = "antigravity-nix";
        nixpkgs.follows = "nixpkgs";
      };
    };
    ghostty = {
      url = "github:ghostty-org/ghostty";
      inputs = {
        home-manager.follows = "home-manager";
        nixpkgs.follows = "nixpkgs";
      };
    };
    peng = {
      url = "github:pope/peng";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        treefmt-nix.follows = "treefmt-nix";
      };
    };
    mac-app-util = {
      url = "github:hraban/mac-app-util";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        treefmt-nix.follows = "treefmt-nix";
      };
    };
    # Real-time audio
    musnix = {
      url = "github:musnix/musnix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nix-automatic-windows-vsts = {
      url = "github:yaanae/nix-automatic-windows-vsts";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixgl = {
      url = "github:guibou/nixGL";
      # TODO(pope): Re-sync these once the vulkan-validation-layers are fixed.
      # inputs.nixpkgs.follows = "nixpkgs";
    };
    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      home-manager,
      mac-app-util,
      nix-automatic-windows-vsts,
      nixpkgs,
      nixvim,
      self,
      sops-nix,
      treefmt-nix,
      ...
    }@inputs:
    let
      eachSystem = nixpkgs.lib.genAttrs [
        "aarch64-darwin"
        "x86_64-linux"
      ];
      treefmtEval =
        system:
        treefmt-nix.lib.evalModule nixpkgs.legacyPackages.${system} (_: {
          projectRootFile = "flake.nix";
          programs = {
            deadnix.enable = true;
            mdformat = {
              enable = true;
              # TODO(pope): Remove once mdformat-frontmatter allows flit_core >= 4 in nixpkgs/nixos-unstable.
              plugins = ps: [
                (ps.mdformat-frontmatter.overridePythonAttrs (old: {
                  postPatch = (old.postPatch or "") + ''
                    substituteInPlace pyproject.toml \
                      --replace-fail 'flit_core >=2,<4' 'flit_core >=2'
                  '';
                }))
              ];
            };
            nixfmt.enable = true;
            statix.enable = true;
          };
          settings.global.excludes = [ ];
        });
      mkNixosSystem =
        {
          name,
          system ? "x86_64-linux",
          user ? "pope",
        }:
        {
          inherit name;
          value = nixpkgs.lib.nixosSystem {
            inherit system;
            specialArgs = { inherit inputs self; };
            modules = [
              self.nixosModules.default
              (./hosts + "/${name}")
              home-manager.nixosModules.home-manager
              nix-automatic-windows-vsts.nixosModules.nix-automatic-windows-vsts
              { imports = [ sops-nix.nixosModules.sops ]; }
              {
                home-manager = {
                  backupFileExtension = "hm-backup";
                  extraSpecialArgs = { inherit inputs self; };
                  sharedModules = [
                    self.homeModules.default
                    sops-nix.homeManagerModules.sops
                  ];
                  useGlobalPkgs = true;
                  useUserPackages = true;
                  users.${user} = import (./hosts + "/${name}/home.nix");
                };
              }
            ];
          };
        };
      mkHomeManagerConfig =
        {
          name,
          system,
          extraOverlays ? [ ],
          extraModules ? [ ],
          hostnameOverride ? null,
        }:
        let
          inherit (nixpkgs.lib) last;
          inherit (nixpkgs.lib.strings) toLower splitString;
          hostname =
            if hostnameOverride != null then hostnameOverride else toLower (last (splitString "@" name));
        in
        {
          inherit name;
          value = home-manager.lib.homeManagerConfiguration {
            pkgs = import nixpkgs {
              inherit system;
              config = {
                allowUnfree = true;
                joypixels.acceptLicense = true;
              };
              overlays = extraOverlays ++ [ self.overlays.default ];
            };
            extraSpecialArgs = { inherit inputs self; };
            modules = [
              self.homeModules.default
              { imports = [ sops-nix.homeManagerModules.sops ]; }
              (./hosts + "/${hostname}/home.nix")
            ]
            ++ extraModules;
          };
        };
    in
    {
      nixosConfigurations = builtins.listToAttrs [
        (mkNixosSystem { name = "soundwave"; })
        (mkNixosSystem { name = "ravage"; })
        (mkNixosSystem { name = "rumble"; })
        (mkNixosSystem { name = "unicron"; })
        (mkNixosSystem { name = "skrapnel"; })
        (mkNixosSystem { name = "nixos-testing"; })
      ];
      homeConfigurations = builtins.listToAttrs [
        (mkHomeManagerConfig {
          name = "cyclonus";
          system = "x86_64-linux";
        })
        (mkHomeManagerConfig {
          name = "pope@Death-Star";
          system = "x86_64-linux";
        })
        (mkHomeManagerConfig {
          name = "pope@galvatron";
          system = "aarch64-darwin";
          extraModules = [ mac-app-util.homeManagerModules.default ];
        })
        (mkHomeManagerConfig {
          name = "deck";
          hostnameOverride = "steamdeck";
          system = "x86_64-linux";
        })
      ];
      nixosModules.default = _: { imports = [ ./modules/nixos ]; };
      homeModules.default = _: { imports = [ ./modules/home ]; };
      packages = eachSystem (
        system:
        let
          pkgs = import nixpkgs {
            inherit system;
            config.allowUnfree = true;
            overlays = [ self.overlays.default ];
          };
          nixvim' = nixvim.legacyPackages.${system};
          nixvimModule = {
            inherit pkgs;
            module = import ./modules/nixvim;
            extraSpecialArgs = { inherit inputs; };
          };
          nvim = nixvim'.makeNixvimWithModule nixvimModule;
          mypkgs =
            pkgs.lib.filterAttrs (_: pkg: pkgs.lib.meta.availableOn pkgs.stdenv.hostPlatform pkg) (
              import ./packages { inherit pkgs; }
            )
            // {
              inherit nvim;
            };
        in
        mypkgs
      );
      overlays.default = import ./overlays { inherit self; };
      devShells = eachSystem (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          mypkgs = self.packages.${system};
          treefmt = (treefmtEval system).config.build.wrapper;
        in
        {
          default = pkgs.mkShell {
            packages =
              with pkgs;
              with mypkgs;
              [
                backup-git-repos
                deadnix
                nixfmt
                nixos-build-to-cache
                nixos-rebuild-remote
                nix-update
                statix
                treefmt
                update-my-packages
                wake-up-soundwave
                wake-up-unicron
              ];
          };
        }
      );
      templates = {
        default = self.templates.trivial;

        trivial = {
          path = ./templates/trivial;
          description = "A trivial development environment";
        };
      };
      checks = eachSystem (
        system:
        let
          pkgs = import nixpkgs {
            inherit system;
            config.allowUnfree = true;
            overlays = [ self.overlays.default ];
          };
          inherit (pkgs) lib;
          nixvimLib = nixvim.lib.${system};
          nixvimModule = {
            inherit pkgs;
            module = import ./modules/nixvim;
            extraSpecialArgs = { inherit inputs; };
          };
        in
        {
          formatting = (treefmtEval system).config.build.check self;
          nixvim = nixvimLib.check.mkTestDerivationFromNixvimModule nixvimModule;
        }
        // lib.trivial.pipe self.homeConfigurations [
          (lib.filterAttrs (_name: drv: drv.pkgs.stdenv.hostPlatform.system == system))
          (lib.mapAttrs' (name: drv: lib.nameValuePair "homeConfigurations.${name}" drv.activationPackage))
        ]
      );
      formatter = eachSystem (system: (treefmtEval system).config.build.wrapper);
    };
}
