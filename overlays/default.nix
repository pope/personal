{ self }:

# Where overrides go:
# - Overlay (`overlays/default.nix`): Global patches, build flags, and wrapper
#   fixes that should always apply everywhere (e.g., darktable, digikam,
#   gamescope), plus temporary `# TODO(pope):` workarounds. If a workaround
#   would trigger mass rebuilds when overriding the original attribute name,
#   expose it under a distinct name here (e.g., `foo-patched`) so all temporary
#   overrides stay centralized and easy to audit.
# - Modules (`modules/`): Overrides that depend on module `cfg` options (e.g.,
#   steam, digikam OpenCL), theme/font variants, or `withCpuTuning` on core
#   packages like `mesa`, `pipewire`, and `emacs`. Overriding those in the
#   overlay would force a rebuild of everything in Nixpkgs that depends on them,
#   so we only tune the final `.package` in the module.
# - Packages (`packages/`): Custom scripts/fonts, side-by-side builds
#   (`darktable-nightly`), or packages where I manage the src/hash directly
#   (`renoise-mine`).

(
  final: prev:
  let
    inherit ((import ../lib/umport.nix { inherit (prev) lib; })) umport;

    # Exclude Emacs packages from top-level pkgs since they are added to the
    # emacsPackagesFor scope below.
    packages = import ../packages {
      pkgs = final;
      inherit (prev) lib;
      includeEmacs = false;
    };

    tree-sitter-soy =
      self.inputs.tree-sitter-soy.packages.${final.stdenv.hostPlatform.system}.tree-sitter-soy;

    stable = import self.inputs.nixpkgs-stable {
      inherit (prev.stdenv.hostPlatform) system;
      config.allowUnfree = true;
    };

    emacsFiles = umport {
      path = ../packages/emacs;
    };

    # Exported so modules can tune `.package` options (like `mesa` or `pipewire`)
    # without overriding them in the overlay and rebuilding the world.
    withCpuTuning =
      pkg:
      let
        stdenv = pkg.stdenv or prev.stdenv;
      in
      if stdenv.hostPlatform.isx86_64 && stdenv.hostPlatform.isLinux then
        pkg.overrideAttrs (
          oldAttrs:
          let
            flags = " -march=x86-64-v3 -mtune=generic";
          in
          if (oldAttrs ? env) && (oldAttrs.env ? NIX_CFLAGS_COMPILE) then
            {
              env = oldAttrs.env // {
                NIX_CFLAGS_COMPILE = "${oldAttrs.env.NIX_CFLAGS_COMPILE}${flags}";
              };
            }
          else
            {
              NIX_CFLAGS_COMPILE = "${oldAttrs.NIX_CFLAGS_COMPILE or ""}${flags}";
            }
        )
      else
        pkg;

    withEmacsCpuTuning =
      pkg:
      let
        stdenv = pkg.stdenv or prev.stdenv;
      in
      if stdenv.hostPlatform.isx86_64 && stdenv.hostPlatform.isLinux then
        pkg.overrideAttrs (
          oldAttrs:
          let
            cflags = " -march=x86-64-v3 -mtune=generic -O3";
            byteCompileFlags = ''
              --eval '(setq native-comp-speed 3)' \
              --eval '(setq native-comp-driver-options '("-march=x86-64-v3" "-mtune=generic" "-O3"))'
            '';
            existingByteCompile = oldAttrs.env.BYTE_COMPILE_EXTRA_FLAGS or "";
            hasEnvCflags = (oldAttrs ? env) && (oldAttrs.env ? NIX_CFLAGS_COMPILE);
          in
          {
            env =
              (oldAttrs.env or { })
              // {
                BYTE_COMPILE_EXTRA_FLAGS =
                  if existingByteCompile != "" then
                    "${existingByteCompile} ${byteCompileFlags}"
                  else
                    byteCompileFlags;
              }
              // prev.lib.optionalAttrs hasEnvCflags {
                NIX_CFLAGS_COMPILE = "${oldAttrs.env.NIX_CFLAGS_COMPILE}${cflags}";
              };
          }
          // prev.lib.optionalAttrs (!hasEnvCflags) {
            NIX_CFLAGS_COMPILE = "${oldAttrs.NIX_CFLAGS_COMPILE or ""}${cflags}";
          }
        )
      else
        pkg;
  in
  packages
  // (self.inputs.peng.overlays.default final prev)
  // {
    inherit stable withCpuTuning withEmacsCpuTuning;

    # TODO(pope): Remove once skia-aseprite builds with clang 23 in nixpkgs/nixos-unstable.
    aseprite = final.stable.aseprite;

    # TODO(pope): Remove once gnustep-base / unar build failure (nixpkgs#607173, #607207) is fixed in nixpkgs/nixos-unstable.
    bottles = final.stable.bottles;

    # TODO(pope): Remove once wheel-0.48 / puddletag missing packaging dep is fixed in nixpkgs/nixos-unstable.
    puddletag = final.stable.puddletag;

    # TODO(pope): Remove once handbrake's ffmpeg-full patch A26 conflict is fixed in nixpkgs/nixos-unstable.
    handbrake = final.stable.handbrake;

    # TODO(pope): Remove once glances 5.0.0.1 metadata version mismatch is fixed in nixpkgs/nixos-unstable.
    glances = prev.glances.overridePythonAttrs (_old: {
      pythonMetadataCheckPhase = "true";
    });

    emacsPackagesFor =
      emacs:
      (prev.emacsPackagesFor emacs).overrideScope (
        efinal: _eprev:
        builtins.listToAttrs (
          map (f: {
            name = prev.lib.strings.removeSuffix ".nix" (baseNameOf f);
            value = efinal.callPackage f { };
          }) emacsFiles
        )
        // {
          soy-ts-mode = self.inputs.tree-sitter-soy.packages.${final.stdenv.hostPlatform.system}.emacs;
        }
      );

    darktable =
      let
        ortLib = "${final.onnxruntime}/lib/libonnxruntime${final.stdenv.hostPlatform.extensions.sharedLibrary}";
        darktableBase = (withCpuTuning (prev.darktable.override { withAi = true; })).overrideAttrs (
          oldAttrs:
          {
            nativeBuildInputs = (oldAttrs.nativeBuildInputs or [ ]) ++ [ final.jq ];

            postPatch = (oldAttrs.postPatch or "") + ''
              jq '(.noiseprofiles[].models) |= . + [ .[] | select(.model == "M11") | .model = "M11-D" ]' \
                data/noiseprofiles.json > data/noiseprofiles.json.tmp
              mv data/noiseprofiles.json.tmp data/noiseprofiles.json
            '';
          }
          // prev.lib.optionalAttrs (prev.stdenv.hostPlatform.isx86_64 && prev.stdenv.hostPlatform.isLinux) {
            cmakeFlags =
              (prev.lib.filter (flag: !(prev.lib.hasPrefix "-DRAWSPEED_MARCH=" flag)) (
                oldAttrs.cmakeFlags or [ ]
              ))
              ++ [ "-DRAWSPEED_MARCH=-march=x86-64-v3" ];
          }
        );
      in
      final.symlinkJoin {
        name = "darktable-${darktableBase.version}";
        paths = [ darktableBase ];
        buildInputs = [ final.makeWrapper ];
        postBuild = ''
          for bin in darktable darktable-cli; do
            if [ -e "$out/bin/$bin" ]; then
              wrapProgram "$out/bin/$bin" \
                --add-flags "--conf plugins/ai/ort_library_path=${ortLib}"
            fi
          done

          for desktopFile in "$out/share/applications"/*.desktop; do
            if [ -f "$desktopFile" ]; then
              target=$(readlink -f "$desktopFile")
              rm "$desktopFile"
              sed \
                -e "s|${darktableBase}/bin/darktable|$out/bin/darktable|g" \
                "$target" > "$desktopFile"
            fi
          done
        '';
        passthru = (darktableBase.passthru or { }) // {
          inherit (darktableBase) meta pname version;
          unwrapped = darktableBase;
        };
      };

    digikam = withCpuTuning (
      prev.digikam.overrideAttrs (oldAttrs: {
        patches = (oldAttrs.patches or [ ]) ++ [
          ./patches/digikam-loadingcache-lookup-perf.patch
        ];
      })
    );

    jpeg-archive = withCpuTuning prev.jpeg-archive;

    mozjpeg = withCpuTuning prev.mozjpeg;

    tree-sitter-grammars = prev.tree-sitter-grammars.overrideScope (
      _gfinal: _gprev: {
        inherit tree-sitter-soy;
      }
    );
    tree-sitter = prev.tree-sitter.overrideAttrs (oldAttrs: {
      passthru = (oldAttrs.passthru or { }) // {
        inherit (final.tree-sitter-grammars) allGrammars withPlugins;
      };
    });
  }
  // prev.lib.optionalAttrs prev.stdenv.hostPlatform.isLinux {
    gamescope = withCpuTuning prev.gamescope;

    # TODO(pope): Remove once xone >= 0.6.1 lands in nixpkgs/nixos-unstable (fixes Linux 7.4 snd_card_free_on_error removal).
    linuxPackages_latest = prev.linuxPackages_latest.extend (
      _lfinal: lprev: {
        xone = lprev.xone.overrideAttrs (_oldAttrs: rec {
          version = "0.6.1";
          src = final.fetchFromGitHub {
            owner = "dlundqvist";
            repo = "xone";
            tag = "v${version}";
            hash = "sha256-fSxR+lW9yH1CElmBn95wKSxJcXIxQgpsTzxrglc09rU=";
          };
        });
      }
    );

    ghostty =
      (self.inputs.ghostty.packages.${prev.stdenv.hostPlatform.system}.default.override {
        enableX11 = false;
      }).overrideAttrs
        (
          oldAttrs:
          prev.lib.optionalAttrs prev.stdenv.hostPlatform.isx86_64 {
            zigBuildFlags =
              (prev.lib.filter (flag: !(prev.lib.hasPrefix "-Dcpu=" flag)) (oldAttrs.zigBuildFlags or [ ]))
              ++ [
                "-Dcpu=x86_64_v3"
              ];
          }
        );
  }
)
