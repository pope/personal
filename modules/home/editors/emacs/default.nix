{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.my.home.editors.emacs;

  merman = pkgs.typstPackages.merman;
  typstWithMerman = pkgs.typst.withPackages (_: [ merman ]);

  # Browser-free Mermaid-to-SVG helper backed by Typst + typstPackages.merman,
  # used by markdown-ts-appear's diagram renderer.
  mermanSvg = pkgs.writeShellApplication {
    name = "merman-svg";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.jq
      typstWithMerman
    ];
    text = ''
      input="$(realpath -e -- "''${1:?usage: merman-svg <input.mmd> [theme] [output.svg]}")"
      theme="''${2:-default}"
      output="''${3:-}"
      root="''${input%/*}"
      file="/''${input##*/}"

      tmp="$(mktemp)"
      typst_pid=""
      cleanup() {
        if [ -n "$typst_pid" ]; then
          kill "$typst_pid" 2>/dev/null || true
        fi
        rm -f "$tmp"
      }
      trap cleanup EXIT
      trap 'exit 143' TERM
      trap 'exit 130' INT

      typst eval \
        --ignore-system-fonts \
        --ignore-embedded-fonts \
        --root "$root" \
        --input "file=$file" \
        --input "theme=$theme" \
        '
          import "@preview/merman:${merman.version}": mermaid-result
          mermaid-result(
            read(sys.inputs.file),
            theme-name: sys.inputs.theme,
            site-config: (htmlLabels: false),
            background: "transparent",
            pipeline: "resvg-safe",
          )
        ' >"$tmp" &
      typst_pid=$!
      wait "$typst_pid"
      typst_pid=""

      svg="$(
        jq -r '
          if .ok then .svg
          else ((.message // .code_name // "merman render failed") + "\n") | halt_error(1)
          end
        ' "$tmp"
      )"

      if [ -n "$output" ]; then
        printf '%s\n' "$svg" >"$output"
      else
        printf '%s\n' "$svg"
      fi
    '';
  };
in
{
  options.my.home.editors.emacs = {
    enable = lib.mkEnableOption "Emacs text editor home options";
    package = lib.mkPackageOption pkgs "emacs-pgtk" { example = "pkgs.emacs-nox"; };
    useSymlink = lib.mkEnableOption "Use symlinks for the init.el and early-init.el files";
    extraConfig = lib.mkOption {
      type = lib.types.lines;
      default = "";
      example = ''
        (setq standard-indent 2)
      '';
      description = ''
        Configuration to include in the Emacs default init file. See
        <https://www.gnu.org/software/emacs/manual/html_node/elisp/Init-File.html>
        for more.

        Note, the `inhibit-startup-message` Emacs option
        cannot be set here since Emacs disallows setting it from the default
        initialization file.
      '';
    };
    extraInit = lib.mkOption {
      type = lib.types.lines;
      default = "";
      example = ''
        (setq standard-indent 2)
      '';
      description = ''
        Extra code to add to the end of init.el
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = (cfg.useSymlink && cfg.extraInit == "") || (!cfg.useSymlink);
        message = "Cannot enable the use of a symlink with extraInit info";
      }
    ];
    home = {
      activation.createEmacsDirectories =
        lib.hm.dag.entryAfter [ "writeBoundary" ] # sh
          ''
            run mkdir -m 700 -p $VERBOSE_ARG \
                ${config.home.homeDirectory}/.emacs.d/auto-saves \
                ${config.home.homeDirectory}/.emacs.d/backups \
                ${config.home.homeDirectory}/.emacs.d/lockfiles
          '';

      file.".emacs.d/early-init.el".source =
        if cfg.useSymlink then
          config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/Code/personal/modules/home/editors/emacs/early-init.el"
        else
          ./early-init.el;

      file.".emacs.d/init.el" = {
        source = lib.mkIf (cfg.useSymlink || cfg.extraInit == "") (
          if cfg.useSymlink then
            (config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/Code/personal/modules/home/editors/emacs/init.el")
          else
            ./init.el
        );

        text = lib.optionalString (cfg.extraInit != "") ''
          ${builtins.readFile ./init.el}
          ${cfg.extraInit}
        '';
      };

      packages = with pkgs; [
        mermanSvg
        sops
      ];
    };
    programs.emacs = {
      inherit (cfg) extraConfig;

      enable = true;
      # Tune here instead of in the overlay so packages like notmuch/aerc don't
      # rebuild against a custom emacs.
      package = pkgs.withEmacsCpuTuning cfg.package;
      extraPackages =
        epkgs:
        (with epkgs; [
          agent-shell
          base16-theme
          cape
          catppuccin-theme
          clipetty
          consult
          corfu
          dart-mode
          diff-hl
          direnv
          doom-modeline
          doom-themes
          eat
          embark
          embark-consult
          evil
          expand-region
          goto-chg
          indent-bars
          kanagawa-themes
          ligature
          magit
          marginalia
          markdown-ts-appear
          minions
          multiple-cursors
          nerd-icons
          nerd-icons-completion
          nerd-icons-corfu
          nerd-icons-dired
          nerd-icons-ibuffer
          nix-mode
          nix-ts-mode
          notmuch
          nyan-mode
          odin-ts-mode
          soy-ts-mode
          olivetti
          orderless
          org-modern
          pink-bliss-uwu-theme
          protobuf-mode
          protobuf-ts-mode
          sakura-theme
          sops
          treesit-grammars.with-all-grammars
          ultra-scroll
          uwu-theme
          vertico
          vterm
          web-mode
          xclip
          zig-mode
          zig-ts-mode
        ]);
    };
  };
}
