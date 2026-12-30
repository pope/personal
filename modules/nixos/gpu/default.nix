{
  config,
  lib,
  pkgs,
  ...
}:

{
  imports = [
    ./amd.nix
    ./intel.nix
  ];

  config = lib.mkIf config.hardware.graphics.enable {
    # TODO(pope): Remove once Mesa 26.3.3+'s panfrost (panvk) ICD stops logging
    # "failed to connect to vdrm backend" on non-Mali x86_64 hosts. Re-test with:
    #   VK_LOADER_DRIVERS_DISABLE= vulkaninfo --summary 2>&1 | grep -i vdrm
    environment.variables = lib.mkIf pkgs.stdenv.hostPlatform.isx86_64 {
      VK_LOADER_DRIVERS_DISABLE = "*panfrost*";
    };

    hardware.graphics = {
      # Tune here instead of in the overlay so we don't rebuild everything that
      # depends on mesa.
      package = pkgs.withCpuTuning pkgs.mesa;
      package32 = lib.mkIf config.hardware.graphics.enable32Bit pkgs.pkgsi686Linux.mesa;
    };
  };
}
