{
  config,
  lib,
  ...
}:

let
  cfg = config.my.nixos.printing;
in
{
  options.my.nixos.printing = {
    enable = lib.mkEnableOption "printing system options";
    ensurePro100.enable = lib.mkEnableOption "declarative IPP Everywhere queue for the Canon PRO-100 (requires the printer to be reachable during boot/switch)";
  };

  config = lib.mkIf cfg.enable {
    services = {
      # For network discovery of AirPrint / IPP Everywhere printers.
      avahi = {
        enable = true;
        nssmdns4 = true;
      };

      # Enable CUPS to print documents.
      printing = {
        enable = true;
        # Avoid binding [::1]:631 when IPv6 is disabled.
        listenAddresses = lib.mkIf (!config.networking.enableIPv6) [ "127.0.0.1:631" ];
      };
    };

    hardware.printers = lib.mkIf cfg.ensurePro100.enable {
      ensurePrinters = [
        {
          name = "Canon_PRO-100_series";
          description = "Canon PRO 100 series";
          location = "Home";
          deviceUri = "dnssd://Canon%20PRO-100%20series._ipp._tcp.local/?uuid=00000000-0000-1000-8000-60128B82C710";
          model = "everywhere";
        }
      ];
      ensureDefaultPrinter = "Canon_PRO-100_series";
    };
  };
}
