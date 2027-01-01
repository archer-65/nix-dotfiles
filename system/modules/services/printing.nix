{
  config,
  lib,
  pkgs,
  ...
}:
with lib; let
  cfg = config.system.modules.services.printing;

  # Neither upstream nor nixpkgs sandbox cupsd (nixpkgs only sets `PrivateTmp`),
  # so check here first if printing breaks after an update. It still runs as root
  # and can reach D-Bus: this limits the damage of a bug, it is not a full
  # isolation.
  sandbox = {
    NoNewPrivileges = true;
    ProtectSystem = "strict";
    ProtectHome = true;
    ProtectClock = true;
    ProtectControlGroups = true;
    ProtectHostname = true;
    ProtectKernelLogs = true;
    ProtectKernelModules = true;
    ProtectKernelTunables = true;
    ProtectProc = "invisible";
    LockPersonality = true;
    RestrictNamespaces = true;
    RestrictRealtime = true;
    RestrictSUIDSGID = true;
    # Netlink is used to enumerate network interfaces and USB devices.
    RestrictAddressFamilies = ["AF_UNIX" "AF_INET" "AF_INET6" "AF_NETLINK"];
    SystemCallArchitectures = "native";
    SystemCallFilter = ["@system-service"];
    SystemCallErrorNumber = "EPERM";
  };
in {
  options.system.modules.services.printing = {
    enable = mkEnableOption "cups";
  };

  config = mkIf cfg.enable {
    # Enable CUPS
    services.printing = {
      enable = true;
      # The HP Laser 107w speaks SPL: its PPD needs `rastertospl` from here.
      drivers = [pkgs.samsung-unified-linux-driver];
      # Only creates queues for discovered printers, and mine was added by hand.
      browsed.enable = false;
    };

    # The queue has a `dnssd://` URI: each job looks the printer up through Avahi
    # and resolves its `.local` name. The answers are multicast, which conntrack
    # does not match to the query, so the port has to be open.
    services.avahi = {
      enable = true;
      nssmdns4 = true;
      openFirewall = true;
    };

    # cupsd (root) and the filters/backends it starts as cups:lp.
    # Create the writable directories up front, since `ProtectSystem=strict`
    # needs them to exist. Modes with ":" only apply on creation.
    systemd.tmpfiles.rules = [
      "d /var/lib/cups :0755 :root :root -"
      "d /var/cache/cups :0770 :root :lp -"
      "d /var/spool/cups :0710 :root :lp -"
    ];

    systemd.services.cups.serviceConfig =
      sandbox
      // {
        ReadWritePaths = ["/var/lib/cups" "/var/cache/cups" "/var/spool/cups" "/run/cups"];
        CapabilityBoundingSet = [
          # Files shared with cups:lp (spool, PPDs, certificates).
          "CAP_CHOWN"
          "CAP_DAC_OVERRIDE"
          "CAP_FOWNER"
          # Start filters and backends as cups:lp, and stop them.
          "CAP_KILL"
          "CAP_SETGID"
          "CAP_SETUID"
          # [::1]:631 is bound by cupsd itself, not by cups.socket.
          "CAP_NET_BIND_SERVICE"
        ];
        # USB printers are driven through libusb, so no `PrivateDevices`.
        # Serial and parallel printers would need their own entry.
        DevicePolicy = "closed";
        DeviceAllow = ["char-usb_device rw"];
        # No `MemoryDenyWriteExecute`: proprietary filters run in here.
      };
  };
}
