{
  config,
  lib,
  ...
}: let
  cfg = config.system.modules.core.server;
in {
  options.system.modules.core.server = {
    enable = lib.mkEnableOption "headless server defaults";
  };

  config = lib.mkIf cfg.enable {
    boot.loader.systemd-boot.configurationLimit = lib.mkDefault 5;

    system.modules.credentials.ssh.enable = lib.mkDefault true;
    services.openssh.authorizedKeysInHomedir = lib.mkDefault false;

    # Users have no password.
    security.sudo.wheelNeedsPassword = false;

    # Use networkd alone, and wait until one interface is up.
    networking.networkmanager.enable = false;
    systemd.network.wait-online = {
      enable = true;
      anyInterface = true;
      timeout = 30;
    };

    # Only useful for development shells.
    nix.settings = {
      keep-outputs = false;
      keep-derivations = false;
    };

    services.journald.settings.Journal = {
      SystemMaxUse = lib.mkDefault "256M";
      RuntimeMaxUse = lib.mkDefault "64M";
      MaxRetentionSec = lib.mkDefault "7day";
    };

    # Same time zone in logs everywhere.
    time.timeZone = "UTC";

    # Nothing here needs a desktop, or the manual at hand.
    fonts.fontconfig.enable = lib.mkDefault false;
    documentation.enable = lib.mkDefault false;

    # Name resolution for local networks, can be spoofed by other hosts.
    services.resolved.settings.Resolve.LLMNR = false;

    systemd = {
      # Nobody can log in to the emergency shell: root is locked. Keep booting
      # instead, so that SSH may still come up.
      enableEmergencyMode = false;

      sleep.settings.Sleep = {
        AllowSuspend = false;
        AllowHibernation = false;
      };

      # Reboot if the system hangs. No effect without a watchdog device.
      settings.Manager = {
        RuntimeWatchdogSec = lib.mkDefault "15s";
        RebootWatchdogSec = lib.mkDefault "30s";
      };
    };

    users = {
      # No password is needed anywhere: SSH keys to log in, no password for sudo.
      # Changes made by hand (`passwd`, `useradd`) are reverted at each switch.
      mutableUsers = false;

      users = {
        root = {
          initialPassword = lib.mkForce null;
          hashedPassword = lib.mkDefault "!";
        };
        ${config.primaryUser.name} = {
          initialPassword = lib.mkForce null;
          hashedPassword = lib.mkDefault "!";
        };
      };
    };
    assertions = [
      {
        assertion = config.services.openssh.enable && config.users.users.${config.primaryUser.name}.openssh.authorizedKeys.keys != [];
        message = "The server profile requires OpenSSH and an administrative SSH public key.";
      }
    ];
  };
}
