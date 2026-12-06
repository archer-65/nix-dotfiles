{
  config,
  lib,
  ...
}: let
  cfg = config.system.modules.services.tailscale;
  hasAuthKey = cfg.auth.sopsFile != null;
in {
  options.system.modules.services.tailscale = {
    enable = lib.mkEnableOption "Tailscale";

    auth = {
      sopsFile = lib.mkOption {
        type = lib.types.nullOr lib.types.path;
        default = null;
        description = "Encrypted host-specific file containing the enrollment key. Null leaves enrollment manual.";
      };

      key = lib.mkOption {
        type = lib.types.str;
        default = "tailscale_auth_key";
        description = "Key to read from the encrypted file.";
      };
    };
  };

  config = lib.mkIf cfg.enable (lib.mkMerge [
    {
      services.tailscale.enable = true;
    }
    (lib.mkIf hasAuthKey {
      sops.secrets.tailscale-auth-key = {
        sopsFile = cfg.auth.sopsFile;
        key = cfg.auth.key;
        mode = "0400";
        restartUnits = ["tailscaled-autoconnect.service"];
      };

      services.tailscale.authKeyFile = config.sops.secrets.tailscale-auth-key.path;

      systemd.services.tailscaled-autoconnect = lib.mkIf config.sops.useSystemdActivation {
        after = ["sops-install-secrets.service"];
        requires = ["sops-install-secrets.service"];
      };
    })
  ]);
}
