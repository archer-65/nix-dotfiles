{
  config,
  lib,
  ...
}: let
  cfg = config.system.modules.services.tailscale;
in {
  options.system.modules.services.tailscale = {
    enable = lib.mkEnableOption "Tailscale";

    # Used instead of an auth key, because it doesn't expire. Needs a tag.
    # https://tailscale.com/kb/1215/oauth-clients
    oauth = {
      sopsFile = lib.mkOption {
        type = lib.types.nullOr lib.types.path;
        default = null;
        description = "Encrypted file with the OAuth client secret. If null, join by hand with `tailscale up`.";
      };

      key = lib.mkOption {
        type = lib.types.str;
        default = "tailscale_oauth_secret";
        description = "Name of the secret in the encrypted file.";
      };

      tags = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [];
        example = ["tag:server"];
        description = "Tags for this device, the same ones set on the OAuth client.";
      };
    };
  };

  config = lib.mkIf cfg.enable (lib.mkMerge [
    {
      services.tailscale.enable = true;
    }
    (lib.mkIf (cfg.oauth.sopsFile != null) {
      assertions = [
        {
          assertion = cfg.oauth.tags != [];
          message = "Tailscale needs at least one tag to join with an OAuth client.";
        }
      ];

      sops.secrets.tailscale-oauth-secret = {
        inherit (cfg.oauth) sopsFile key;
        mode = "0400";
        restartUnits = ["tailscaled-autoconnect.service"];
      };

      services.tailscale = {
        authKeyFile = config.sops.secrets.tailscale-oauth-secret.path;
        # Ephemeral is the default here, and removes the device when offline.
        authKeyParameters = {
          ephemeral = false;
          preauthorized = true;
        };
        extraUpFlags = ["--advertise-tags=${lib.concatStringsSep "," cfg.oauth.tags}"];
      };

      systemd.services.tailscaled-autoconnect = lib.mkIf config.sops.useSystemdActivation {
        after = ["sops-install-secrets.service"];
        requires = ["sops-install-secrets.service"];
      };
    })
  ]);
}
