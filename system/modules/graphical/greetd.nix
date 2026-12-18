{
  config,
  lib,
  pkgs,
  ...
}:
with lib; let
  cfg = config.system.modules.graphical.greetd;
in {
  options.system.modules.graphical.greetd = {
    enable = mkEnableOption "greetd configuration";
    greeter = mkOption {
      type = types.enum ["tuigreet" "noctalia"];
      default = "tuigreet";
      description = "Login greeter to run under greetd";
    };
    noctaliaSyncUsers = mkOption {
      type = types.listOf types.str;
      default = [config.primaryUser.name];
      description = "Users allowed to sync Noctalia appearance into the greeter without re-authenticating";
      example = ["mario"];
    };
  };

  config = mkIf cfg.enable {
    services.greetd = {
      enable = true;
      settings.default_session =
        {
          user = "greeter";
        }
        // optionalAttrs (cfg.greeter == "tuigreet") {
          command = "${pkgs.tuigreet}/bin/tuigreet --time --remember";
        };
    };

    # I've had permission issues on `/var/empty/.cache` lately with greetd. Give him a home.
    users.users.greeter = {
      home = "/var/lib/greeter";
      createHome = true;
    };

    services.displayManager.noctalia-greeter = mkIf (cfg.greeter == "noctalia") {
      enable = true;
      settings = {
        keyboard = {
          layout = "us";
          variant = "altgr-intl";
          options = "ctrl:nocaps";
        };
        cursor.size = 24;
      };
      cursorTheme = {
        package = pkgs.bibata-cursors;
        name = "Bibata-Modern-Classic";
      };
      passwordlessSyncUsers = cfg.noctaliaSyncUsers;
    };
  };
}
