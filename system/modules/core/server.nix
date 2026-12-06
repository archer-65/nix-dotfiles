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

    users = {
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
