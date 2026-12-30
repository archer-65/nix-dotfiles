{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:
with lib; let
  cfg = config.system.modules.hardware.monitoring;

  # Same file, but in the (writable) checkout instead of the store.
  lactConfig =
    "${config.primaryUser.home}/.dotfiles"
    + removePrefix (toString inputs.self) (toString cfg.lact.configFile);
in {
  options.system.modules.hardware.monitoring = {
    enable = mkEnableOption "monitoring packages";

    lact = {
      enable = mkEnableOption "LACT, GPU control daemon and GUI";

      configFile = mkOption {
        type = types.path;
        example = literalExpression "./lact.yaml";
        description = ''
          LACT configuration, a file in this repository. The copy in the
          checkout is symlinked to /etc/lact/config.yaml, hence changes made in
          the GUI are written straight to it.
        '';
      };
    };
  };

  config = mkIf cfg.enable (mkMerge [
    {environment.systemPackages = with pkgs; [lm_sensors smartmontools];}

    (mkIf cfg.lact.enable {
      # `services.lact.settings` is unsuitable: read-only for the GUI, and it
      # quotes the integer keys of the fan curve, which lactd rejects.
      services.lact.enable = true;

      # lactd does not see edits made outside the GUI, and its next save would
      # overwrite them: run `systemctl restart lactd` after changing the file.
      #
      # NOTE: lactd runs as root and executes the profile hooks in this file, so
      # whoever can write to it is effectively root.
      environment.etc."lact/config.yaml".source = lactConfig;

      # Without the file lactd would create a default one, owned by root, in the
      # checkout. Skip the start instead: the fan stays under firmware control.
      systemd.services.lactd.unitConfig = {
        ConditionPathExists = lactConfig;
        RequiresMountsFor = [lactConfig];
      };
    })
  ]);
}
