{
  config,
  lib,
  pkgs,
  ...
}: {
  options.mario.modules.dev.github-actions.enable =
    lib.mkEnableOption "GitHub Actions workflow linting and security checks";

  config = lib.mkIf config.mario.modules.dev.github-actions.enable {
    home.packages = with pkgs; [
      actionlint
      zizmor
    ];
  };
}
