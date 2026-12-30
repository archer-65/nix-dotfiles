{
  config,
  lib,
  pkgs,
  ...
}:
with lib; let
  cfg = config.mario.modules.media.videos;
in {
  options.mario.modules.media.videos = {
    enable = mkEnableOption "an option to watch videos";
  };

  config = mkIf cfg.enable {
    programs.mpv = {
      enable = true;
      config = {
        profile = "gpu-hq";
        hwdec = "auto";
        gpu-context = "auto";
        osc = false; # replaced by ModernZ
      };
      scripts = [pkgs.mpvScripts.modernz];
    };

    # Native host for the ff2mpv Firefox extension, which is installed by hand
    programs.firefox.nativeMessagingHosts =
      mkIf config.mario.modules.browsers.firefox.enable [pkgs.ff2mpv];
  };
}
