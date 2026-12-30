{
  config,
  lib,
  pkgs,
  ...
}:
with lib; let
  cfg = config.mario.modules.wayland;
in {
  config = mkIf (cfg.enable && cfg.shell == "classic") {
    mario.modules = {
      apps.dunst.enable = mkDefault true;
      graphical.polkit.enable = mkDefault true;
      wayland = {
        locker.enable = mkDefault true;
        waybar.enable = mkDefault true;
      };
    };

    mario.modules.wayland.commands = {
      launcher = "rofi -no-lazy-grab -show drun -modi run,drun,window -theme $HOME/.config/rofi/themes/launcher";
      powerMenu = "rofi-powermenu";
      clipboard = "cliphist list | rofi -dmenu -display-columns 2 -theme ~/.config/rofi/themes/clipboard | cliphist decode | wl-copy";
      emoji = "rofi -show emoji -modi emoji -theme ~/.config/rofi/themes/emoji";

      windowSwitcher = "rofi -show window -theme ~/.config/rofi/themes/launcher";
      windowSwitcherReverse = "rofi -show window -theme ~/.config/rofi/themes/launcher";

      screenshotFullCopy = "grimshot --notify copy";
      screenshotFullSave = "grimshot --notify save";
      screenshotAreaCopy = "grimshot --notify copy area";
      screenshotAreaSave = "grimshot --notify save area";
      screenshotAreaText = "grimshot save area - | ${cfg.ocr}/bin/ocr-copy";

      volumeUp = "pamixer -u && pamixer -i 5";
      volumeDown = "pamixer -u && pamixer -d 5";
      volumeMute = "pamixer -t";
      brightnessUp = "brightnessctl s +5%";
      brightnessDown = "brightnessctl s 5%-";

      # Waybar is a systemd user service; SIGUSR1 toggles its visibility.
      barToggle = "${pkgs.procps}/bin/pkill -USR1 waybar";
      configReload = "systemctl --user restart waybar";
    };

    services.cliphist = {
      enable = mkDefault true;
      clipboardPackage = pkgs.wl-clipboard-rs;
      allowImages = true;
    };

    services.wl-clip-persist = {
      enable = mkDefault true;
      clipboardType = "regular";
    };
  };
}
