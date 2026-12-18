{
  config,
  lib,
  pkgs,
  ...
}:
with lib; let
  cfg = config.mario.modules.wayland;
in {
  options.mario.modules.wayland = {
    enable = mkEnableOption "wayland configuration management for user";
    wm = mkOption {
      description = "An option to choose the window manager [wayland] configuration to enable";
      default = [];
      type = with types; listOf (enum ["sway" "hyprland" ""]);
      example = ["sway"];
    };

    shell = mkOption {
      description = "Shell stack providing the bar, launcher, notifications, lock/idle, clipboard and screenshot chrome";
      type = types.enum ["classic" "noctalia"];
      default = "classic";
      example = "noctalia";
    };

    commands = mkOption {
      description = "Shell commands used by compositor keybindings, provided by the active shell profile";
      type = types.attrsOf types.str;
    };
  };

  config = mkIf cfg.enable {
    home.packages = with pkgs; [
      wl-clipboard-rs
      wtype
      grim
      slurp
      sway-contrib.grimshot
      swaybg
    ];

    home.sessionVariables = {
      GDK_BACKEND = "wayland,x11";
      SDL_VIDEODRIVER = "wayland";
      QT_QPA_PLATFORM = "wayland;xcb";
      QT_WAYLAND_DISABLE_WINDOWDECORATION = "1";
      _JAVA_AWT_WM_NONREPARENTING = "1";
      NIXOS_OZONE_WL = "1";
    };
  };
}
