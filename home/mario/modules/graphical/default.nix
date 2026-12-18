{
  pkgs,
  config,
  lib,
  ...
}:
with lib; let
  cfgWayland = config.mario.modules.wayland;
  cfgPolkit = config.mario.modules.graphical.polkit;

  fonts = with pkgs; [
    # Micro$oft
    corefonts
    # Noto
    noto-fonts
    noto-fonts-color-emoji
    noto-fonts-cjk-sans
    # Icons
    font-awesome
    material-design-icons
    # Fira
    fira
    # IBM Plex Mono - Waybar
    ibm-plex
  ];

  social = with pkgs; [telegram-desktop];

  media = with pkgs; [
    pavucontrol
    brightnessctl
    ffmpeg-full
    playerctl
    exiftool
    imagemagick
  ];

  monitoring = with pkgs; [
    btop
    s-tui
  ];

  files = let
    thunarPlugins = with pkgs; [
      thunar-volman
      thunar-archive-plugin
      thunar-media-tags-plugin
    ];
  in
    with pkgs; [
      (thunar.override {inherit thunarPlugins;})
      xfconf
      engrampa
    ];

  desktop = with pkgs; [
    transmission_4-gtk
  ];
in {
  options.mario.modules.graphical.polkit = {
    enable = mkEnableOption "polkit-gnome authentication agent";
  };

  config = mkIf cfgWayland.enable {
    home.packages =
      desktop
      ++ files
      ++ fonts
      ++ monitoring
      ++ media
      ++ social;

    fonts.fontconfig.enable = true;

    systemd.user.services.polkit = mkIf cfgPolkit.enable {
      Unit = {
        Description = "polkit-gnome";
        Documentation = ["man:polkit(8)"];
        PartOf = ["graphical-session.target"];
      };
      Service = {
        Type = "simple";
        ExecStart = "${pkgs.polkit_gnome}/libexec/polkit-gnome-authentication-agent-1";
        RestartSec = 3;
        Restart = "always";
      };
      Install = {WantedBy = ["graphical-session.target"];};
    };
  };
}
