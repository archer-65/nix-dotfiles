{
  pkgs,
  config,
  lib,
  ...
}:
with lib; let
  cfg = config.mario.modules.term.alacritty;
  cfgTheme = config.mario.modules.themes;
in {
  options.mario.modules.term.alacritty = {
    enable = mkEnableOption "alacritty configuration";
  };

  config = mkIf cfg.enable {
    stylix.targets.alacritty.enable = true;
    stylix.targets.alacritty.fonts.enable = false;
    stylix.targets.alacritty.opacity.enable = false;

    programs.alacritty = {
      enable = true;

      settings = {
        # Window section settings
        window = {
          padding = {
            x = 20;
            y = 15;
          };
          decorations =
            if pkgs.stdenv.hostPlatform.isDarwin
            then "Full"
            else "None";
          opacity = 0.95;
          option_as_alt = "OnlyLeft";
        };

        # Scrolling history and multiplier
        scrolling = {
          history = 1000;
          multiplier = 3;
        };

        # Font configuration
        font = let
          inherit (cfgTheme.font.term) family;
          inherit (cfgTheme.font.term) size;
        in {
          normal = {
            inherit family;
            style = "Regular";
          };
          bold = {
            inherit family;
            style = "Bold";
          };
          italic = {
            inherit family;
            style = "Italic";
          };
          inherit size;
        };

        # tmux asks for modified keys with modifyOtherKeys, which Alacritty
        # ignores, and misreads Escape in the Kitty protocol. Send these two
        # directly, only in the alternate screen so shell prompts are unaffected.
        keyboard.bindings = [
          {
            key = "Return";
            mods = "Shift";
            mode = "Alt";
            chars = builtins.fromJSON ''"\u001b[13;2u"'';
          }
          {
            key = "Return";
            mods = "Control";
            mode = "Alt";
            chars = builtins.fromJSON ''"\u001b[13;5u"'';
          }
        ];

        selection.save_to_clipboard = true;
        general.live_config_reload = true;
      };
    };
  };
}
