{
  config,
  lib,
  pkgs,
  outputs,
  ...
}:
with lib;
let
  cfg = config.mario.modules.wayland;
  cfgTheme = config.mario.modules.themes;
  ipc = "${config.programs.noctalia.package}/bin/noctalia msg";

  # Base16 schemes are just hex strings without a leading `#`.
  palette = config.stylix.base16Scheme;
  hex = role: "#${palette.${role}}";

  # Noctalia gets a palette generated from whatever Stylix is using, so the
  # shell keeps matching the rest of the desktop instead of using its own theme.
  hasTheme = cfgTheme.active != null;
  themeMode =
    if cfgTheme.darkTheme
    then "dark"
    else "light";

  noctaliaPalette = {
    version = 2;
    base = palette.scheme;
    ${themeMode} = {
      primary = hex "base0D";
      on_primary = hex "base00";
      secondary = hex "base0C";
      on_secondary = hex "base00";
      tertiary = hex "base0E";
      on_tertiary = hex "base00";
      error = hex "base08";
      on_error = hex "base00";
      surface = hex "base00";
      on_surface = hex "base05";
      on_surface_variant = hex "base04";
      surface_container = hex "base01";
      outline_variant = hex "base02";
      hover = hex "base02";
      on_hover = hex "base06";
      terminal = {
        background = hex "base00";
        foreground = hex "base05";
        cursor = hex "base05";
        cursor_text = hex "base00";
        selection_bg = hex "base02";
        selection_fg = hex "base05";
        normal = {
          black = hex "base00";
          red = hex "base08";
          green = hex "base0B";
          yellow = hex "base0A";
          blue = hex "base0D";
          magenta = hex "base0E";
          cyan = hex "base0C";
          white = hex "base05";
        };
        bright = {
          black = hex "base03";
          red = hex "base08";
          green = hex "base0B";
          yellow = hex "base0A";
          blue = hex "base0D";
          magenta = hex "base0E";
          cyan = hex "base0C";
          white = hex "base07";
        };
      };
    };
  };
in {
  config = mkIf (cfg.enable && cfg.shell == "noctalia") {
    mario.modules.wayland.commands = {
      launcher = "${ipc} panel-toggle launcher";
      powerMenu = "${ipc} panel-toggle session";
      clipboard = "${ipc} panel-toggle clipboard";
      emoji = "${ipc} panel-toggle launcher /emo";

      windowSwitcher = "${ipc} window-switcher hold";
      windowSwitcherReverse = "${ipc} window-switcher hold reverse";

      screenshotFullCopy = "${ipc} screenshot-fullscreen --no-annotate --copy-to-clipboard --no-save-to-file";
      screenshotFullSave = "${ipc} screenshot-fullscreen --no-annotate --save-to-file --no-copy-to-clipboard";
      screenshotAreaCopy = "${ipc} screenshot-region --no-annotate --copy-to-clipboard --no-save-to-file";
      screenshotAreaSave = "${ipc} screenshot-region --no-annotate --save-to-file --no-copy-to-clipboard";
      screenshotAreaText = "${ipc} screenshot-region --no-annotate --no-save-to-file --no-copy-to-clipboard --pipe-to-command --pipe-command ${cfg.ocr}/bin/ocr-copy";

      volumeUp = "${ipc} volume-up";
      volumeDown = "${ipc} volume-down";
      volumeMute = "${ipc} volume-mute";
      brightnessUp = "${ipc} brightness-up";
      brightnessDown = "${ipc} brightness-down";

      barToggle = "${ipc} bar-toggle";
      configReload = "${ipc} config-reload";
    };

    programs.noctalia = {
      enable = true;
      systemd.enable = true;

      customPalettes = optionalAttrs hasTheme {Stylix = noctaliaPalette;};

      # Everything the shell owns. It replaces waybar, dunst, swaylock and
      # swayidle, and takes over the launcher/clipboard/screenshot bindings.
      settings = {
        accessibility = {
          ui_scale = 1.0;
          font_scale = 1.0;
          high_contrast = false;
        };

        shell = {
          font_family = cfgTheme.font.regular.family;
          time_format = "{:%H:%M}";
          date_format = "%A, %x";
          settings_show_advanced = true;
          # Noctalia runs as a systemd user service; spawn apps through it too,
          # otherwise they would die whenever the shell restarts.
          launch_apps_as_systemd_services = true;

          # Native in-shell polkit agent; only runs when selected here.
          polkit_agent = true;

          # Keep copied text pasteable after the source app closes, and paste
          # automatically after picking an entry like the old clipboard flow.
          clipboard_keep_from_closed_apps = true;
          clipboard_auto_paste = "auto";

          screenshot = {
            # Ctrl + left-drag moves the region, Ctrl + right-drag resizes it.
            region_modifier = "ctrl";
          };
        };

        # Master key for encrypted storage lives in the Secret Service
        # keyring; no key file is read or written.
        storage = {
          key_source = "secret-service";
        };

        theme =
          {
            mode = themeMode;
            shell_mode = "follow";
            builtin = "Noctalia";
            pure_black_dark = false;
          }
          // optionalAttrs hasTheme {
            source = "custom";
            custom_palette = "Stylix";
          }
          // optionalAttrs (!hasTheme) {
            source = "builtin";
          };

        wallpaper = {
          enabled = true;
          fill_mode = "crop";
          transition = ["fade"];
          transition_duration = 1000;
          default.path = outputs.wallpapers.digital-flowers.src;
        };

        # Mirrors the old waybar layout: menu/idle/workspaces on the left,
        # clock in the center, system info and quick toggles on the right.
        bar = {
          order = ["main"];
          main = {
            position = "top";
            thickness = 34;
            background_opacity = 1.0;
            compositor_blur = false;
            radius = 0;
            margin_ends = 0;
            margin_edge = 0;
            padding = 12;
            widget_spacing = 6;
            font_family = cfgTheme.font.bar.family;
            capsule = true;
            capsule_fill = "surface_container";
            capsule_radius = 8;
            capsule_padding = 6;

            start = ["launcher" "caffeine" "workspaces"];
            center = ["clock"];
            end = [
              "tray"
              "cpu"
              "memory"
              "temperature"
              "volume"
              "brightness"
              "notifications"
              "control-center"
              "session"
            ];
          };
        };

        widget = {
          launcher = {
            # Same NixOS snowflake that sat in the old waybar `custom/menu`,
            # tinted with the capsule foreground to keep the colour scheme.
            custom_image = "${pkgs.nixos-icons}/share/icons/hicolor/scalable/apps/nix-snowflake.svg";
            custom_image_colorize = true;
            capsule_fill = hex "base0C";
            capsule_foreground = hex "base00";
          };

          workspaces = {
            style = "regular";
            show_labels = true;
            label_source = "id";
            hide_when_empty = false;
          };

          clock = {
            format = "{:%H:%M}";
            tooltip_format = "{:%A, %B %d, %Y}";
            capsule_fill = hex "base0D";
            capsule_foreground = hex "base00";
          };

          cpu = {
            type = "sysmon";
            stat = "cpu_usage";
            visualization = "none";
            capsule_fill = hex "base0C";
            capsule_foreground = hex "base00";
          };

          memory = {
            type = "sysmon";
            stat = "ram_used";
            visualization = "none";
            capsule_fill = hex "base0B";
            capsule_foreground = hex "base00";
          };

          temperature = {
            type = "sysmon";
            stat = "cpu_temp";
            visualization = "none";
            capsule_fill = hex "base09";
            capsule_foreground = hex "base00";
          };

          volume = {
            capsule_fill = hex "base0E";
            capsule_foreground = hex "base00";
          };

          brightness = {
            capsule_fill = hex "base0C";
            capsule_foreground = hex "base00";
          };
        };

        # The old dunst arrangement: top center, follow the keyboard, narrow
        # stack, a few at a time.
        notification = {
          enable_daemon = true;
          position = "top_center";
          width = 380;
          offset_x = 10;
          offset_y = 10;
          max_visible = 3;
          show_progress_bar = true;
          group_by_app = true;
          follow_focused_output = true;
          keep_dismissed_in_history = true;
        };

        osd = {
          position = "top_right";
          follow_focused_output = true;
        };

        # swaylock-effects equivalent: blurred desktop, clock/password, fade.
        lockscreen = {
          enabled = true;
          lock_before_suspend = true;
          blurred_desktop = true;
          transition = ["fade"];
          transition_duration = 1000;
          blur_intensity = 0.5;
          tint_intensity = 0.3;
          tint_color = "surface";
        };

        # The swayidle timeouts, now handled by Noctalia itself.
        idle = {
          pre_action_fade_seconds = 2.0;
          behavior = {
            lock = {
              enabled = true;
              timeout = 300;
              action = "lock";
            };
            screen-off = {
              enabled = true;
              timeout = 360;
              action = "screen_off";
            };
          };
        };
      };
    };

    # Still handy for scripts: libnotify, git hooks, etc.
    home.packages = [pkgs.libnotify];
  };
}
