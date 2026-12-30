{
  config,
  lib,
  pkgs,
  outputs,
  ...
}:
with lib; let
  cfg = config.mario.modules.wayland;
  cfgTheme = config.mario.modules.themes;

  # The shell stack owns the launcher, clipboard, session menu, screenshots,
  # lock/idle and media keys; its shared commands adapt to the selected one.
  noctalia = cfg.shell == "noctalia";
  inherit (cfg.commands)
    launcher
    powerMenu
    clipboard
    emoji
    windowSwitcher
    windowSwitcherReverse
    screenshotFullCopy
    screenshotFullSave
    screenshotAreaCopy
    screenshotAreaSave
    screenshotAreaText
    volumeUp
    volumeDown
    volumeMute
    brightnessUp
    brightnessDown;
in {
  config = mkIf (cfg.enable && (elem "sway" cfg.wm)) {
    stylix.targets.sway.enable = true;

    wayland.windowManager.sway = {
      enable = true;
      xwayland = true;
      systemd.enable = true;

      config = {
        bars = [];

        input."type:keyboard" = {
          xkb_layout = "us";
          xkb_variant = "altgr-intl";
          xkb_options = "ctrl:nocaps";
        };

        input."1390:268:ELECOM_TrackBall_Mouse_HUGE_TrackBall" = {
          scroll_method = "on_button_down";
          scroll_button = "BTN_TASK";
        };

        # TODO: Improve output management
        output."Unknown U34G2G4R3 0x0000241D" = {
          mode = "3440x1440@144.001Hz";
        };

        output."AU Optronics 0xED8F Unknown" = {
          mode = "1920x1080@120.213Hz";
          pos = "2126 1376";
        };

        output."Ancor Communications Inc VG248 LBLMQS291339" = {
          mode = "1920x1080@60.0Hz";
          pos = "187 0";
          transform = "270";
        };

        output."Philips Consumer Electronics Company PHL 243S5L UK02111017301" = {
          mode = "1920x1080@60.0Hz";
          pos = "1267 296";
          transform = "normal";
        };

        output."*" = {bg = "${outputs.wallpapers.digital-flowers.src} fill";};

        modifier = "Mod4";
        terminal = "${pkgs.alacritty}/bin/alacritty";

        fonts = {
          names = [cfgTheme.font.regular.family];
          # Sum required: floating point value but int option defined
          size = lib.mkDefault (cfgTheme.font.regular.size + 0.0);
        };

        gaps.inner = 5;
        gaps.outer = 5;

        focus.followMouse = true;

        window = {
          titlebar = false;
          border = 2;

          commands = [
            {
              command = "floating enable";
              criteria = {app_id = "thunar";};
            }
            {
              command = "floating enable";
              criteria = {app_id = "ipv";};
            }
            {
              command = "floating enable";
              criteria = {app_id = "mpv";};
            }
            {
              command = "floating enable position center, focus";
              criteria = {app_id = "GtkFileChooserDialog";};
            }
            {
              command = "floating enable position center, focus";
              criteria = {app_id = "pop-up";};
            }
            {
              command = "floating enable position center, focus";
              criteria = {app_id = "Organizer";};
            }
            {
              command = "floating enable position center, focus";
              criteria = {app_id = "task_dialog";};
            }
            {
              command = "floating enable position center, focus";
              criteria = {title = "^Polychromatic$";};
            }
            {
              command = "floating enable";
              criteria = {app_id = "pavucontrol";};
            }
            {
              command = "floating enable, sticky enable";
              criteria = {
                app_id = "firefox";
                title = "^Picture-in-Picture$";
              };
            }
            {
              command = "floating enable, sticky enable, border none, nofocus";
              criteria = {title = " — Sharing Indicator$";};
            }
            {
              command = "shortcuts_inhibitor disable";
              criteria = {app_id = "^chrome-.*";};
            }
          ]
          ++ optionals noctalia [
            {
              command = "floating enable";
              criteria = {app_id = "dev.noctalia.Noctalia";};
            }
          ];
        };

        floating = {
          modifier = "Mod4";
          border = 2;
        };

        startup = [
          {
            command = "autotiling";
            always = true;
          }
          {
            command = "polychromatic-tray-applet";
          }
        ]
        ++ optionals (!noctalia) [
          {
            command = "exec wl-paste --type text --watch cliphist store";
          }
          {
            command = "exec wl-paste --type image --watch cliphist store";
          }
        ];

        keybindings = let
          mod = config.wayland.windowManager.sway.config.modifier;
          term = config.wayland.windowManager.sway.config.terminal;
          browser = "firefox";
          editor = "emacsclient -c";
          fm = "thunar";
        in {
          # Base
          "${mod}+ctrl+r" = "reload";
          "${mod}+Shift+r" = "restart";

          # Windows
          "${mod}+w" = "kill";

          # Focus
          "${mod}+h" = "focus left";
          "${mod}+j" = "focus down";
          "${mod}+k" = "focus up";
          "${mod}+l" = "focus right";

          # Cycle between tiling/floating
          "${mod}+Shift+t" = "focus mode_toggle";
          "${mod}+t" = "floating toggle";

          # Parent-child
          "${mod}+bracketleft" = "focus parent";
          "${mod}+bracketright" = "child";

          # Moving windows
          "${mod}+Shift+h" = "move left";
          "${mod}+Shift+j" = "move down";
          "${mod}+Shift+k" = "move up";
          "${mod}+Shift+l" = "move right";

          # Resize windows
          "${mod}+ctrl+h" = "resize shrink width 5 px or 5 ppt";
          "${mod}+ctrl+j" = "resize grow height 5 px or 5 ppt";
          "${mod}+ctrl+k" = "resize shrink height 5 px or 5 ppt";
          "${mod}+ctrl+l" = "resize grow width 5 px or 5 ppt";

          # Change layout
          "${mod}+o" = "split toggle";
          "${mod}+Tab" = "layout toggle all";
          "F11" = "fullscreen toggle";

          # Gaps
          "${mod}+ctrl+equal" = "gaps inner all plus 5";
          "${mod}+ctrl+minus" = "gaps inner all minus 5";

          # Workspaces
          "${mod}+1" = "workspace 1";
          "${mod}+2" = "workspace 2";
          "${mod}+3" = "workspace 3";
          "${mod}+4" = "workspace 4";
          "${mod}+5" = "workspace 5";
          "${mod}+6" = "workspace 6";
          "${mod}+7" = "workspace 7";
          "${mod}+8" = "workspace 8";
          "${mod}+9" = "workspace 9";

          # Switch to next/previous ws
          "${mod}+Right" = "workspace next";
          "${mod}+Left" = "workspace prev";

          # Move to ws and switch to ws
          "${mod}+Shift+1" = "move container to workspace 1  ; workspace 1";
          "${mod}+Shift+2" = "move container to workspace 2  ; workspace 2";
          "${mod}+Shift+3" = "move container to workspace 3  ; workspace 3";
          "${mod}+Shift+4" = "move container to workspace 4  ; workspace 4";
          "${mod}+Shift+5" = "move container to workspace 5  ; workspace 5";
          "${mod}+Shift+6" = "move container to workspace 6  ; workspace 6";
          "${mod}+Shift+7" = "move container to workspace 7  ; workspace 7";
          "${mod}+Shift+8" = "move container to workspace 8  ; workspace 8";
          "${mod}+Shift+9" = "move container to workspace 9  ; workspace 9";

          # Move to next/previous and switch
          "${mod}+Shift+Right" = "move container to workspace next ; workspace next";
          "${mod}+Shift+Left" = " move container to workspace prev ; workspace prev";

          # Scratchpad
          "${mod}+minus" = "move scratchpad";
          "${mod}+equal" = "scratchpad show";

          # XF86
          "XF86AudioRaiseVolume" = "exec ${volumeUp}";
          "XF86AudioLowerVolume" = "exec ${volumeDown}";
          "XF86AudioMute" = "exec ${volumeMute}";
          "XF86MonBrightnessUp" = "exec ${brightnessUp}";
          "XF86MonBrightnessDown" = "exec ${brightnessDown}";

          # Launchers
          "${mod}+d" = "exec ${launcher}";
          "${mod}+Shift+q" = "exec ${powerMenu}";
          "${mod}+slash" = "exec ${emoji}";
          "${mod}+p" = "exec rofi-rbw";

          # Window switcher
          "Alt+Tab" = "exec ${windowSwitcher}";
          "Alt+Shift+Tab" = "exec ${windowSwitcherReverse}";

          # Clipboard
          "${mod}+comma" = "exec ${clipboard}";

          # Screenshots
          "Print" = "exec ${screenshotFullCopy}";
          "Shift+Print" = "exec ${screenshotFullSave}";
          "${mod}+Print" = "exec ${screenshotAreaCopy}";
          "${mod}+Shift+Print" = "exec ${screenshotAreaSave}";
          "${mod}+Ctrl+Print" = "exec ${screenshotAreaText}";

          # Apps
          "${mod}+Return" = "exec ${term}";
          "${mod}+b" = "exec ${browser}";
          "${mod}+e" = "exec ${editor}";
          "${mod}+f" = "exec ${fm}";
        };
      };
    };

    home.packages = with pkgs; [autotiling];

    xdg.portal = {
      enable = true;
      extraPortals = [pkgs.xdg-desktop-portal-wlr pkgs.xdg-desktop-portal-gtk];
      configPackages = [pkgs.xdg-desktop-portal-wlr];
      config = {
        common.default = ["*"];
        sway.default = ["gtk" "wlr"];
      };
    };
  };
}
