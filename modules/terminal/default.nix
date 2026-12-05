# Terminal: Alacritty (system-wide, so it shows up in /Applications/Nix Apps) launching into a
# zellij session, and Zsh (zsh.nix)
{ config, pkgs, ... }:
{
  imports = [ ./zsh.nix ];

  environment.systemPackages = [ pkgs.alacritty ];

  home-manager.users.${config.system.primaryUser} = {
    home.file.".terminfo".source = "${pkgs.alacritty.terminfo}/share/terminfo";
    home.packages = [
      pkgs.bash-language-server
      pkgs.shellcheck
      pkgs.kdlfmt # zellij.kdl
    ];

    programs.alacritty = {
      enable = true;
      package = null; # installed system-wide above
      settings = {
        general.live_config_reload = true;

        window = {
          title = "Terminal";
          dynamic_title = false;
          option_as_alt = "OnlyLeft";
        };

        scrolling = {
          history = 0;
          multiplier = 0;
        };

        font = {
          size = 14.5;
          offset = {
            x = 0;
            y = 2;
          };
          normal = {
            family = "CommitMono Nerd Font Mono";
            style = "Regular";
          };
          bold = {
            family = "CommitMono Nerd Font Mono";
            style = "Bold";
          };
          italic = {
            family = "CommitMono Nerd Font Mono";
            style = "Italic";
          };
          bold_italic = {
            family = "CommitMono Nerd Font Mono";
            style = "Bold Italic";
          };
        };

        cursor.style = {
          shape = "Beam";
          blinking = "Always";
        };

        selection.save_to_clipboard = false;

        terminal.shell = {
          program = "zsh";
          args = [
            "-l"
            "-c"
            "zellij attach -c main"
          ];
        };

        env = {
          EDITOR = "ms";
          CLICOLOR = "1";
        };

        keyboard.bindings = [
          {
            key = "C";
            mods = "Command";
            action = "ReceiveChar";
          }
          {
            key = "Return";
            mods = "Shift";
            chars = "\\u001B\r"; # ESC + carriage return (Home Manager turns \\u into a TOML escape)
          }
        ];
      };
    };

    programs.zellij = {
      enable = true;
      settings = {
        default_layout = "compact";
        show_startup_tips = false;
        support_kitty_keyboard_protocol = true;
        mouse_mode = true;
        session_serialization = false;
      };
      # keybinds/plugins are verbose as Nix attrs, so they stay as raw KDL
      extraConfig = builtins.readFile ./zellij.kdl;
      layouts.minimal = ''
        layout {
            pane
        }
      '';
    };
  };
}
