# Terminal: Alacritty (system-wide, so it shows up in /Applications/Nix Apps) launching into a
# zellij session (zellij.nix), and Zsh (zsh.nix)
{ config, pkgs, ... }:
{
  imports = [
    ./zellij.nix
    ./zsh.nix
  ];

  environment.systemPackages = [ pkgs.alacritty ];
  environment.variables.EDITOR = "ms";

  home-manager.users.${config.system.primaryUser} = {
    home.file.".terminfo".source = "${pkgs.alacritty.terminfo}/share/terminfo";
    home.packages = [
      pkgs.bash-language-server
      pkgs.shellcheck
    ];

    programs.tealdeer = {
      enable = true;
      settings.updates.auto_update = true;
    };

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
  };
}
