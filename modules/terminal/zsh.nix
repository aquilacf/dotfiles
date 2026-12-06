# Zsh: completion, autosuggestions, syntax highlighting, Helix keybindings, history and the dotfiles aliases
{
  config,
  lib,
  pkgs,
  zsh-helix-mode,
  ...
}:
{
  home-manager.users.${config.system.primaryUser} =
    { config, ... }:
    let
      home = config.home.homeDirectory;
      dotfiles = "${home}/Projects/Personal/dotfiles";
    in
    {
      programs.zsh = {
        enable = true;
        dotDir = "${home}/.config/zsh";

        # nix-darwin's /etc/zshrc is told not to run compinit (modules/base), so it runs once, here
        enableCompletion = true;
        completionInit = ''
          autoload -Uz compinit
          _zcompdump="${home}/.cache/zsh/zcompdump"
          mkdir -p "''${_zcompdump:h}"
          # Full (secure) rebuild at most once a day, cached load otherwise
          _stale=( "$_zcompdump"(N.mh+24) )
          if (( ''${#_stale} )) || [[ ! -f "$_zcompdump" ]]; then
            compinit -d "$_zcompdump"
          else
            compinit -C -d "$_zcompdump"
          fi
          unset _zcompdump _stale
        '';

        autosuggestion = {
          enable = true;
          strategy = [
            "history"
            "completion"
          ];
        };
        syntaxHighlighting.enable = true;

        plugins = [
          {
            name = "zsh-helix-mode";
            src = zsh-helix-mode.packages.${pkgs.stdenv.hostPlatform.system}.default;
            file = "share/zsh-helix-mode/zsh-helix-mode.plugin.zsh";
          }
        ];

        history = {
          path = "${home}/.local/state/zsh/history";
          size = 100000;
          save = 100000;
          ignoreAllDups = true;
          saveNoDups = true;
          ignoreSpace = true;
          extended = true;
          share = true;
        };

        shellAliases = {
          ":q" = "exit";
          grep = "grep --color=auto";
          git-empty-commit = "git commit --allow-empty -m 'Empty commit (intentional)' && git push";
          git-commit-undo = "git reset --soft HEAD~1";

          dotfiles = "cd ${dotfiles}";
        };

        # https://github.com/Multirious/zsh-helix-mode#compatibility
        initContent = lib.mkMerge [
          ''
            ZSH_AUTOSUGGEST_CLEAR_WIDGETS+=(
              zhm_history_prev
              zhm_history_next
              zhm_prompt_accept
              zhm_accept
              zhm_accept_or_insert_newline
            )
            ZSH_AUTOSUGGEST_ACCEPT_WIDGETS+=(
              zhm_move_right
              zhm_clear_selection_move_right
            )
            ZSH_AUTOSUGGEST_PARTIAL_ACCEPT_WIDGETS+=(
              zhm_move_next_word_start
              zhm_move_next_word_end
            )
          ''
          # After zsh-syntax-highlighting (order 1200)
          (lib.mkOrder 1300 "zhm-add-update-region-highlight-hook")
        ];

        # initContent = ''
        #   bindkey "^[[1;5C" forward-word
        #   bindkey "^[[1;5D" backward-word
        #
        #   autoload -U select-word-style
        #   select-word-style normal
        #
        #   subword-forward() {
        #     local WORDCHARS=""
        #     zle forward-word
        #   }
        #   subword-backward() {
        #     local WORDCHARS=""
        #     zle backward-word
        #   }
        #   zle -N subword-forward
        #   zle -N subword-backward
        #
        #   bindkey "^[[1;3D" subword-backward
        #   bindkey "^[[1;3C" subword-forward
        # '';
      };
    };
}
