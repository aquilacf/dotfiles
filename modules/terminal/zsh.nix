# Zsh: completion, autosuggestions, syntax highlighting, keybindings, history and the dotfiles aliases
{
  config,
  pkgs,
  ...
}:
{
  home-manager.users.${config.system.primaryUser} =
    { config, ... }:
    let
      home = config.home.homeDirectory;
      dotfiles = "${home}/Projects/Personal/dotfiles";
      brewBlock = pkgs.writeShellScriptBin "brew" ''
        echo "brew is disabled: use nix run nixpkgs#<pkg> (or nix shell) instead" >&2
        exit 1
      '';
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

        envExtra = ''
          ulimit -n 10240
        '';

        initContent = ''
          typeset -U path
          path=(${brewBlock}/bin $path)

          bindkey -e

          autoload -U up-line-or-beginning-search down-line-or-beginning-search edit-command-line
          zle -N up-line-or-beginning-search
          zle -N down-line-or-beginning-search
          zle -N edit-command-line

          bindkey "^[[A" up-line-or-beginning-search
          bindkey "^[[B" down-line-or-beginning-search
          bindkey "^[OA" up-line-or-beginning-search
          bindkey "^[OB" down-line-or-beginning-search
          bindkey "^[[H" beginning-of-line
          bindkey "^[[F" end-of-line
          bindkey "^[[3~" delete-char
          bindkey "^[f" forward-word
          bindkey "^[b" backward-word
          bindkey "^H" backward-kill-word
          bindkey "^[^?" backward-kill-word
          bindkey "^X^E" edit-command-line

          bindkey "^[[1;5C" forward-word
          bindkey "^[[1;5D" backward-word

          autoload -U select-word-style
          select-word-style normal

          subword-forward() {
            local WORDCHARS=""
            zle forward-word
          }
          subword-backward() {
            local WORDCHARS=""
            zle backward-word
          }
          zle -N subword-forward
          zle -N subword-backward

          bindkey "^[[1;3D" subword-backward
          bindkey "^[[1;3C" subword-forward
        '';
      };
    };
}
