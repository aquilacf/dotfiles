# oh-my-pi. ~/.omp/agent/config.yml links to the working copy of ./config.yml (not the store),
# so omp can still write its settings and the changes show up in git
{ config, pkgs, ... }:
{
  home-manager.users.${config.system.primaryUser} =
    { config, ... }:
    {
      home.packages = [ pkgs.omp ];

      home.file.".omp/agent/config.yml" = {
        source = config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/Projects/Personal/dotfiles/modules/omp/config.yml";
        force = true; # replaces the file omp created; its content is ./config.yml
      };

      home.file.".omp/agent/agents/designer.md".source = ./agents/designer.md;
      home.file.".omp/agent/agents/tutor.md".source = ./agents/tutor.md;
      home.file.".omp/agent/skills/dataviz" = {
        source = ./skills/dataviz;
        recursive = true;
      };
    };
}
