{
  description = "Áquila's macOS configuration: nix-darwin and Home Manager";

  inputs = {
    nixpkgs.url = "https://flakehub.com/f/NixOS/nixpkgs/0.1";

    nix-darwin = {
      url = "github:LnL7/nix-darwin";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    mitos = {
      url = "github:mitos-editor/mitos";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Intel Macs stay on the 26.05 release: nixpkgs unstable dropped x86_64-darwin
    nixpkgs-2605.url = "https://flakehub.com/f/NixOS/nixpkgs/0.2605";

    nix-darwin-2605 = {
      url = "github:LnL7/nix-darwin/nix-darwin-26.05";
      inputs.nixpkgs.follows = "nixpkgs-2605";
    };

    home-manager-2605 = {
      url = "github:nix-community/home-manager/release-26.05";
      inputs.nixpkgs.follows = "nixpkgs-2605";
    };

    # Same editor; its flake only exposes the systems of the nixpkgs it is built with
    mitos-2605 = {
      url = "github:mitos-editor/mitos";
      inputs.nixpkgs.follows = "nixpkgs-2605";
    };

    nix-homebrew.url = "github:zhaofengli/nix-homebrew";
    homebrew-core = {
      url = "github:homebrew/homebrew-core";
      flake = false;
    };
    homebrew-cask = {
      url = "github:homebrew/homebrew-cask";
      flake = false;
    };
    homebrew-bundle = {
      url = "github:homebrew/homebrew-bundle";
      flake = false;
    };

    # Work modules, imported à la carte by hosts/default only
    work-nix = {
      url = "git+file:///Users/aquila.Freitas/Projects/Work/cko-apm/nix-config";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        nix-darwin.follows = "nix-darwin";
        home-manager.follows = "home-manager";
        nix-homebrew.follows = "nix-homebrew";
        homebrew-core.follows = "homebrew-core";
        homebrew-cask.follows = "homebrew-cask";
        homebrew-bundle.follows = "homebrew-bundle";
      };
    };
  };

  outputs =
    { self, nixpkgs, ... }@inputs:
    let
      mkHost = import ./lib/mkHost.nix { inherit inputs self; };
    in
    {
      darwinConfigurations = {
        # sudo darwin-rebuild switch --flake ~/Projects/Personal/dotfiles#default
        default = mkHost {
          system = "aarch64-darwin";
          modules = [ ./hosts/default ];
        };
        intel = mkHost {
          system = "x86_64-darwin";
          modules = [ ./hosts/intel ];
        };
      };

      # Packages missing from nixpkgs
      overlays.default = final: prev: {
        commit-lsp = final.callPackage ./pkgs/commit-lsp { };
        forgelink-cli = final.callPackage ./pkgs/forgelink-cli { };
        compose-language-service = final.callPackage ./pkgs/compose-language-service { };
        sql-language-server = final.callPackage ./pkgs/sql-language-server { };
      };
    };
}
