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

    rustledger = {
      url = "github:rustledger/rustledger";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    aspire = {
      url = "github:microsoft/aspire";
      inputs.nixpkgs.follows = "nixpkgs";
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
    homebrew-voxtype = {
      url = "github:peteonrails/homebrew-voxtype";
      flake = false;
    };
  };

  outputs =
    { self, nix-darwin, ... }@inputs:
    let
      mkHost =
        host: path:
        nix-darwin.lib.darwinSystem {
          specialArgs = {
            inherit inputs self host;
            inherit (inputs) mitos rustledger aspire;
          };
          modules = [ path ];
        };
    in
    {
      # sudo darwin-rebuild switch --flake ~/Projects/Personal/dotfiles#<host>
      darwinConfigurations.personal-macos = mkHost "personal-macos" ./hosts/personal-macos;

      # For hosts defined in other flakes
      lib = { inherit mkHost; };

      # Packages missing from nixpkgs
      overlays.default = final: prev: {
        commit-lsp = final.callPackage ./packages/commit-lsp { };
        forgelink-cli = final.callPackage ./packages/forgelink-cli { };
        compose-language-service = final.callPackage ./packages/compose-language-service { };
        natively = final.callPackage ./packages/natively { };
        anyquery = final.callPackage ./packages/anyquery { };
        devtunnel = final.callPackage ./packages/devtunnel { };
      };
    };
}
