{ inputs, self }:
{ system, modules }:
let
  # Intel Macs use the 26.05 inputs (see flake.nix)
  release = if system == "x86_64-darwin" then "-2605" else "";
  nix-darwin = inputs."nix-darwin${release}";
  home-manager = inputs."home-manager${release}";
  mitos = inputs."mitos${release}";
in
nix-darwin.lib.darwinSystem {
  inherit system;
  specialArgs = { inherit inputs mitos; };
  modules = [
    home-manager.darwinModules.home-manager
    inputs.nix-homebrew.darwinModules.nix-homebrew
    ../modules
    {
      nixpkgs.overlays = [ self.overlays.default ];
      nix-homebrew.taps = {
        "homebrew/homebrew-core" = inputs.homebrew-core;
        "homebrew/homebrew-cask" = inputs.homebrew-cask;
        "homebrew/homebrew-bundle" = inputs.homebrew-bundle;
      };
    }
  ] ++ modules;
}
