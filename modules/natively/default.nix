# Natively AI meeting assistant (Apple Silicon only). Not in nixpkgs and its Homebrew tap is
# not published, so it is built in packages/natively.
{ pkgs, ... }:
{
  environment.systemPackages = [ pkgs.natively ];
}
