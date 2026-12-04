# Voxtype speech-to-text, a Homebrew cask from its own tap. The daemon is started by hand
# (`voxtype daemon`); recording is driven with `voxtype record toggle`, so the built-in
# hotkey stays off.
{ config, pkgs, inputs, ... }:
{
  nix-homebrew.taps."peteonrails/homebrew-voxtype" = inputs.homebrew-voxtype;
  homebrew.casks = [ "peteonrails/voxtype/voxtype" ];

  home-manager.users.${config.system.primaryUser}.xdg.configFile."voxtype/config.toml".source =
    (pkgs.formats.toml { }).generate "voxtype-config.toml"
      {
        engine = "whisper";
        hotkey.enabled = false;
        whisper = {
          model = "large-v3-turbo"; # ~4% WER, Metal-accelerated, multilingual
          language = [ "en" "pt" ];
        };
        output.notification = {
          on_recording_start = true;
          on_recording_stop = true;
          on_transcription = true;
        };
      };
}
