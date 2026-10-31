# Claude Code through a local LiteLLM proxy. Each launcher is a zsh function, so nothing is
# evaluated at shell startup and extra arguments are forwarded.
{ config, lib, pkgs, ... }:
let
  cfg = config.litellm;
  claude = lib.getExe pkgs.claude-code;

  mkLauncher =
    name:
    {
      env ? { },
      args ? [ ],
    }:
    let
      vars = lib.concatStringsSep " " (lib.mapAttrsToList (k: v: "${k}=${v}") env);
      flags = lib.concatStringsSep " " args;
    in
    ''
      ${name}() {
        env ${vars} ${claude} --dangerously-skip-permissions ${flags} "$@"
      }
    '';

  common = {
    CLAUDE_CONFIG_DIR = cfg.configDir;
    ANTHROPIC_BASE_URL = cfg.baseUrl;
    # The virtual key is read when the launcher runs. Without it Claude Code asks to /login
    ANTHROPIC_AUTH_TOKEN = ''"$(<${cfg.keyFile})"'';
    ANTHROPIC_CUSTOM_HEADERS = ''"x-litellm-api-key: Bearer $(<${cfg.keyFile})"'';
    ANTHROPIC_DEFAULT_FABLE_MODEL = "gpt-6-astra";
    ANTHROPIC_DEFAULT_OPUS_MODEL = "gpt-6.1-sol";
    ANTHROPIC_DEFAULT_HAIKU_MODEL = "gpt-6-luna";
  };

  launchers = {
    # Slots: fable=Astra, opus=Sol, sonnet=Terra, haiku=Luna.
    # Context = smallest enforced prompt limit (Luna 872k). Picker labels: --settings picker-*.json.
    work-claude-litellm-gpt = {
      env = common // {
        CLAUDE_CODE_MAX_CONTEXT_TOKENS = "850000";
        ANTHROPIC_DEFAULT_SONNET_MODEL = "gpt-5.6-terra";
      };
      args = [
        "--model"
        "opus"
        "--settings"
        "${cfg.configDir}/picker-gpt.json"
      ];
    };
    # Mixed. Slots: fable=Astra, opus=Sol, sonnet=Grok, haiku=Luna.
    # Context = smallest enforced prompt limit (Grok 372k).
    work-claude-litellm-mixed = {
      env = common // {
        CLAUDE_CODE_MAX_CONTEXT_TOKENS = "360000";
        ANTHROPIC_DEFAULT_SONNET_MODEL = "grok-4.7";
      };
      args = [
        "--model"
        "opus"
        "--settings"
        "${cfg.configDir}/picker-mixed.json"
      ];
    };
  };
in
{
  options.litellm = {
    enable = lib.mkEnableOption "the work-claude-litellm-* launchers";
    baseUrl = lib.mkOption {
      type = lib.types.str;
      default = "http://localhost:4000";
    };
    keyFile = lib.mkOption {
      type = lib.types.str;
      default = "$HOME/Projects/Local/llm-router/secrets/claude-code.key";
      description = "LiteLLM virtual key, read when a launcher runs";
    };
    configDir = lib.mkOption {
      type = lib.types.str;
      default = "${config.xdg.configHome}/claude-litellm";
      description = "CLAUDE_CONFIG_DIR for these launchers, holding the picker-*.json settings";
    };
  };

  config = lib.mkIf cfg.enable {
    programs.zsh.initContent = lib.concatStrings (lib.mapAttrsToList mkLauncher launchers);
  };
}
