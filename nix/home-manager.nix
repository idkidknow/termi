packages:
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.programs.termi;
  toml = pkgs.formats.toml { };
in
{
  options.programs.termi = {
    enable = lib.mkEnableOption "termi, a Wayland terminal";

    package = lib.mkPackageOption packages.${pkgs.stdenv.hostPlatform.system} "termi" {
      pkgsText = "inputs.termi.packages.\${pkgs.stdenv.hostPlatform.system}";
      nullable = true;
      extraDescription = "Set to null to manage only the configuration file.";
    };

    settings = lib.mkOption {
      inherit (toml) type;
      default = { };
      example = {
        font.size = 18;
        window.opacity = 0.95;
        keybindings.toggle_fullscreen = [ ];
      };
      description = ''
        TOML settings for {file}`$XDG_CONFIG_HOME/termi/config.toml`.
        An empty set leaves the file unmanaged.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    home.packages = lib.optional (cfg.package != null) cfg.package;

    xdg.desktopEntries.termi = lib.mkIf (cfg.package != null) {
      name = "termi";
      genericName = "Terminal Emulator";
      exec = lib.getExe cfg.package;
      icon = "utilities-terminal";
      categories = [
        "System"
        "TerminalEmulator"
      ];
      settings.X-TerminalArgExec = "-e";
    };

    xdg.configFile."termi/config.toml" = lib.mkIf (cfg.settings != { }) {
      source = toml.generate "termi-config.toml" cfg.settings;
    };
  };
}
