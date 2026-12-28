{
  config,
  lib,
  ...
}:
with lib;
let
  cfg = config.valentino.modules.xorg.clipcat;
in
{
  options.valentino.modules.xorg.clipcat.enable =
    mkEnableOption "Xorg clipboard configuration using clipcat";

  config = mkIf cfg.enable {
    services.clipcat = {
      enable = true;

      daemonSettings = {
        max_history = 50;
        history_file_path = "${config.xdg.stateHome}/clipcat/clipcatd-history";
        dbus.enable = false;
        metrics.enable = false;
        desktop_notification.enable = false;
        watcher = {
          enable_clipboard = true;
          enable_primary = true;
          capture_image = true;
        };
      };
    };
  };
}
