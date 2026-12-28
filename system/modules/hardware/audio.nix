{
  config,
  lib,
  ...
}:
with lib;
let
  cfg = config.system.modules.hardware.audio;
in
{
  options.system.modules.hardware.audio.enable = mkEnableOption "Enable audio capabilities";

  config = mkIf cfg.enable {
    # To solve the error showed in journalctl (pipewire-pulse[1413]: execvp error 'pactl': No such file or directory)
    # Use: systemd.user.services.pipewire-pulse.path = [ pkgs.pulseaudio ];
    # systemctl --user restart pipewire.service (Taken from https://www.reddit.com/r/pop_os/comments/v3g2w9/is_there_a_cli_command_to_restart_pipewire/)
    services.pipewire = {
      # In order to use it you need to set hardware.pulseaudio.enable = false
      enable = true;
      alsa.enable = true;
      alsa.support32Bit = true;
      # jack.enable = true; # `services.pipewire.jack.enable` is deprecated, because it introduces global impurity via `LD_LIBRARY_PATH`. Use the `pw-jack` wrapper from `pipewire.jack` where necessary instead.
      pulse.enable = true;
      # lowLatency.enable = true;
    };
  };
}
