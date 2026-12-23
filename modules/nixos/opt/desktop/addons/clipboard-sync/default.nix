{ options, config, lib, pkgs, ... }:

with lib;
with lib.nerv;
let
  cfg = config.nerv.opt.desktop.addons.clipboard-sync;

  mkSyncService = selection: extraArgs: {
    description = "Sync X11 ${selection} selection (autocutsel)";
    wantedBy = [ "graphical-session.target" ];
    partOf = [ "graphical-session.target" ];
    after = [ "graphical-session.target" ];
    serviceConfig = {
      ExecStart =
        "${pkgs.autocutsel}/bin/autocutsel -selection ${selection} ${extraArgs}";
      Restart = "on-failure";
      RestartSec = 2;
    };
  };
in {
  options.nerv.opt.desktop.addons.clipboard-sync = with types; {
    enable = mkBoolOpt false
      "Whether to keep X11 PRIMARY (mouse selection) and CLIPBOARD in sync, so selected text can be pasted with Shift+Insert or Ctrl+V.";
  };

  config = mkIf cfg.enable {
    environment.systemPackages = [ pkgs.autocutsel ];

    # Each autocutsel instance syncs one selection with the X cut buffer,
    # so a pair of them syncs both selections in both directions.
    systemd.user.services = {
      autocutsel-clipboard = mkSyncService "CLIPBOARD" "";
      # -buttonup: wait until the mouse button is released
      autocutsel-primary = mkSyncService "PRIMARY" "-buttonup";
    };
  };
}
