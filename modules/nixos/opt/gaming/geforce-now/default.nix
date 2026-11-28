{ config, lib, ... }:

let
  cfg = config.nerv.opt.gaming.geforce-now;
in
{
  options.nerv.opt.gaming.geforce-now.enable =
    lib.nerv.mkBoolOpt false "Install the NVIDIA GeForce NOW cloud gaming client via Flatpak.";

  config = lib.mkIf cfg.enable {
    nerv.opt.apps.flatpak.enable = true;

    nerv.home.extraOptions.services.flatpak = {
      remotes = lib.mkOptionDefault [
        {
          name = "GeForceNOW";
          location = "https://international.download.nvidia.com/GFNLinux/flatpak/geforcenow.flatpakrepo";
        }
      ];
      packages = [
        {
          appId = "com.nvidia.geforcenow";
          origin = "GeForceNOW";
        }
      ];
    };
  };
}
