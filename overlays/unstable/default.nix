{ channels, ... }:

final: prev: {
  inherit (channels.unstable)
    emacs-lsp-booster
    picom
    kubecolor
    gamescope
    firefox
    wrapOBS
    obs-studio
    obs-studio-plugins
    freetube
    flyctl
    nixUnstable
    lutris
    prismlauncher
    chromium
    deploy-rs
    zoom-us
    nerd-fonts
    kopia-ui
    go-grip
    rtk
    ;

  tmuxPlugins = prev.tmuxPlugins // {
    inherit (channels.unstable.tmuxPlugins) vim-tmux-navigator;
  };
}
