{pkgs, ...}: {
  system.modules = {
    core.server.enable = true;

    services.tailscale.enable = true;

    shell = {
      bash.enable = true;
      zsh.enable = true;
    };
  };

  primaryUser.shell = pkgs.zsh;
}
