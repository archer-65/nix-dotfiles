{pkgs, ...}: {
  system.modules = {
    core = {
      cachix.enable = true;
      server.enable = true;
    };

    services.tailscale.enable = true;

    shell = {
      bash.enable = true;
      zsh.enable = true;
    };
  };

  primaryUser.shell = pkgs.zsh;
}
