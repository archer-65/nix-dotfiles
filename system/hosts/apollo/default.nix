{
  lib,
  inputs,
  ...
}: {
  imports = [
    ./hardware-configuration.nix
    ./options.nix
    inputs.disko.nixosModules.disko
  ];

  inherit (import ./disko.nix {disks = ["/dev/sda"];}) disko;

  # Configure the OCI primary NIC through networkd.
  networking.networkmanager.enable = false;
  systemd.network.wait-online = {
    enable = true;
    anyInterface = true;
    timeout = 30;
  };
  systemd.network.networks."10-oci" = {
    matchConfig.Name = "en* eth*";
    linkConfig.RequiredFamilyForOnline = "ipv4";
    networkConfig.DHCP = "ipv4";
  };

  nix.settings = {
    max-jobs = 1;
    cores = 2;
    keep-outputs = false;
    keep-derivations = false;
  };

  services.journald.settings.Journal = {
    SystemMaxUse = "256M";
    RuntimeMaxUse = "64M";
    MaxRetentionSec = "7day";
  };

  zramSwap = {
    enable = true;
    memoryPercent = 25;
  };

  sops.age = {
    sshKeyFile = "/etc/ssh/ssh_host_ed25519_key";
    sshKeyPaths = lib.mkForce [];
  };
}
