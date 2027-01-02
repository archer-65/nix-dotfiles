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
  systemd.network.networks."10-oci" = {
    matchConfig.Name = "en* eth*";
    linkConfig.RequiredFamilyForOnline = "ipv4";
    networkConfig.DHCP = "ipv4";
  };

  nix.settings = {
    max-jobs = 1;
    cores = 2;
  };

  zramSwap = {
    enable = true;
    memoryPercent = 25;
  };

  # Use the SSH key as it is. `sshKeyPaths` converts it to an age key.
  sops.age = {
    sshKeyFile = "/etc/ssh/ssh_host_ed25519_key";
    sshKeyPaths = lib.mkForce [];
  };
}
