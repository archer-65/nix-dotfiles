{
  config,
  lib,
  pkgs,
  modulesPath,
  ...
}:

{
  imports = [ (modulesPath + "/profiles/qemu-guest.nix") ];

  boot.initrd.availableKernelModules = [
    "xhci_pci"
    "virtio_pci"
    "virtio_scsi"
    "usbhid"
  ];

  # OCI settings, a subset of `virtualisation/oci-common.nix` in nixpkgs. That
  # module also sets GRUB and an ext4 root, which conflict with disko.
  # The last console is the main one: the OCI serial console on ARM.
  boot.kernelParams = [
    "console=tty1"
    "console=ttyAMA0,115200"
  ];

  # NTP server of OCI, reachable from every instance.
  networking.timeServers = [ "169.254.169.254" ];

  boot.loader = {
    systemd-boot = {
      enable = true;
      consoleMode = "max";
    };
    efi.canTouchEfiVariables = true;
  };

  services.btrfs.autoScrub = {
    enable = true;
    interval = "monthly";
  };

  swapDevices = [ ];
}
