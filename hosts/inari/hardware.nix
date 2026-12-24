{lib, ...}: {
  boot = {
    loader.grub = {
      enable = true;
      efiSupport = false;
      efiInstallAsRemovable = false;
      # TEMPORARY: /dev/nvme1n1 died on 2026-11-15 and grub-install fails on
      # it, which aborts every switch. disko derives the device list from the
      # BIOS boot partitions of both disks; force it to the surviving one.
      # Remove this once the disk is replaced and both arrays are resynced.
      devices = lib.mkForce ["/dev/nvme0n1"];
    };

    initrd = {
      availableKernelModules = [
        "nvme"
        "ahci"
        "sd_mod"
        "xhci_pci"
        "usbhid"
        "usb_storage"
        "r8169"
      ];
      network = {
        enable = true;
        ssh = {
          enable = true;
          port = 2222;
          authorizedKeys = [(builtins.readFile ../../modules/ssh-keys/homelab.pub)];
          hostKeys = ["/etc/secrets/initrd/ssh_host_ed25519_key"];
        };
      };
    };

    kernelModules = ["kvm-amd"];
    kernelParams = ["ip=dhcp"];

    swraid = {
      enable = true;
      mdadmConf = "MAILADDR root";
    };
  };

  nixpkgs.hostPlatform = "x86_64-linux";
}
