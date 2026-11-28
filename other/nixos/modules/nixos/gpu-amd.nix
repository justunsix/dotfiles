{ pkgs, ... }:
{

  # Graphics Configuration
  # https://wiki.nixos.org/wiki/AMD_GPU

  # Enable AMD ROCM support for nixpkgs that have it like pkgs.btop
  environment.systemPackages = with pkgs; [
    btop-rocm

    # System management
    ## GPU control centre
    lact
  ];

  hardware.graphics = {
    enable = true;
    enable32Bit = true;
  };

  # Enabling ROCm & HIP For Packages
  nixpkgs.config.rocmSupport = true;

}
