# Edit this configuration file to define what should be installed on
# your system. Help is available in the configuration.nix(5) man page, on
# https://search.nixos.org/options and in the NixOS manual (`nixos-help`).
{
  config,
  pkgs,
  ...
}: {
  imports = [
    # Include the results of the hardware scan.
    ./hardware-configuration.nix
  ];
  boot.loader.systemd-boot.enable = true;
  boot.loader.efi.canTouchEfiVariables = true;
  boot.kernelPackages = pkgs.unstable.linuxPackages_latest;
  boot.kernelModules = ["it87"];
  boot.extraModprobeConfig = ''
    options it87 ignore_resource_conflict=1
  '';

  programs.firefox.enable = true;
  programs.steam = {
    enable = true;
    package = pkgs.steam.override {
      extraEnv.DRI_PRIME = "pci-0000_03_00_0";
    };
    protontricks.enable = true;
  };
  programs.gamemode.enable = true;

  networking.networkmanager.enable = true;
  hardware.bluetooth.enable = true;
  nix.settings.extra-trusted-users = ["@wheel" config.dotfiles.host.user];
  users.users.${config.dotfiles.host.user} = {
    isNormalUser = true;
    extraGroups = [
      "gamemode"
      "wheel"
    ]; # Enable ‘sudo’ for the user.
  };
  services.openssh.enable = true;
}
