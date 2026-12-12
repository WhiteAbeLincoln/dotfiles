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

  services.sunshine = {
    enable = true;
    openFirewall = false;
    settings = {
      address_family = "ipv4";
      # Bypass direct KMS capture and hardware encoding while isolating Radeon resets.
      capture = "kwin";
      encoder = "software";
      origin_web_ui_allowed = "pc";
      output_name = "HDMI-A-1"; # AOC Q27G3XMN, the primary Plasma display.
      upnp = "disabled";
    };
  };

  # Allow Moonlight traffic from the home LAN, but keep the web UI local.
  networking.firewall.extraCommands = ''
    for iface in enp13s0 wlp14s0; do
      iptables -w -A nixos-fw -i "$iface" -s 192.168.1.0/24 -p tcp \
        -m multiport --dports 47984,47989,48010 -j nixos-fw-accept
      iptables -w -A nixos-fw -i "$iface" -s 192.168.1.0/24 -p udp \
        -m multiport --dports 47998:48000,48002,48010 -j nixos-fw-accept
    done
  '';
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
  # Rex's iPhone client requires the non-ETM SHA-256 MAC.
  services.openssh.settings.Macs = [
    "hmac-sha2-512-etm@openssh.com"
    "hmac-sha2-256-etm@openssh.com"
    "umac-128-etm@openssh.com"
    "hmac-sha2-256"
  ];
}
