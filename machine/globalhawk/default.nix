{...}: {
  imports = [
    ../../aspect/plasma-desktop.nix
    ../../aspect/llm-agents-cache.nix
    ../../aspect/rex
  ];

  nixos = {
    imports = [./nixos.nix];
    # Headless Rex server; clients connect from the Macs.
    services.rex.primaryUser.enable = true;
    # This value determines the NixOS release from which the default
    # settings for stateful data, like file locations and database versions
    # on your system were taken. It's perfectly fine and recommended to leave
    # this value at the release version of the first install of this system.
    # Before changing this value read the documentation for this option
    # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html).
    system.stateVersion = "23.11"; # Did you read the comment?
  };

  homeManager = {
    # The server's system-wide install provides the `rex` command, terminfo
    # and ssh fallback; the Home Manager client is for the macOS app.
    programs.rex.enable = false;
    home.stateVersion = "23.11";
  };
}
