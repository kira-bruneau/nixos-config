{
  inputs,
  pkgs,
  ...
}:

{
  imports = [
    inputs.disko.nixosModules.default
    ../services/ssh.nix
    ../services/syncthing.nix
    ../services/tailscale.nix
    ../services/wireguard.nix
    ./impermanence.nix
  ];

  environment.systemPackages = with pkgs; [
    disko
    pciutils
    smartmontools
  ];
}
