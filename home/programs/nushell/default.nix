{ pkgsUnstable, pkgsKiraNur, ... }:

{
  imports = [ ../carapace ];

  programs.nushell = {
    enable = true;
    package = pkgsKiraNur.nushell-colemak;
    loadSessionVariables = true; # This is default in stateVersion >= 26.11

    plugins = with pkgsUnstable.nushellPlugins; [
      (desktop_notifications.overrideAttrs (
        finalAttrs: prevAttrs: {
          version = "0.117.0";

          src = prevAttrs.src.override {
            tag = "v0.116.0";
          };

          patches = [
            ./desktop_notifications_0_117_0.patch
          ];

          cargoHash = "sha256-XUPllaxYRdOy7CVvCmVmK7031CIYD70WZIqMiAk4WsU=";
          cargoDeps = pkgsUnstable.rustPlatform.fetchCargoVendor {
            inherit (finalAttrs) src patches;
            hash = "sha256-XUPllaxYRdOy7CVvCmVmK7031CIYD70WZIqMiAk4WsU=";
          };
        }
      ))

      skim
    ];

    settings = {
      show_banner = false;
    };
  };
}
