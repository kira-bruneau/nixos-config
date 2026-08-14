{
  config,
  lib,
  pkgs,
  ...
}:

{
  gtk = {
    enable = true;

    theme = {
      package = pkgs.arc-theme;
      name = "Arc";
    };

    iconTheme = {
      package = pkgs.adwaita-icon-theme;
      name = "Adwaita";
    };

    cursorTheme = lib.mkIf (config.home.pointerCursor.enable) {
      inherit (config.home.pointerCursor) package name size;
    };

    font = {
      name = "sans-serif";
      size = 10;
    };

    gtk4.theme = null; # This is default in stateVersion >= 26.05
  };
}
