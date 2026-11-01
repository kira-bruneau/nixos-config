{ pkgsUnstable, pkgsKiraNur, ... }:

{
  imports = [ ../carapace ];

  programs.nushell = {
    enable = true;
    package = pkgsKiraNur.nushell-colemak;
    loadSessionVariables = true; # This is default in stateVersion >= 26.11

    plugins = with pkgsUnstable.nushellPlugins; [
      desktop_notifications
      skim
    ];

    settings = {
      show_banner = false;
    };
  };
}
