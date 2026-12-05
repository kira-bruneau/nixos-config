{ pkgs, ... }:

{
  imports = [
    ../programs/anytype
    ../programs/libreoffice
  ];

  home.packages = with pkgs; [
    gnucash
    xournalpp
  ];
}
