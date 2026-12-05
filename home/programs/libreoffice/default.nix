{
  programs.libreoffice = {
    enable = true;
    settings = {
      "/org.openoffice.Office.Common/Misc" = {
        FirstRun = false;
        ShowTipOfTheDay = false;
        SymbolStyle = "colibre_svg";
      };
      "/org.openoffice.Office.UI/ColorScheme" = {
        CurrentColorScheme = "COLOR_SCHEME_LIBREOFFICE_LIGHT";
      };
      "/org.openoffice.Office.UI.ToolbarMode/Applications/org.openoffice.Office.UI.ToolbarMode:Application['Calc']".Active =
        "notebookbar.ui";
      "/org.openoffice.Office.UI.ToolbarMode/Applications/org.openoffice.Office.UI.ToolbarMode:Application['Draw']".Active =
        "notebookbar.ui";
      "/org.openoffice.Office.UI.ToolbarMode/Applications/org.openoffice.Office.UI.ToolbarMode:Application['Impress']".Active =
        "notebookbar.ui";
      "/org.openoffice.Office.UI.ToolbarMode/Applications/org.openoffice.Office.UI.ToolbarMode:Application['Writer']".Active =
        "notebookbar.ui";
    };
  };
}
