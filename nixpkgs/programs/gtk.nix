{pkgs, ...}:

{
  gtk = {
    enable = true;
    gtk4 = {
      theme = {
        package = pkgs.gnome-themes-extra;
        name = "Adwaita";
      };
    };
  };
}
