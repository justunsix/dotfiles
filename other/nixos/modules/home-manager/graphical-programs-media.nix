{
  pkgs,
  ...
}:

{
  home.packages = with pkgs; [

    # ------------------------------------------------------------
    # Graphical Applications with Nix for Media

    # Graphics and Diagrams
    gimp
    inkscape
    # drawio

    # Video
    kdePackages.kdenlive

    ## Video upscale
    ## video2x
  ];
}
