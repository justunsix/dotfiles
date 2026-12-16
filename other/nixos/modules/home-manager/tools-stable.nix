{
  pkgs-stable,
  ...
}:

{

  # ------------------------------------------------------------
  # Packages pinned to the stable nixpkgs input in flake
  home.packages = with pkgs-stable; [

    # Browser
    firefox

    # File Management
    gfold

    # ------------------------------------------------------------
    # Graphical Applications with Nix

    # Books, Library, Knowledge
    calibre
    anki

    # Productivity
    libreoffice
    ## Email
    ## thunderbird

    # Information Management
    ## Library and Bibliography management
    zotero

    ## Video upscale
    ## video2x

  ];

}
