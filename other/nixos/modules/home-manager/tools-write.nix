{
  pkgs-stable,
  ...
}:

{

  # ------------------------------------------------------------
  # Packages pinned to the stable nixpkgs input in flake
  home.packages = with pkgs-stable; [

    # Information Management
    ## Library and Bibliography management
    zotero

    # Productivity
    libreoffice
    ## Email
    ## thunderbird

  ];

}
