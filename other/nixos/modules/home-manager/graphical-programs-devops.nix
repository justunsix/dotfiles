{
  pkgs,
  ...
}:

{
  home.packages = with pkgs; [

    # ------------------------------------------------------------
    # Graphical Applications with Nix with DevOps

    # Editor
    zed-editor

  ];
}
