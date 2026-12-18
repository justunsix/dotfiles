{
  description = "NixOS Configuration Using Flakes";

  inputs = {
    # Channel branches: https://wiki.nixos.org/wiki/Channel_branches
    # Nixpkgs
    nixpkgs.url = "https://channels.nixos.org/nixos-26.11/nixexprs.tar.zst";
    # You can access packages and modules from different nixpkgs revs
    # at the same time. Here's an working example:
    nixpkgs-unstable.url = "https://channels.nixos.org/nixos-unstable/nixexprs.tar.zst";
    # Also see the 'unstable-packages' overlay at 'overlays/default.nix'.

    nixos-hardware = {
      url = "github:NixOS/nixos-hardware";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Home manager
    home-manager = {
      url = "github:nix-community/home-manager/master";
      inputs.nixpkgs.follows = "nixpkgs-unstable";
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      nixpkgs-unstable,
      home-manager,
      nixos-hardware,
      ...
    }@inputs:
    let
      # Supported systems for your flake packages, shell, etc.
      systems = [
        "aarch64-linux"
        "i686-linux"
        "x86_64-linux"
        "aarch64-darwin"
        "x86_64-darwin"
      ];
      # This is a function that generates an attribute by calling a function you
      # pass to it, with each system as an argument
      forAllSystems = nixpkgs.lib.genAttrs systems;
    in
    {
      # # Your custom packages
      # # Accessible through 'nix build', 'nix shell', etc
      # packages = forAllSystems (system: import ./pkgs nixpkgs.legacyPackages.${system});
      # # Formatter for your nix files, available through 'nix fmt'
      # # Other options beside 'alejandra' include 'nixpkgs-fmt'
      # formatter = forAllSystems (system: nixpkgs.legacyPackages.${system}.alejandra);

      # # Your custom packages and modifications, exported as overlays
      # overlays = import ./overlays {inherit inputs;};
      # # Reusable nixos modules you might want to export
      # # These are usually stuff you would upstream into nixpkgs
      # nixosModules = import ./modules/nixos;
      # # Reusable home-manager modules you might want to export
      # # These are usually stuff you would upstream into home-manager
      # homeManagerModules = import ./modules/home-manager;

      # NixOS configuration entrypoint
      # Available through 'nixos-rebuild --flake .#your-hostname'
      nixosConfigurations = {
        # replace with your hostname
        surface = nixpkgs.lib.nixosSystem {
          specialArgs = { inherit inputs; };
          modules = [
            # > Our main nixos configuration file <
            ./hosts/surface/configuration.nix
            # nixos-hardware.nixosModules.microsoft-surface-common
          ];
        };
        nixosbtw = nixpkgs.lib.nixosSystem {
          specialArgs = { inherit inputs; };
          modules = [
            ./hosts/nixosbtw/configuration.nix
            #"${inputs.nixpkgs-unstable}/nixos/modules/services/networking/portmaster.nix"
          ];
        };
        nixosmis = nixpkgs.lib.nixosSystem {
          specialArgs = { inherit inputs; };
          modules = [
            ./hosts/nixosmis/configuration.nix
            # "${inputs.nixpkgs-unstable}/nixos/modules/services/networking/portmaster.nix"
            nixos-hardware.nixosModules.common-cpu-amd
            nixos-hardware.nixosModules.common-gpu-amd
            nixos-hardware.nixosModules.common-pc-ssd
          ];
        };
        nixosp14 = nixpkgs.lib.nixosSystem {
          specialArgs = { inherit inputs; };
          modules = [
            ./hosts/nixosp14/configuration.nix
            # "${inputs.nixpkgs-unstable}/nixos/modules/services/networking/portmaster.nix"
            nixos-hardware.nixosModules.common-pc-laptop
            nixos-hardware.nixosModules.common-pc-ssd
            nixos-hardware.nixosModules.common-cpu-amd
            nixos-hardware.nixosModules.common-gpu-amd
            nixos-hardware.nixosModules.lenovo-thinkpad-p14s-amd-gen6
          ];
        };
      };

      # Standalone home-manager configuration entrypoint
      # Available through 'home-manager --flake .#your-username@your-hostname'
      homeConfigurations = {
        # replace with your username@hostname
        "justin@nixosbtw" = home-manager.lib.homeManagerConfiguration {
          # Home-manager requires 'pkgs' instance
          pkgs = nixpkgs-unstable.legacyPackages.x86_64-linux; # replace x86_64-linux with host's architecture
          extraSpecialArgs = {
            inherit inputs;
            pkgs-stable = import nixpkgs {
              # Temporary workaround to allow Zotero install
              config = {
                allowUnfree = true;
                permittedInsecurePackages = [
                  "firefox-esr-140-bin-unwrapped-140.17.0esr"
                ];
              };
              system = "x86_64-linux";
            };
          };
          modules = [
            # > home-manager configuration <
            ./home-manager/home.nix
          ];
        };
        "justin@surface" = home-manager.lib.homeManagerConfiguration {
          # Home-manager requires 'pkgs' instance
          pkgs = nixpkgs-unstable.legacyPackages.x86_64-linux; # replace x86_64-linux with host's architecture
          extraSpecialArgs = {
            inherit inputs;
            pkgs-stable = import nixpkgs {
              # Temporary workaround to allow Zotero install
              config = {
                allowUnfree = true;
                permittedInsecurePackages = [
                  "firefox-esr-140-bin-unwrapped-140.17.0esr"
                ];
              };
              system = "x86_64-linux";
            };
          };
          modules = [
            # > home-manager configuration <
            ./home-manager/home-nm.nix
          ];
        };
        "justin@nixosmis" = home-manager.lib.homeManagerConfiguration {
          # Home-manager requires 'pkgs' instance
          pkgs = nixpkgs-unstable.legacyPackages.x86_64-linux; # replace x86_64-linux with host's architecture
          extraSpecialArgs = {
            inherit inputs;
            pkgs-stable = import nixpkgs {
              # Temporary workaround to allow Zotero install
              config = {
                allowUnfree = true;
                permittedInsecurePackages = [
                  "firefox-esr-140-bin-unwrapped-140.17.0esr"
                ];
              };
              system = "x86_64-linux";
            };
          };
          modules = [
            # > home-manager configuration <
            ./home-manager/home.nix
          ];
        };
        "justin@nixosp14" = home-manager.lib.homeManagerConfiguration {
          # Home-manager requires 'pkgs' instance
          pkgs = nixpkgs-unstable.legacyPackages.x86_64-linux; # replace x86_64-linux with host's architecture
          extraSpecialArgs = {
            inherit inputs;
            pkgs-stable = import nixpkgs {
              # Temporary workaround to allow Zotero install
              config = {
                allowUnfree = true;
                permittedInsecurePackages = [
                  "firefox-esr-140-bin-unwrapped-140.17.0esr"
                ];
              };
              system = "x86_64-linux";
            };
          };
          modules = [
            # > home-manager configuration <
            ./home-manager/home-nm.nix
          ];
        };
        # Placeholder for non-NixOS home manager configuration
        # "justin@ubuntu" = home-manager.lib.homeManagerConfiguration {
        # Home-manager requires 'pkgs' instance
        # pkgs = nixpkgs-unstable.legacyPackages.x86_64-linux; # replace x86_64-linux with host's architecture
        # extraSpecialArgs = { inherit inputs; };
        #     modules = [
        #       ./home-manager/home-non-nixos.nix
        #     ];
        # };
      };

    };
}
