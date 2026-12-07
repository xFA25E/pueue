{
  description = "Emacs package for cyrillic-dvorak-im";

  inputs = {
    eldev.flake = false;
    eldev.url = "github:doublep/eldev/1.3.1";
    emacs-overlay.inputs.nixpkgs.follows = "nixpkgs";
    emacs-overlay.url = "github:nix-community/emacs-overlay";
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
  };

  outputs = {
    self,
    nixpkgs,
    emacs-overlay,
    ...
  } @ inputs: let
    inherit (nixpkgs) lib;

    systems = ["x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin"];
    forAllSystems = f: lib.genAttrs systems (system: f (pkgsFor system));

    pkgsFor = system:
      import nixpkgs {
        inherit system;
        overlays = [emacs-overlay.overlay self.overlays.default];
      };

    meta = import ./nix/meta.nix {
      inherit lib;
      src = self;
      emacsOverlay = emacs-overlay;
    };
  in {
    overlays.default = final: prev: {
      emacsPackagesFor = emacs:
        (prev.emacsPackagesFor emacs).overrideScope (efinal: _: {
          ${meta.name} = efinal.callPackage ./nix/emacs-package.nix {
            inherit meta;
            src = self;
            rev = self.rev or "0000000000000000000000000000000000000000";
            emacsPkgs = efinal;
          };
        });
    };

    packages = forAllSystems (pkgs: {
      default = (pkgs.emacsPackagesFor pkgs.emacs).${meta.name};
      "emacs-${meta.name}" = (pkgs.emacsPackagesFor pkgs.emacs).${meta.name};
    });

    devShells = forAllSystems (pkgs: {
      default = pkgs.mkShell {
        packages = [
          (pkgs.callPackage ./nix/eldev.nix {src = inputs.eldev;})
          pkgs.alejandra
          pkgs.statix
        ];
        shellHook = ''
          export ELDEV_DIR=$PWD/.eldev
        '';
      };
    });

    checks = forAllSystems (pkgs: {
      inherit (self.packages.${pkgs.stdenv.hostPlatform.system}) default;
    });

    formatter = forAllSystems (pkgs: pkgs.alejandra);
  };
}
