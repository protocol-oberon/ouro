{
    description = "Ouro Programming Language";

    inputs = {
        nixpkgs-stable.url   = "github:nixos/nixpkgs/nixos-25.11";
        nixpkgs-unstable.url = "github:NixOS/nixpkgs/nixos-unstable";
        flake-utils.url      = "github:numtide/flake-utils";
    };

    outputs = { self, nixpkgs-stable, nixpkgs-unstable, flake-utils }:
        flake-utils.lib.eachDefaultSystem (system:
            let
                pkgs-stable   = import nixpkgs-stable   { inherit system; };
                pkgs-unstable = import nixpkgs-unstable { inherit system; };

                # Define the ouro compiler package
                ouro = pkgs-unstable.haskellPackages.developPackage {
                    root     = ./.;
                    modifier = drv: pkgs-unstable.haskell.lib.doJailbreak drv;
                };

                # The Emacs mode for .ouro files
                ouro-mode = pkgs-unstable.emacsPackages.trivialBuild {
                    pname   = "ouro-mode";
                    version = "0.1";
                    src     = ./support/emacs;
                };
            in
            {
                devShells.default = pkgs-unstable.mkShell {
                    packages = [
                        pkgs-unstable.haskellPackages.haskell-language-server
                        pkgs-unstable.cabal-install
                        pkgs-unstable.haskell.compiler.ghc910
                        pkgs-unstable.zlib
                        pkgs-unstable.haskellPackages.hoogle
                        pkgs-unstable.stylish-haskell
                        pkgs-unstable.jq
                        ouro-mode
                    ];
                };

                # Export the ouro compiler and its Emacs mode
                packages.default   = ouro;
                packages.ouro-mode = ouro-mode;
                apps.default       = {
                    type    = "app";
                    program = "${ouro}/bin/ouro";
                };
            }
        );
}
