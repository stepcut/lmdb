{
  description = "Minimal LMDB bindings";

  inputs = {
    ppad-nixpkgs = {
      type = "git";
      url  = "git://git.ppad.tech/nixpkgs.git";
      ref  = "master";
    };
    flake-utils.follows = "ppad-nixpkgs/flake-utils";
    nixpkgs.follows = "ppad-nixpkgs/nixpkgs";
  };

  outputs = { self, nixpkgs, flake-utils, ppad-nixpkgs }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        lib = "ppad-lmdb";

        pkgs  = import nixpkgs { inherit system; };
        hlib  = pkgs.haskell.lib;
        llvm  = pkgs.llvmPackages_19.llvm;
        clang = pkgs.llvmPackages_19.clang;

        hpkgs = pkgs.haskell.packages.ghc910.extend (new: old: {
          ${lib} = new.callCabal2nix lib ./. { };
        });

        cc        = pkgs.stdenv.cc;
        ghc       = hpkgs.ghc;
        cabal     = hpkgs.cabal-install;
        lmdb      = pkgs.lmdb;
        pkgconfig = pkgs.pkg-config;
      in
        {
          packages.default = hpkgs.${lib};

          packages.haddock = hpkgs.${lib}.doc;

          devShells.default = hpkgs.shellFor {
            packages = p: [
              (hlib.doBenchmark p.${lib})
            ];

            buildInputs = [
              cabal
              cc
              llvm
              lmdb
              pkgconfig
            ];

            doBenchmark = true;

            shellHook = ''
              PS1="[${lib}] \w$ "
              echo "entering ${system} shell, using"
              echo "cc:    $(${cc}/bin/cc --version | head -1)"
              echo "ghc:   $(${ghc}/bin/ghc --version)"
              echo "cabal: $(${cabal}/bin/cabal --version | head -1)"
              echo "llc:   $(${llvm}/bin/llc --version | awk '/LLVM version/ {$1=$1; print; exit}')"
              echo "lmdb:  ${lmdb.version}"
            '';
          };
        }
      );
}
