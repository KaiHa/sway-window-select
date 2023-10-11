{ nixpkgs ? import <nixpkgs> {}, compiler ? "default", doBenchmark ? false }:

let

  inherit (nixpkgs) pkgs;

  f = { mkDerivation, aeson, base, bytestring, containers, extra
      , fmt, lib, optparse-applicative, pretty-simple, split
      , typed-process, cabal-install, haskell-language-server, hlint
      }:
      mkDerivation {
        pname = "sway-window-select";
        version = "0.2.0.0";
        src = ./.;
        isLibrary = false;
        isExecutable = true;
        executableHaskellDepends = [
          aeson base bytestring containers extra fmt optparse-applicative
          pretty-simple split typed-process
        ];
        buildDepends = [ cabal-install haskell-language-server hlint ];
        license = lib.licenses.mit;
        mainProgram = "sway-window-select";
      };

  haskellPackages = if compiler == "default"
                       then pkgs.haskellPackages
                       else pkgs.haskell.packages.${compiler};

  variant = if doBenchmark then pkgs.haskell.lib.doBenchmark else pkgs.lib.id;

  drv = variant (haskellPackages.callPackage f {});

in

  if pkgs.lib.inNixShell then drv.env else drv
