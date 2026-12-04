{
  pkgs,
  lib,
  src,
}:
let
  captured = pkgs.haskellPackages.callPackage (src + "/nix-output-monitor") {
    mkDerivation = args: args;
  };
  patchSource =
    name: file: importLine:
    pkgs.runCommand name { } ''
      mkdir -p $out
      cp -r ${src}/nix-output-monitor/. $out
      chmod -R u+w $out
      sed -i '/^module Main (main) where$/a ${importLine}' $out/${file}
    '';
in
{
  # INVENTORY: package.3.2
  package-3-2 =
    pkgs.haskell.lib.overrideCabal
      (pkgs.haskellPackages.callPackage (import "${patchSource "nom-source-package-3-2" "exe/Main.hs"
        "import Network.HTTP.Client.TLS ()"
      }") { })
      (_: {
        doCheck = false;
      });

  # INVENTORY: package.3.3
  package-3-3 =
    pkgs.haskell.lib.overrideCabal
      (pkgs.haskellPackages.callPackage (import "${patchSource "nom-source-package-3-3"
        "test/CacheDiscoveryTests.hs"
        "import Network.HTTP.Client.TLS ()"
      }") { })
      (_: {
        doCheck = true;
        checkPhase = ''
          runHook preCheck
          ./Setup build test:cache-discovery-tests
          runHook postCheck
        '';
      });

  # INVENTORY: package.3.4
  package-3-4 = pkgs.runCommand "nom-package-3-4" { } ''
    echo "${captured.pname}" > $out
  '';

  # INVENTORY: package.3.5
  package-3-5 =
    pkgs.runCommand "nom-package-3-5"
      {
        nativeBuildInputs = [
          (lib.getBin pkgs.haskellPackages.cabal2nix)
          pkgs.python3
        ];
        PYTHONDONTWRITEBYTECODE = "1";
      }
      ''
        mkdir -p work
        cp -r ${src}/nix-output-monitor work/nix-output-monitor
        cd work
        cabal2nix nix-output-monitor > generated.nix
        python3 ${./package-dep-diff.py} generated.nix ${src}/nix-output-monitor/default.nix
        touch $out
      '';
}
