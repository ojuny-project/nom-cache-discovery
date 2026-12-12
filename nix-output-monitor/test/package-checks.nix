{
  pkgs,
  lib,
  src,
}:
let
  captured = pkgs.haskellPackages.callPackage (src + "/nix-output-monitor") {
    mkDerivation = args: args;
  };
  integrationBuilds = import ./integration/all.nix;
  addImport =
    file: importLine:
    ''
      chmod u+w ${file}
      sed -i '/^module Main (main) where$/a ${importLine}' ${file}
    '';
in
{
  # INVENTORY: package.3.2
  package-3-2 =
    pkgs.haskell.lib.overrideCabal
      (pkgs.haskellPackages.callPackage (src + "/nix-output-monitor") { })
      (_: {
        postPatch = addImport "exe/Main.hs" "import Network.HTTP.Client.TLS ()";
        doCheck = false;
      });

  # INVENTORY: package.3.3
  package-3-3 =
    pkgs.haskell.lib.overrideCabal
      (pkgs.haskellPackages.callPackage (src + "/nix-output-monitor") { })
      (_: {
        postPatch = addImport "test/CacheDiscoveryTests.hs" "import Network.HTTP.Client.TLS ()";
        doCheck = true;
        checkPhase = ''
          runHook preCheck
          # ${toString integrationBuilds}
          ./Setup test cache-discovery-tests
          runHook postCheck
        '';
      });

  # INVENTORY: package.3.4
  package-3-4 =
    let
      dependencySections = [
        "libraryHaskellDepends"
        "executableHaskellDepends"
        "testHaskellDepends"
      ];
      requiredDependencies = [
        "http-client"
        "http-client-tls"
      ];
      missingDependencies = lib.concatMap (
        section:
        map (dependency: "${section}:${dependency}") (
          lib.filter (
            dependency: !(lib.any (item: item != null && lib.getName item == dependency) captured.${section})
          ) requiredDependencies
        )
      ) dependencySections;
    in
    assert lib.assertMsg (
      missingDependencies == [ ]
    ) "package-3-4: missing dependencies: ${lib.concatStringsSep ", " missingDependencies}";
    pkgs.runCommand "nom-package-3-4" { } "touch $out";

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
