{
  description = "nom-cache-discovery vmTests CI target";

  inputs.target.url = "path:../..";
  inputs.nixpkgs.follows = "target/nixpkgs";

  outputs =
    { self, target, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; };
      lib = pkgs.lib;
      nixPackages =
        map (nixVersion: pkgs.nixVersions.${nixVersion}) [
          "stable"
          "latest"
          "git"
        ]
        ++ map (lixVersion: pkgs.lixPackageSets.${lixVersion}.lix) [
          "stable"
          "latest"
          "git"
        ];
      testNomAgainstNixImpl = import ../../nixos-test.nix {
        nom-test = lib.getOutput "test" target.packages.${system}.default;
        inherit system lib;
        inherit (pkgs.testers) runNixOSTest;
      };
      vmTests = lib.genAttrs' nixPackages (
        nixImpl:
        lib.nameValuePair "nixos-test_${lib.getName nixImpl}_${lib.replaceString "." "_" (lib.getVersion nixImpl)}" (
          testNomAgainstNixImpl nixImpl
        )
      );
    in
    {
      hydraJobs.x86_64-linux.full = pkgs.linkFarm "nom-cache-discovery-vmTests-full-x86_64-linux" (
        lib.mapAttrsToList (name: path: { inherit name path; }) vmTests
      );
    };
}
