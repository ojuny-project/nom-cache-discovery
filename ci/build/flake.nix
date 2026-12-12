{
  description = "nom-cache-discovery build CI target";

  inputs.target.url = "path:../..";
  inputs.nixpkgs.follows = "target/nixpkgs";

  outputs =
    { self, target, nixpkgs }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
      ];

      mkFull =
        system:
        let
          pkgs = import nixpkgs { inherit system; };
          lib = pkgs.lib;
          packages = lib.filterAttrs (_: lib.isDerivation) target.packages.${system};
          toplevels = lib.mapAttrs'
            (name: configuration: lib.nameValuePair "system-${name}" configuration.config.system.build.toplevel)
            (
              lib.filterAttrs (
                _: configuration:
                (configuration.pkgs.stdenv.hostPlatform.system or null) == system
                && configuration.config.system.build ? toplevel
              ) (target.nixosConfigurations or { })
            );
        in
        pkgs.linkFarm "nom-cache-discovery-build-full-${system}" (
          lib.mapAttrsToList (name: path: { inherit name path; }) (packages // toplevels)
        );
    in
    {
      hydraJobs = builtins.listToAttrs (
        map (system: {
          name = system;
          value = { full = mkFull system; };
        }) systems
      );
    };
}
