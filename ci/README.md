# nom-cache-discovery CI targets

`ci/build` aggregates every derivation in `packages.<system>` plus each
matching NixOS system toplevel.
`ci/checks` runs the product checks from the main flake plus the package checks
in `nix-output-monitor/test/package-checks.nix`.
`ci/vmTests` runs the NixOS tests from `nixos-test.nix` for every supported Nix
and Lix implementation.

`build` and `checks` expose one job per system: `hydraJobs.<system>.full` for
`x86_64-linux` and `aarch64-linux`.

`vmTests` exposes only `hydraJobs.x86_64-linux.full`. aarch64 vmTests wait for
the aarch64 builder.

## Run locally

From inside the target directory:

```sh
cd ci/build
nix build .#hydraJobs.x86_64-linux.full
```

```sh
cd ci/checks
nix build .#hydraJobs.x86_64-linux.full
```

```sh
cd ci/vmTests
nix build .#hydraJobs.x86_64-linux.full
```

Use `aarch64-linux` in place of `x86_64-linux` for `build` and `checks`. An
aarch64 build needs an aarch64 builder in `nix.buildMachines`; evaluation does
not.

## Check the target shape without building

```sh
nix eval --option allow-import-from-derivation true --option pure-eval true \
  --option flake-registry "" --no-write-lock-file \
  "git+file://$PWD?dir=ci/build#hydraJobs" --apply builtins.attrNames
```

```sh
nix eval --option allow-import-from-derivation true --option pure-eval true \
  --option flake-registry "" --no-write-lock-file \
  "git+file://$PWD?dir=ci/checks#hydraJobs" --apply builtins.attrNames
```

```sh
nix eval --option allow-import-from-derivation true --option pure-eval true \
  --option flake-registry "" --no-write-lock-file \
  "git+file://$PWD?dir=ci/vmTests#hydraJobs" --apply builtins.attrNames
```

The result is `[ "aarch64-linux" "x86_64-linux" ]` for `build` and `checks`,
and `[ "x86_64-linux" ]` for `vmTests`.

## Lock file

`ci/<target>/flake.lock` is generated once with `nix flake lock` inside the
target directory. It locks `target` to `path:../..` with no `narHash`, `rev` or
`lastModified`, so a parent source change stays visible without a lock update.
Do not run `nix flake update` and do not edit the lock.
