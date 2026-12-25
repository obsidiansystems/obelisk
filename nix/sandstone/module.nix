# Keep native Setup hooks on the host. Only the Wasm Cabal dispatcher uses
# Sandstone; the original dispatcher still filters native linker flags.
{ config, options, lib, pkgs, system, ... }:

let
  tools = import ./default.nix {
    inherit system;
    inputs = config.inputs // { inherit pkgs; };
  };
  originalWrappers = options.cross-wrappers.default;
in {
  cross-wrappers = lib.mkForce ({ ghc, pkgs }:
    let
      wrappers = originalWrappers { inherit ghc pkgs; };
      prefix = lib.removeSuffix "-" (ghc.targetPrefix or "");
      cross = config.haskell-nix.nixpkgs.pkgsCross.wasi32;
      compiler = config.haskell-nix.cross-compiler "wasi32";
      backend = tools.cabalSandstoneWith {
        inherit ghc;
        # Clang spawns wasm-ld by name, even when GHC's own settings use
        # absolute tool paths. Keep the compiler's target toolchain on
        # builder PATH, not a native library/pkg-config map.
        systemDependencies = [
          pkgs.nodejs
          cross.stdenv.cc.bintools
          cross.buildPackages.llvmPackages.lld
          (lib.getLib cross.llvmPackages.libcxx)
          (lib.getDev cross.llvmPackages.libcxx)
        ] ++ compiler.depsBuildTarget
          # Includes the compiler's Wasm libffi and headers. Native
          # compiler buildInputs would introduce host libraries instead.
          ++ compiler.depsTargetTargetPropagated;
      };
    in
      if !lib.hasPrefix "wasm32-" prefix then wrappers
      else assert lib.assertMsg (lib.versionAtLeast ghc.version "9.14")
        "The sandstone shell needs a Wasm GHC >= 9.14 for early cutoff.";
      map (wrapper: pkgs.writeShellScriptBin prefix ''
        if [ "''${1:-}" = cabal ]; then
          shift
          export CABAL_BUILD_BACKEND=${backend}/bin/cabal-sandstone-build-backend
          export PATH=${tools.nix}/bin:"$PATH"
          exec ${wrapper}/bin/${prefix} ${tools.cabal-fork}/bin/cabal "$@"
        fi
        exec ${wrapper}/bin/${prefix} "$@"
      '') wrappers
  );

  shell.shellHook = lib.mkAfter ''
    # A globally enabled backend would sandbox native Custom Setup hooks,
    # which need sibling source directories and start the Wasm build.
    export CABAL_BUILD_BACKEND=
  '';
}
