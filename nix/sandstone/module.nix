# Prepare host assets before source snapshotting, then compile native and
# Wasm units through separate Sandstone backends.
{ config, options, lib, pkgs, system, obeliskLib, ... }:

let
  tools = import ./default.nix {
    inherit system;
    inputs = config.inputs // { inherit pkgs; };
  };
  nativeCompiler = config.haskell-nix.project.pkg-set.config.ghc.package;
  nativeBackend = tools.cabalSandstoneWith {
    ghc = config.haskell-nix.project.shell.ghc;
    systemDependencies = nativeCompiler.depsBuildTarget
      ++ nativeCompiler.depsTargetTargetPropagated;
  };
  preparedInstallBuilder = pkgs.writeShellScriptBin "cabal-sandstone-install-unit" ''
    export OBELISK_SANDSTONE_HOST_PREPARED=1
    exec ${tools.builderExecutables.install-unit}/bin/cabal-sandstone-install-unit "$@"
  '';
  nativeRealBackend = pkgs.writeShellScriptBin "obelisk-native-build-backend" ''
    export CABAL_SANDSTONE_INSTALL_UNIT_BUILDER=${preparedInstallBuilder}
    exec ${nativeBackend}/bin/cabal-sandstone-build-backend "$@"
  '';
  nativeCabal = pkgs.writeShellScriptBin "cabal" ''
    if [ "''${OBELISK_SANDSTONE_HOST_PREPARING:-}" = 1 ]; then
      unset CABAL_BUILD_BACKEND
      exec ${tools.cabal-fork}/bin/cabal "$@"
    fi
    export CABAL_BUILD_BACKEND=${tools.obelisk-sandstone-host}/bin/obelisk-sandstone-host
    export CABAL_SANDSTONE_REAL_BACKEND=${nativeRealBackend}/bin/obelisk-native-build-backend
    export OBELISK_HOST_TOOL=${obeliskLib.obelisk-host.haskell-nix}
    export PATH=${tools.nix}/bin:"$PATH"
    exec ${tools.cabal-fork}/bin/cabal "$@"
  '';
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

  shell.nativeBuildInputs = [ nativeCabal ];
  shell.shellHook = lib.mkAfter ''
    # Select backends per command, not globally for arbitrary child tools.
    export CABAL_BUILD_BACKEND=
    export PATH=${nativeCabal}/bin:"$PATH"
  '';
}
