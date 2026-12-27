# Sandstone-accelerated native and Wasm builds

Obelisk's **experimental** Sandstone shell compiles native application packages
and the Wasm frontend through
[cabal-sandstone](https://github.com/obsidiansystems/cabal-sandstone).
Asset generation, frontend orchestration, and JSFFI assembly run on the host
before the backend snapshots sources. Production Nix builds and ordinary
Cabal outside this shell retain their existing build backends.

## Prerequisites and use

Sandstone writes `x86_64-linux` derivations. It requires a **Nix 2.36 or newer
daemon**, the `ca-derivations` and `dynamic-derivations` experimental features,
and the `builder-rpc-v0` system feature. A newer client in the shell does not
upgrade an older daemon. A 2.35.x-only installation is insufficient. These are
upstream requirements, not optional Obelisk settings. See the
[Sandstone requirements](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/README.md#using-it-on-nixos)
and
[derivation platform](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/cabal-sandstone/src/CabalSandstone/Derivations.hs#L285-L300).

Enter the experimental shell on `x86_64-linux` with either:

```sh
nix develop .#sandstone
# or, for a non-flake checkout:
nix-shell -A sandstone
```

Then use the normal development command:

```sh
cabal build backend
cabal build backend -f native   # skip frontend cross-compilation
cabal run backend
cabal repl lib:common
```

The shell's native `cabal` uses a plan-aware host-preparation proxy. Cabal's
resolved targets and flags determine which host tasks run: static generation
first, then any frontend cross-build and bundle assembly, then runtime data
links. The native Sandstone backend snapshots and compiles sources only after
preparation succeeds. A common-library-only build does not generate assets or
build a frontend.

The Wasm dispatcher selects its own compiler and backend for the nested build.
Its target prefix follows the selected compiler: `wasm32-unknown-wasip1`,
`wasm32-unknown-wasi`, or `wasm32-wasi`. Backend activation is per command. It
is not a global login-session setting.

The default development shells and release builds retain their existing build
backends. The wrapper also keeps Obelisk's existing behavior. It removes native
linker flags from the Wasm link environment. See the
[integration](../nix/sandstone/module.nix),
[frontend hook](../lib/setup/src/Obelisk/Setup/Frontend/Wasm.hs), and
[original cross wrapper](../deps/nix-haskell/libs/cross/wrappers.nix).

## What Sandstone caches

Sandstone compiles each module in its own content-addressed derivation and uses
GHC's `-fno-write-if-self-recomp` for early cutoff. It rejects compilers older
than 9.14, so GHC 9.12 is not an option for this shell. See the
[version check](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/cabal-sandstone/src/CabalSandstone/CompilerDescription.hs#L42-L49)
and
[early-cutoff explanation](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/README.md#what-you-get).

Sandstone limits its scope on purpose:

- Dependencies in the haskell.nix shell compiler's package database remain
  prebuilt. Sandstone builds only the units that Cabal needs to compile.
- Sandstone can cache local `Simple` units per module, including Obelisk's
  `backend`, `common` and `frontend` packages.
- The setup code for `Custom` and `Hooks` packages builds each package as a
  whole. Sandstone does not apply per-module caching to those packages. See the
  [upstream build-type limit](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/README.md#limits).
- The small static and frontend trigger packages remain native Custom packages
  for compatibility with ordinary Cabal. In the Sandstone shell, host
  preparation performs their filesystem work first. An explicit install-builder
  signal prevents those hooks from repeating that work in a sandbox. Those
  packages still build normally. The static trigger has no Haskell modules. Its
  separate Simple package compiles the generated manifest once.
- Existing projects should adopt the updated skeleton's Simple backend and
  hook-only static trigger before using native Sandstone. The shell does not
  provide generic support for arbitrary Custom hooks that read outside their
  package.

For a `Simple` package, add every file that Template Haskell or CPP reads to
`extra-source-files` or `data-files`. Sandstone uses the package's `sdist` file
set. An undeclared file that ordinary in-tree Cabal can read may be absent from
the Nix build. See the
[source-file rule](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/README.md#limits).

## Selected compiler and source pins

Use Obelisk's existing haskell.nix `wasi32` cross compiler, not a second
bindist toolchain:

| Role | Selected source |
|---|---|
| Backend and matching forks | `obsidiansystems/cabal-sandstone` [`35029e9ae9418e8429dadfdad28921e71cfbe3dc`](https://github.com/obsidiansystems/cabal-sandstone/commit/35029e9ae9418e8429dadfdad28921e71cfbe3dc), with its locked `cabal` [`3163e13f1ee5b8f439aaa081c2013d5ba2f0cf89`](https://github.com/parenthetical/cabal/tree/3163e13f1ee5b8f439aaa081c2013d5ba2f0cf89) and `sandstone` [`c0c2a463528d65f5c134c1975c83293ddd739c8f`](https://github.com/obsidiansystems/sandstone/tree/c0c2a463528d65f5c134c1975c83293ddd739c8f) |
| Obelisk Wasm compiler | Existing haskell.nix pin [`0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8`](https://github.com/input-output-hk/haskell.nix/tree/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8), compiler `ghc9141` |
| GHC source | `stable-haskell/ghc` `ghc-9.14.1-iog`, revision [`902339d332fb4ce2b3c87dcac1ee6495d41ad886`](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/lazy-inputs/ghc9141/flake.lock) |

The exact compiler input is `projectCross.wasi32.shell.ghc`, the
`ghcForComponent` environment that carries the target package database. The
derivation exposes its `version` and `targetPrefix` attributes directly. See the
[wrapper definition](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/builder/ghc-for-component-wrapper.nix#L175-L190).
The [shell module](../nix/sandstone/module.nix) passes that compiler to
`cabalSandstoneWith` and supplies Node plus the matching cross toolchain:

```nix
cross = config.haskell-nix.nixpkgs.pkgsCross.wasi32;
compiler = config.haskell-nix.cross-compiler "wasi32";
systemDependencies = [
  pkgs.nodejs
  cross.stdenv.cc.bintools
  cross.buildPackages.llvmPackages.lld
  (lib.getLib cross.llvmPackages.libcxx)
  (lib.getDev cross.llvmPackages.libcxx)
] ++ compiler.depsBuildTarget
  ++ compiler.depsTargetTargetPropagated;
```

The target prefix follows from haskell.nix's `${targetPlatform.config}-` rule.
See the
[compiler definition](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/compiler/ghc/default.nix#L199-L204).
Pass this same wrapped compiler to Cabal and to `cabalSandstoneWith`. Do not
replace it with native `pkgs.haskell.compiler.ghc9141` or resolve away the
wrapper's package database. Keep the backend's pkg-config and native library
maps null to avoid injecting host libraries into the target build.

These fork commits include target-prefixed compiler support, preserve the
compiler wrapper, and make package metadata deterministic. Obelisk imports them
directly and applies no local source patches.

### Why not switch to `ghc-wasm-meta`?

A 9.14 bindist is available, but this integration does not need it. Obelisk's
existing `ghc-wasm-meta` revision publishes `wasm32-wasi-9.14.1.20260731`.
Revision
[`f82e579926cf0933eeaa094787b6a7a6cfc3c369`](https://github.com/haskell-wasm/ghc-wasm-meta/tree/f82e579926cf0933eeaa094787b6a7a6cfc3c369)
publishes `wasm32-wasi-9.14.1.20261206` and makes 9.14 its default. See the
[current metadata](https://github.com/haskell-wasm/ghc-wasm-meta/blob/5b96779e3d356b3962b6e9c85a9db3a1fcc31ed1/ghcup-wasm-0.0.9.yaml)
and
[newer compiler definition](https://github.com/haskell-wasm/ghc-wasm-meta/blob/f82e579926cf0933eeaa094787b6a7a6cfc3c369/pkgs/wasm32-wasi-ghc.nix).
If that toolchain is used elsewhere, its prefix is `wasm32-wasi-`. Its matching
`wasi-sdk`, Node, and JSFFI tools must stay together. See the
[Obelisk bindist module](../deps/nix-haskell/modules/compilers/ghc-wasm-meta/default.nix).
Do not mix that SDK or prefix with the haskell.nix compiler selected here.

For the haskell.nix compiler, do not add `ghc-wasm-meta`'s separate
`wasi-sdk`. Use the matching packages from the same cross package set, as in
the expression above. GHC's settings select `targetPackages.stdenv.cc` for C
compilation and `buildPackages.llvmPackages.lld` for `wasm-ld`. The wrapper's
own `ghc.llvmPackages` does not supply that linker. See the
[target toolchain selection](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/compiler/ghc/default.nix#L310-L318)
and
[Wasm compiler and linker commands](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/compiler/ghc/default.nix#L534-L543).
Make these packages explicit Sandstone system dependencies. GHC's settings
contain absolute store paths, but Sandstone replaces `PATH` for compile steps.
The Clang wrapper must be able to spawn `wasm-ld`. Use the raw cross compiler's
`depsBuildTarget` for its target CC and `depsTargetTargetPropagated` for target
runtime libraries, including the generated `libffi-wasm` `out` and `dev`
outputs. Do not substitute `pkgsCross.libffi` or traverse a host dependency
closure. See the
[target dependency metadata](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/compiler/ghc/default.nix#L685-L692).
Without those propagated outputs, a minimal Template Haskell compile can
succeed, but its final Wasm link fails with `wasm-ld: unable to find -lffi`.
Listing the outputs as system dependencies is not enough by itself.
`LIBRARY_PATH` does not guide this Wasm Clang invocation, and `NIX_LDFLAGS`
does not work without stdenv's target-role environment setup. The backend in
this branch appends `--extra-lib-dirs=<dependency>/lib` and
`--extra-include-dirs=<dependency>/include` at both Cabal configure paths.
Cabal then records the target `-L` and `-I` paths in its build configuration.
The build uses those recorded paths and does not rely on compiler-wrapper
environment hooks. See the
[configure-argument implementation](https://github.com/obsidiansystems/cabal-sandstone/blob/35029e9ae9418e8429dadfdad28921e71cfbe3dc/cabal-sandstone/src/CabalSandstone/SystemDependencies.hs).
The runtime patch adds the build-host Node and Wasm library paths to GHC's
`dyld.mjs`. The compiler also enables shared target libraries for Wasm. See the
[runtime patch](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/compiler/ghc/default.nix#L644-L682)
and
[shared-library default](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/compiler/ghc/default.nix#L43-L44).
`pkgs.nodejs` puts Node on `PATH`. It is not a substitute for the C toolchain,
LLD, or target runtime libraries.

The Wasm libc++ and libc++abi static archives must contain position-independent
code to link into the shared libraries that Template Haskell uses. Obelisk's
[Wasm runtime overlay](../nix/wasm-libcxx-pic.nix) enables PIC for both archives
and leaves the native runtime unchanged. The backend also receives explicit
library and header paths for both.

## Template Haskell, shared objects, and JSFFI

The selected sources provide the required mechanisms:

- GHC 9.14's Wasm backend evaluates Template Haskell through a Node `dyld`
  script and requires a recent Node at compile time. See the
  [GHC 9.14.1 guide](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/wasm.html#using-ghci-with-the-wasm-backend).
- Obelisk's Cabal project enables `shared: True` for Wasm. Sandstone records
  dynamic-too outputs and gives splice and plugin modules the installed
  dependency objects and package databases. See
  [dynamic outputs](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/cabal-sandstone/src/CabalSandstone/GhcArguments.hs#L109-L126),
  [compile-time code inputs](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/cabal-sandstone/src/CabalSandstone/UnitPlan.hs#L545-L610),
  and the [Obelisk setting](../skeleton/cabal.project).
- The frontend links a WASI reactor with `hs_start` exported. GHC writes JSFFI
  custom sections. Then `post-link.mjs` must generate `ghc_wasm_jsffi.js`.
  Sandstone does not perform this browser-assembly step. See the
  [frontend link flags](../skeleton/frontend/frontend.cabal) and
  [GHC JSFFI post-link contract](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/wasm.html#the-javascript-api).
  Keeping the native Setup hook preserves that step, the WASI browser shim,
  and optional processing with `wasm-opt` and `wasm-tools`.

## Confirmed support versus remaining gaps

Primary sources confirm the 9.14 compiler and prefix, target toolchain and Node
wiring, and Sandstone's version gate and per-module design. They also confirm
its Custom Setup behavior and GHC's Template Haskell, shared-object, and JSFFI
contracts described above.

The skeleton's Wasm units compile and link through Sandstone, including
Template Haskell. JSFFI extraction and browser-bundle assembly complete, and the
native backend links and serves HTTP. A no-change Wasm rebuild reuses the
existing executable.

### Rebuild boundaries

Do not enable `TemplateHaskell` or `QuasiQuotes` for an entire component unless
every module needs them. Sandstone must then assume every module can execute
imported code at compile time, so it tracks both dependency objects and
interfaces. This disables interface-only cutoff on both native and Wasm builds.

The skeleton enables those extensions only in source files that need them. The
skeleton's native-only path splices are separate from the splice-free
cross-target path module. Existing projects should remove the two extensions
from `default-extensions` and add `LANGUAGE` pragmas where needed.
`TemplateHaskellQuotes` can remain enabled because quotations alone do not
execute imported code.

Actual splices still need to rebuild when imported implementations change,
even if their interfaces are identical. Ordinary modules can reuse unchanged
interfaces. Optimized builds may expose function bodies in interfaces.
`ob-run` disables those unfoldings for development, so more implementation
edits become eligible for cutoff.

The backend also normalizes package file-list ordering. Otherwise filesystem
enumeration order can invalidate unchanged dependencies and modules that
execute code at compile time.

Browser execution is not yet validated. GHC's Wasm interpreter can emit
missing-extra-shared-lib warnings for libc++, libc++abi, and libdl even when
the skeleton build succeeds. Template Haskell that directly requires those
shared-library symbols needs separate validation. Keep treating this shell as
experimental. Projects with additional system libraries or cross-built Custom
packages need extra care.
