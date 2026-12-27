# Sandstone-accelerated native and Wasm builds

Obelisk's **experimental** Sandstone shell compiles native application packages
and the Wasm frontend through
[cabal-sandstone](https://github.com/obsidiansystems/cabal-sandstone).
Asset generation, frontend orchestration, and JSFFI assembly run on the host
before the backend snapshots sources. Production Nix builds and ordinary
Cabal outside this shell retain their existing build backends.

## Prerequisites and use

Sandstone currently writes `x86_64-linux` derivations. It requires a **Nix
2.36 or newer daemon**, the `ca-derivations` and `dynamic-derivations`
experimental features, and the `builder-rpc-v0` system feature. A newer client
in the shell does not upgrade an older daemon; a 2.35.x-only installation is
insufficient. These are upstream requirements, not optional Obelisk settings
([Sandstone requirements](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/README.md#using-it-on-nixos),
[derivation platform](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/cabal-sandstone/src/CabalSandstone/Derivations.hs#L285-L300)).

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
links. Only after preparation succeeds does the native Sandstone backend
snapshot and compile sources. A common-library-only build does not generate
assets or build a frontend.

The Wasm dispatcher selects its own compiler and backend for the nested build.
Its target prefix follows the selected compiler (`wasm32-unknown-wasip1`,
`wasm32-unknown-wasi`, or `wasm32-wasi`). Backend activation is per command,
not a global login-session setting.

The default development shells and release builds retain their existing build
backends. The wrapper
also retains Obelisk's existing filtering of native linker flags from the Wasm
link environment ([integration](../nix/sandstone/module.nix),
[frontend hook](../lib/setup/src/Obelisk/Setup/Frontend/Wasm.hs),
[original cross wrapper](../deps/nix-haskell/libs/cross/wrappers.nix)).

## What gets cached

Sandstone compiles a module in its own content-addressed derivation and uses
GHC's `-fno-write-if-self-recomp` for early cutoff. It rejects compilers older
than 9.14; GHC 9.12 is therefore not an option for this shell
([version check](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/cabal-sandstone/src/CabalSandstone/CompilerDescription.hs#L42-L49),
[early-cutoff explanation](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/README.md#what-you-get)).

The scope is deliberately narrow:

- Dependencies already installed in the haskell.nix shell compiler's package
  database remain prebuilt; Sandstone builds units Cabal actually needs to
  compile.
- Local `Simple` units, including Obelisk's `backend`, `common` and `frontend` packages,
  are eligible for per-module caching.
- `Custom` and `Hooks` packages are built whole by their own setup code and do
  not receive per-module caching ([upstream build-type limit](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/README.md#limits)).
- The small static/frontend trigger packages remain native Custom packages
  for ordinary Cabal compatibility. In the Sandstone shell, host preparation
  performs their filesystem work first, and an explicit install-builder
  signal prevents those hooks from repeating it in a sandbox. Their package
  builds still run normally. The static trigger has no Haskell modules;
  the generated manifest is compiled once by its separate Simple package.
- Existing projects should adopt the updated skeleton's Simple backend and
  hook-only static trigger before using native Sandstone. This is not generic
  support for arbitrary Custom hooks that read outside their package.

For a `Simple` package, files read by Template Haskell or CPP must be listed in
`extra-source-files` or `data-files`. Sandstone uses the package's `sdist`
file set, so an undeclared file that plain in-tree Cabal can read may be absent
from the Nix build ([source-file rule](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/README.md#limits)).

## Selected compiler and source pins

Use Obelisk's existing **haskell.nix `wasi32` cross compiler**, not a second
bindist toolchain:

| Role | Selected source |
|---|---|
| Backend and matching forks | `obsidiansystems/cabal-sandstone` [`35029e9ae9418e8429dadfdad28921e71cfbe3dc`](https://github.com/obsidiansystems/cabal-sandstone/commit/35029e9ae9418e8429dadfdad28921e71cfbe3dc), with its locked `cabal` [`3163e13f1ee5b8f439aaa081c2013d5ba2f0cf89`](https://github.com/parenthetical/cabal/tree/3163e13f1ee5b8f439aaa081c2013d5ba2f0cf89) and `sandstone` [`c0c2a463528d65f5c134c1975c83293ddd739c8f`](https://github.com/obsidiansystems/sandstone/tree/c0c2a463528d65f5c134c1975c83293ddd739c8f) |
| Obelisk Wasm compiler | Existing haskell.nix pin [`0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8`](https://github.com/input-output-hk/haskell.nix/tree/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8), compiler `ghc9141` |
| GHC source | `stable-haskell/ghc` `ghc-9.14.1-iog`, revision [`902339d332fb4ce2b3c87dcac1ee6495d41ad886`](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/lazy-inputs/ghc9141/flake.lock) |

The exact compiler input is `projectCross.wasi32.shell.ghc`, the
`ghcForComponent` environment carrying the target package database. Its
`version` and `targetPrefix` attributes are available directly on the
derivation ([wrapper definition](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/builder/ghc-for-component-wrapper.nix#L175-L190)).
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

The target prefix follows from haskell.nix's `${targetPlatform.config}-`
rule ([compiler definition](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/compiler/ghc/default.nix#L199-L204)).
Pass this same wrapped compiler to Cabal and to `cabalSandstoneWith`; do not
replace it with native `pkgs.haskell.compiler.ghc9141` or resolve away the
wrapper's package database. Leaving the backend's pkg-config and native
library maps null avoids injecting host libraries into the target build.

These fork commits include target-prefixed compiler support, compiler-wrapper
preservation, and deterministic package metadata. Obelisk imports them directly;
no local source patches are applied.

### Why not switch to `ghc-wasm-meta`?

A 9.14 bindist is available, but it is unnecessary for this integration.
Obelisk's existing `ghc-wasm-meta` revision already publishes
`wasm32-wasi-9.14.1.20260731`; revision
[`f82e579926cf0933eeaa094787b6a7a6cfc3c369`](https://github.com/haskell-wasm/ghc-wasm-meta/tree/f82e579926cf0933eeaa094787b6a7a6cfc3c369)
publishes `wasm32-wasi-9.14.1.20261206` and makes 9.14 its default
([current metadata](https://github.com/haskell-wasm/ghc-wasm-meta/blob/5b96779e3d356b3962b6e9c85a9db3a1fcc31ed1/ghcup-wasm-0.0.9.yaml),
[newer compiler definition](https://github.com/haskell-wasm/ghc-wasm-meta/blob/f82e579926cf0933eeaa094787b6a7a6cfc3c369/pkgs/wasm32-wasi-ghc.nix)).
If that toolchain is used elsewhere, its prefix is `wasm32-wasi-`, and its
matching `wasi-sdk`, Node, and JSFFI tools must stay together
([Obelisk bindist module](../deps/nix-haskell/modules/compilers/ghc-wasm-meta/default.nix)).
Do not mix that SDK or prefix with the haskell.nix compiler selected here.

For the haskell.nix compiler, **do not add `ghc-wasm-meta`'s separate
`wasi-sdk`**. Use the matching packages from the same cross package set, as in
the expression above. GHC's settings select `targetPackages.stdenv.cc` for C
compilation and `buildPackages.llvmPackages.lld` for `wasm-ld`; the wrapper's
own `ghc.llvmPackages` is not the source of that linker ([target toolchain
selection](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/compiler/ghc/default.nix#L310-L318),
[Wasm compiler and linker commands](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/compiler/ghc/default.nix#L534-L543)).
These packages must be explicit Sandstone system dependencies: although GHC's
settings contain absolute store paths, Sandstone replaces `PATH` for compile
steps, and the Clang wrapper must be able to spawn `wasm-ld`. Use the raw cross
compiler's `depsBuildTarget` for its target CC and
`depsTargetTargetPropagated` for target runtime libraries, including the
generated `libffi-wasm` `out` and `dev` outputs; do not substitute
`pkgsCross.libffi` or walk a host dependency closure ([target dependency
metadata](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/compiler/ghc/default.nix#L685-L692)).
Without those propagated outputs, a minimal Template Haskell compile can
succeed but its final Wasm link fails with `wasm-ld: unable to find -lffi`.
Listing the outputs as system dependencies is not by itself enough:
`LIBRARY_PATH` does not guide this Wasm Clang invocation, and `NIX_LDFLAGS`
does not work without stdenv's target-role environment setup. The branch's
backend therefore appends `--extra-lib-dirs=<dependency>/lib` and
`--extra-include-dirs=<dependency>/include` at both Cabal configure paths, so
the target `-L`/`-I` paths are recorded in Cabal's build configuration rather
than left to compiler-wrapper environment hooks ([configure-argument
implementation](https://github.com/obsidiansystems/cabal-sandstone/blob/35029e9ae9418e8429dadfdad28921e71cfbe3dc/cabal-sandstone/src/CabalSandstone/SystemDependencies.hs)).
GHC's `dyld.mjs` is separately patched with the build-host Node and Wasm
library paths, and the compiler enables shared target libraries for Wasm
([runtime patch](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/compiler/ghc/default.nix#L644-L682),
[shared-library default](https://github.com/input-output-hk/haskell.nix/blob/0093d8e2098d42c9f7ed76e959cb6d3b39feaeb8/compiler/ghc/default.nix#L43-L44)).
`pkgs.nodejs` keeps Node explicitly on `PATH`; it is not a substitute for the
C toolchain, LLD, or target runtime libraries.

The Wasm libc++ and libc++abi static archives must contain position-independent
code to link into the shared libraries used by Template Haskell. Obelisk's
[Wasm runtime overlay](../nix/wasm-libcxx-pic.nix) enables PIC for both without
changing the native runtime. The backend also receives their library and
header paths explicitly.

## Template Haskell, shared objects, and JSFFI

The required mechanisms are present in the selected sources:

- GHC 9.14's Wasm backend evaluates Template Haskell through a Node `dyld`
  script and requires a recent Node at compile time
  ([GHC 9.14.1 guide](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/wasm.html#using-ghci-with-the-wasm-backend)).
- Obelisk's Cabal project enables `shared: True` for Wasm. Sandstone records
  dynamic-too outputs and gives splice/plugin modules installed dependency
  objects and package databases ([dynamic outputs](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/cabal-sandstone/src/CabalSandstone/GhcArguments.hs#L109-L126),
  [compile-time code inputs](https://github.com/parenthetical/cabal-sandstone/blob/c4900ab19251b2197fcd7e918553f118cd3b39bb/cabal-sandstone/src/CabalSandstone/UnitPlan.hs#L545-L610),
  [Obelisk setting](../skeleton/cabal.project)).
- The frontend already links a WASI reactor with `hs_start` exported. GHC
  writes JSFFI custom sections, after which `post-link.mjs` must generate
  `ghc_wasm_jsffi.js`; Sandstone does not perform this browser-assembly step
  ([frontend link flags](../skeleton/frontend/frontend.cabal),
  [GHC JSFFI post-link contract](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/wasm.html#the-javascript-api)).
  Keeping the native Setup hook preserves that step, the WASI browser shim,
  and optional `wasm-opt`/`wasm-tools` processing.

## Confirmed support versus remaining gaps

**Confirmed by primary sources:** the 9.14 compiler and prefix, target
toolchain/Node wiring, Sandstone's version gate and per-module design, its
Custom Setup behavior, and GHC's TH/shared/JSFFI contracts described above.

**Build validation:** the skeleton's Wasm units compile and link through
Sandstone, including Template Haskell; JSFFI extraction and browser-bundle
assembly complete, and the native backend links and serves HTTP. A no-change
Wasm rebuild reuses the existing executable.

### Rebuild boundaries

Do not enable `TemplateHaskell` or `QuasiQuotes` for an entire component unless
every module needs them. Sandstone must then assume every module can execute
imported code at compile time, so it tracks dependency objects as well as
interfaces. This disables interface-only cutoff on native builds as well as
Wasm builds.

The skeleton enables those extensions only in source files that need them.
Its native-only path splices live separately from the splice-free cross-target
path module. Existing projects should remove the two extensions from
`default-extensions` and add `LANGUAGE` pragmas where needed.
`TemplateHaskellQuotes` can remain enabled: quotations alone do not execute
imported code.

Actual splices still need to rebuild when imported implementations change,
even if their interfaces are identical. Ordinary modules can reuse unchanged
interfaces. Optimized builds may expose function bodies in interfaces;
`ob-run` disables those unfoldings for development, making more implementation
edits eligible for cutoff.

The backend also normalizes package file-list ordering. Otherwise filesystem
enumeration order can invalidate unchanged dependencies and modules that
execute code at compile time.

**Remaining limits:** browser execution is not yet validated.
GHC's Wasm interpreter can emit missing-extra-shared-lib warnings for libc++,
libc++abi and libdl even when the skeleton build succeeds;
Template Haskell that directly requires those shared-library symbols needs
separate validation. Keep treating this shell as experimental, particularly
for projects with additional system libraries or cross-built Custom packages.
