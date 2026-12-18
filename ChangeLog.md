# Revision history for obelisk

This project's release branch is `master`. This log is written from the perspective of the release branch: when changes hit `master`, they are considered released.

## Unreleased

* **Breaking:** the backend is served with WAI and Warp instead of Snap.
  Backend route handlers are WAI `Application`s. See the
  [migration guide](docs/migrating-to-v3.md).
  * `Obelisk.Backend`: `_backend_run` and `_backendConfig_runApplication`
    (was `_backendConfig_runSnap`) take `Application`s.
    `runWarpWithCommandLineArgs` replaces `runSnapWithCommandLineArgs`, and
    `warpSettingsFromCommandLine` and `defaultWarpSettings` replace
    `runSnapWithConfig`. `getPageName`, `getRouteWith` and
    `serveDefaultObeliskApp` work on a WAI `Request`.
  * The new `obelisk-asset-serve-wai` package replaces
    `obelisk-asset-serve-snap`. `obelisk-snap-extras` is removed.
  * The backend takes `--port`, `--address` and `--help`, and no longer
    Snap's other flags.
* **Breaking:** the skeleton's `backend`, `common` and `frontend` packages
  no longer list `ApplicativeDo`, `Arrows` and `BlockArguments` in
  `default-extensions`.
* The skeleton's frontend cross build no longer waits for the native
  frontend. Under the `js` or `wasm` flag, `backend` depends only on
  `frontend-js` or `frontend-wasm`, and imports `Frontend.Cross.Javascript`
  or `Frontend.Cross.Wasm`.
* `inputs.nix` builds every source and the package set, `inputs.pkgs`, for
  flake and non-flake use alike. `nix/overlays.nix` holds named nixpkgs
  overlays. `nix/module.nix` applies them to `inputs.pkgs` through
  nix-haskell's `overlays`.
* The `init` flake app is documented with its
  `git+https://github.com/obsidiansystems/obelisk?submodules=1` URL.
* CI uploads what a nix build made to the binary cache, also when the build
  fails or runs out of time.
* nix-haskell is bumped. Its
  [changelog](deps/nix-haskell/CHANGELOG.md) lists every change. These
  reach obelisk projects:
  * For a compiler the project supplies, the haskell.nix driver also copies
    the boot packages that the copied boot packages need, such as
    `template-haskell-lift`.
  * The ghc-wasm-meta module makes the bindist's `ghc --info` report the
    `ghc-internal` id of its own database, which cabal 3.18 checks.
  * `shell.withHoogle = false` takes effect in the haskell.nix driver.
    nixpkgs' hoogle builds the shell's index.
  * Pins: haskell.nix `e39eab3`, nixpkgs `7dcdd87` (nixos-26.05).
* GHCi TUI prototype...
* `ob --web` shows `ob`'s UI in a web page rather than the terminal: an Obelisk
  app whose backend is `ob` itself, running the GHCi sessions, and whose wasm
  frontend (`lib/ob/web`) only shows what it's sent over a websocket. Build the
  frontend with `lib/ob/web/build-frontend` first; `--web-assets` says where it
  is, if not in `dist-wasm/ob-web-frontend.jsexe`, and `--web-port` where to
  serve the page.
* `Obelisk.Frontend.runFrontendReplacing`: `runFrontend` for a page that may
  already be running the app, which is what a reload in an interactive wasm GHCi
  session amounts to -- the session lives in the page, so the page is never
  reloaded. It retires the previous run's network, skips hydration (a page load
  brings exactly one lot of server-rendered markup) and reuses the configs the
  first run read out of the document before `removeHTMLConfigs` removed them.
  `runFrontend` itself is unchanged, and a compiled frontend keeps using it.
  The skeleton's `frontend/app/Main.hs` gains a `reloadMain` that `ob` submits in
  place of `main`.
  * *Breaking change*: `runFrontendWithConfigsAndCurrentRoute` returns
    reflex-dom's `RunningApp` rather than `()`.
* `Obelisk.Backend.ghciBackendConfig` adapts a `BackendConfig` for a backend run
  from a repl: it takes the port as an argument (`0` for any free one), since a
  repl has no useful argv for `runWarpWithCommandLineArgs` to read, boots the
  page from a wasm GHCi browser-mode session instead of the compiled frontend,
  and reports readiness with the bound port (see below).
  * The skeleton's `Backend.hs` promotes `config` to a top-level definition and
    adds `runWith`, so a repl can start the server with parts of the config
    replaced. `run = runWith id`, so the compiled backend and `ob-run` behave
    exactly as before, and an application still carries no dev-only
    configuration.
* `Obelisk.Ghci`: how an app run from a GHCi session reports to whatever drives
  the session (`ob`), on stdout under a caller-chosen marker: ready, with
  details such as a port, or failed, with the exception.
* `scripts/ob-wasm` runs a command against the wasm cross toolchain, with the
  stub `liblibdl.so` its dynamic linker requires and a separate `--builddir` so
  that a wasm and a native `cabal` can run at the same time. The dev shell also
  now carries the `ws` npm package on `NODE_PATH`, which GHCi's browser mode
  needs.

## v2.0.0.0 - 2026-10-10

Obelisk v2.0.0.0 promotes `develop`, including the `next` rewrite, to the
`master` release branch. It is a breaking rewrite: v1 projects do not build
against v2 unchanged. See the [migration guide](docs/migrating-to-v2.md).
Projects that need the old stack should remain pinned to
[`v1.3.0.0`](https://github.com/obsidiansystems/obelisk/releases/tag/v1.3.0.0).

* **GHC 8.10 to 9.14.**
* **Frontend GHCJS to WASM.** WASM (`wasm32-unknown-wasi`) is the default
  frontend target. GHCJS stays available via `obelisk.frontend.target = "js"`.
* **Build system reflex-platform to nix-haskell.** Flakes are optional:
  `nix-shell` and `nix-build` work throughout. See "Nix module system" and
  "Two nix-haskell drivers" below.
* **`ob` CLI removed.** Shell scripts on the nix shell's `PATH` replace it.
  See "Development tools" below. Plain-cabal workflows are in `docs/cabal.md`.
* **Deployment model changed.** The managed `ob deploy` workflow
  (`init`/`push`/`test`) is removed. See "Deployment" below.
* **Mobile pipeline changed.** The native iOS/Android build pipeline is
  removed. CapacitorJS is the path to mobile apps. Reflex-Lynx is a research
  direction.

### Vanilla cabal builds

* Projects can now be built with plain `cabal build` / `cabal run` without any
  nix wrapper. The `ob` CLI tool is no longer required for development.
* `ob-run` development script uses `cabal run backend` directly with inotifywait
  for file watching, forwarding optimization flags to cross-compilation builds.
* `ob-repl` starts `cabal repl` with optimizations disabled for fast iteration.
* Custom Setup.hs hooks (`obelisk-setup`) handle cross-compilation of the
  frontend (WASM or GHCJS) and static asset generation transparently during
  a normal `cabal build`, with no nix involvement at build time.

### Nix module system

* New `nix/module.nix` module with declarative options:
  * `obelisk.static.path` / `obelisk.static.compress` / `obelisk.static.compressed`: static asset pipeline with cache-busting hashes, brotli + gzip compression
  * `obelisk.config.path`: project configuration; only `common/` and `frontend/` are bundled as public config, never `backend/`
  * `obelisk.driver`: select `"haskell-nix"` (default) or `"nixpkgs"`
  * `obelisk.frontend.target`: select `"js"` (GHCJS) or `"wasm"` (default) frontend compilation target
  * `obelisk.frontend.js.{package,optimization,optimized,compress,compressed}`: GHCJS pipeline with closure-compiler (ADVANCED mode by default)
  * `obelisk.frontend.wasm.{package,optimization,optimized,compress,compressed}`: WASM pipeline with wasm-opt + wasm-tools strip
* The frontend bundle pipeline runs nix-haskell's `js-optimize`, `wasm-optimize` and `wasm-jsffi`. The `obelisk.frontend.{js,wasm}.optimization.*` options set the top layer of the `closure-compiler` and `wasm-opt` settings, so a project can still state any field at any layer. `obelisk.frontend.js.optimization.extraFlags` adds to the declared flags, while a direct `closure-compiler.extraFlags` replaces them
* New `nix/lib.nix` with composable haskell.nix overrides: `buildTypeOverride`, `staticManifestOverride`, `frontendDataOverride`, `backendDataOverride`, and the `cleanSource` / `thunkSource` / `thunkSources` source helpers
* All overrides use `mkOptionalPackages` to safely skip absent packages in cross-compilation projects
* Dependency sources are declared as `inputs`. Obelisk keeps its own under `deps/` as shallow git submodules: `nix-haskell`, `reflex-dom` (upstream `reflex-frp/reflex-dom`, branch `develop`) and `style.hs`. nix-haskell carries `nixpkgs` and `ghc-wasm-meta` as nix-thunks and `haskell-nix` and `sandstone` as submodules under `pins/`
* Every nix entry file takes `inputs`, defaulting to `import ./inputs.nix`. That merges the inputs of `flake.lock`, when the file exists, with every directory or symlink under `deps/`, the latter winning. A packed nix-thunk resolves to its source. A symlink to a git checkout is fetched with submodules. The flake commands pass the flake's inputs instead, and `inputs.<name>` in `project.nix` wins over both. The resolved set is `config.inputs`
* The skeleton's `deps/` carries `obelisk` plus the symlinks `nix-haskell`, `nixpkgs` and `reflex-dom` into it, so a scaffold resolves every input without a `flake.lock`. Its `.gitignore` ignores `flake.lock`
* `nix/libs/prelude` re-exports nix-haskell's prelude (`recurse-for-derivations`, `link-farm-entries`), which the release matrices use
* The bumped nix-haskell adds experimental fine-grained builds, `fine-grained.enable = true` in `project.nix`: one derivation per module through sandstone, on a Nix with dynamic derivations. It also adds `packages.<name>.previousIntermediates`. `.nix/`, where `fine-grained.run` keeps its store, is gitignored
* `source-repository-packages` takes a packed nix-thunk directly (no `obeliskLib.thunkSource` wrapper), and a `subdir` list, so a multi-package repository needs one entry rather than one per package
* Project sources are filtered through the `.gitignore` they carry before being copied into the nix store (`clean-src`), so `dist-newstyle`, `result` and `.git` no longer land in every derivation that names the project source, or force a rehash after each build
* Default compiler: each driver's own, GHC 9.14 for haskell.nix and GHC 9.12 for nixpkgs. Set `compiler.name` to change both drivers, or `<driver>.compiler.name` to change one
* `nix/assets.nix` asset compression pipeline with brotli (quality 11) + gzip via `mkAssets` / `unionEncodings`

### Two nix-haskell drivers

* Projects build through either of nix-haskell's drivers: `haskell-nix` (the
  default) or `nixpkgs` (the Haskell infrastructure of nixpkgs), selected by
  the new `obelisk.driver` option. The nixpkgs driver builds no wasm GHC of
  its own. It reaches the wasm target through a ghc-wasm-meta bindist, which
  the skeleton imports for it, and `obelisk.frontend.target` still defaults
  to `"js"` under it.
* The project result is per-driver: `{ haskell-nix, nixpkgs, config, pkgs,
  serverModule }`, with `exe`, `serverExe`, `containerImage`, `server` and
  `shell` under each driver namespace: `nix-build -A haskell-nix.serverExe.wasm`,
  `nix-build -A nixpkgs.serverExe.js`, `nix-shell -A haskell-nix`. The raw
  package set moved from `.nixpkgs` (now the driver namespace) to `.pkgs`.
* `lib/` is a nix-haskell project of its own, and its test suites build.
  `lib/release.nix` builds every library with both drivers for the build
  platform and each cross target (`build.<driver>.<platform>.<package>`),
  runs the style checks (`checks`) and the test suites (`tests`).
* `skeleton/release.nix` is a matrix of driver, wasm-meta and frontend
  target, with a leaf for each of `serverExe`, `containerImage`, `shell` and
  `shell-build`. `shell-build` builds the skeleton with plain cabal inside
  the project's shell.
* The top `release.nix` combines both under `lib` and `skeleton`, plus an
  `all` aggregate (the flake's `packages.<system>.release`):
  `nix-build release.nix -A all`, `-A lib.checks`, `-A lib.tests`,
  `-A skeleton.serverExe.haskell-nix.wasm`. The skeleton flake exposes its
  own matrix as `packages.<system>.release`.
* The skeleton flake exposes the project directly as
  `legacyPackages.<system>`, so `nix build .#haskell-nix.serverExe.wasm`
  works without a `default` segment.
* The `nix/lib.nix` overrides are per-driver attrsets
  (`buildTypeOverride.haskell-nix`, `staticManifestOverride.nixpkgs`, ...);
  the `overrides` list in `project.nix` is now `haskell-nix.overrides`, and
  per-package flags/patches/hooks are driver-neutral options
  (`packages.<name>.*`, scoped per driver via `nixpkgs.packages.<name>.*`).
* nix-haskell's `reflex-platform` pin is gone; obelisk no longer exposes a
  `reflex-platform` flake input.

### WASM frontend

* Complete wasm32-wasi frontend compilation target producing a `frontend.jsexe` directory the backend serves unchanged
* Browser bootstrap shim (`lib/setup/data/shim.js`, served as `all.js`) using async IIFE with dynamic `import()`, resolving assets relative to script URL
* The shim compiles `frontend.wasm` while it downloads (`WebAssembly.instantiateStreaming`) and accepts runtime overrides (WASI argv/env, stdout/stderr sinks) via a `globalThis.__obelisk_wasm` object
* The backend emits a `<link rel="preload" as="fetch">` hint for `frontend.wasm` on WASM deployments (detected from the compiled frontend assets at startup)
* Vendored `@bjorn3/browser_wasi_shim` for WASI browser support
* `wasm-opt` optimization and `wasm-tools strip` for production builds
* GHC JSFFI extraction via `post-link.mjs`
* The wasm Setup hook finds the cross toolchain under either target prefix: `wasm32-unknown-wasi`, which haskell.nix builds, and `wasm32-wasi`, which a ghc-wasm-meta bindist carries. A cabal build of the wasm frontend therefore works under both

### obelisk-setup

* New `obelisk-setup` package with reusable Setup.hs hooks:
  * `Obelisk.Setup.Backend`: symlinks frontend assets into backend data dir
  * `Obelisk.Setup.Frontend.Js`: GHCJS cross-compilation with optimization forwarding
  * `Obelisk.Setup.Frontend.Wasm`: WASM cross-compilation with jsexe assembly, JSFFI extraction, optional wasm-opt/wasm-tools
  * `Obelisk.Setup.Static`: static manifest generation via `obelisk-asset-manifest-generate`
  * `Obelisk.Setup.Utils`: shared utilities (project root discovery, symlinks, cabal-level optimization flags)

### Static asset generation

* Replace hackage overlay approach with `obelisk-generated-static` / `obelisk-generated-static-custom` package pair:
  * `obelisk-generated-static` (`build-type: Simple`) builds on all platforms including JS/WASM
  * `obelisk-generated-static-custom` (`build-type: Custom`) runs Setup.hs to generate `Obelisk.Generated.Static` module, `buildable: False` on JS/WASM
* `obelisk-asset-manifest-generate --module-only` generates only the Haskell module without overwriting the `.cabal` file
* Fix GHC 9.14 `Symbol` name resolution (`GHC.Types.Symbol` vs `GHC.Internal.Types.Symbol`)

### Backend

* Add `_backendConfig_frontendGhcjsAssets` field to `BackendConfig` for separate frontend asset paths
* The `GhcjsWidgets` in `_backendConfig_ghcjsWidgets` now receive a `GhcjsAppUrls` record (all.js URL plus optional `frontend.wasm` URL) instead of a bare all.js URL; `defaultGhcjsWidgets` additionally preloads `frontend.wasm` on WASM builds (new `preloadWasm` and `renderFrontendWasmPath` exports)

### Development tools

* `ob-run`: watch-and-rebuild development server with inotifywait, forwards optimization level to cross-builds via `OBELISK_CROSS_CABAL_ARGS`, proper cleanup of all child processes on exit. v1's interpreted in-process reload (ghcid + jsaddle-warp) is not restored yet and is the flagship follow-up. See `docs/migrating-to-v2.md`
* `ob-repl`: optimizations-disabled REPL, defaults to loading backend + common + frontend
* `ob-watch`: ghcid over the same `cabal repl`, type errors on every save, no server, no cross builds
* `ob-hoogle`: local Hoogle documentation server with start/stop/restart, automatic cleanup on shell exit
* `ob-init`: scaffolds a project from the skeleton (read from `$OBELISK_SKELETON`). It pins `deps/obelisk` as a git submodule at the revision scaffolded from. `--link` symlinks it to the local obelisk source instead (`$OBELISK_SRC`, the working tree the nix shell was entered from). Also a flake app: `nix run "git+https://github.com/obsidiansystems/obelisk?submodules=1"#init -- my-app`
* `ob-deploy`: builds a NixOS configuration's system closure, copies it to a host over SSH and switches to it

### Deployment

* `nix/server.nix`: NixOS module (`services.obelisk`) with nginx reverse proxy (WebSocket support), ACME/HTTPS, systemd service, firewall rules, domain redirects
* `mkServerExe`: assembles flat deployment directory (backend binary + compressed assets)
* `mkContainerImage`: OCI container image via `dockerTools.buildLayeredImage` for podman/docker

### Project skeleton

* `skeleton/`: minimal obelisk project template with complete directory structure:
  * backend, frontend, common, static packages
  * frontend-js and frontend-wasm cross-compilation wrappers
  * `project.nix` with `source-repository-packages` from obelisk, cross-platform shell (ghcjs + wasi32), hoogle
  * `cabal.project` with arch conditionals excluding native-only packages from cross-builds

### Libraries and style

* `lib/` follows the shared Obsidian Haskell style from the `deps/style.hs` submodule. `lib/fourmolu.yaml` and `lib/.hlint.yaml` symlink into it and run as Nix shebang scripts. CI checks both through `nix-build release.nix -A lib.checks`
* Every LANGUAGE pragma moved into a `common` stanza per cabal file, which needs `cabal-version: 2.2` and SPDX license names
* Twelve `decodeUtf8` calls became `decodeUtf8Lenient`: a malformed URL or config file now yields replacement characters where it threw
* GHC 8.6 and 8.8 are dropped, because post-qualified imports need `ImportQualifiedPost`. The plain-cabal GHC 8.10–9.14 CI matrix is currently disabled
* `.github/workflows/haskell.yml` runs the shared formatting and lint checks. `.github/workflows/nix.yml` builds the library and skeleton matrix from `release.nix -A attr-paths`, including library tests and plain-cabal shell builds; push jobs also upload signed build closures to the binary cache

### Other

* `flake.nix` exposing lib and docs packages
* Generated module option documentation (`nix/docs.nix`)
* Broadened CPP guards from `ghcjs_HOST_OS` to `defined(ghcjs_HOST_OS) || defined(wasm32_HOST_ARCH)` throughout frontend code

### Changes carried forward from pre-v2 develop

* [#1038](https://github.com/obsidiansystems/obelisk/pull/1038): `Obelisk.Route`: Add `pathQueryEncoder` and `generalizeIdentity`
* [#1099](https://github.com/obsidiansystems/obelisk/pull/1099): `Obelisk.Route`: Add `pairRoute` and deprecate `subPairRoute` and `subPairRoute_`
* [#1131](https://github.com/obsidiansystems/obelisk/pull/1131): Add `MonadException` instance to `ConfigsT`
* Historical deployment changes on develop included support for deployment information repository sub-directories ([#1071](https://github.com/obsidiansystems/obelisk/pull/1071)) and deleting extraneous config files during deploy ([#1086](https://github.com/obsidiansystems/obelisk/pull/1086)). They applied to the managed `ob deploy` workflow, which is removed in v2

## v1.3.0.0
* [#1047](https://github.com/obsidiansystems/obelisk/pull/1047): Update default ios sdk to 15
* [#1048](https://github.com/obsidiansystems/obelisk/pull/1048): Expose ghcIosAarch64 to projects
* [#1046](https://github.com/obsidiansystems/obelisk/pull/1046): Add support for aarch64-darwin and aarch64-linux (see [supported platforms](https://github.com/reflex-frp/reflex-platform/blob/release/1.2.0.0/docs/platform-support.md)).

## v1.2.0.0

* [#1025](https://github.com/obsidiansystems/obelisk/pull/1025): Add `-c/--config` option to `ob repl`
* [#1035](https://github.com/obsidiansystems/obelisk/pull/1035): During deployment, chown configs after copying them to the server
* [#1040](https://github.com/obsidiansystems/obelisk/pull/1040): Batch hashing of static assets
* Update reflex-platform to [1.1.2.0](https://github.com/reflex-frp/reflex-platform/releases/tag/v1.1.2.0)

## v1.1.1.0 - 2023-08-01

* Update reflex-platform to 1.1.0.0

## v1.1.0.0 - 2023-05-24

* Update reflex-platform to version 1.0.1.0 with GHC 8.10 and updated nixpkgs
  * Make GHC 8.10 the default. To continue using GHC 8.6.5, set the `__useNewerCompiler` flag in default.nix to `false`.
* Documentation
  * [#913](https://github.com/obsidiansystems/obelisk/pull/913): Add haddocks to `Obelisk.Command.Deploy`
  * [#919](https://github.com/obsidiansystems/obelisk/pull/919): Document useful command for testing Obelisk branches to CONTRIBUTING.md
  * [#931](https://github.com/obsidiansystems/obelisk/pull/931): For `ob deploy init`, command-line option `--check-known-host` corrected in readme, caveat added for multiple matching host-keypairs.
* building
  * [#1004](https://github.com/obsidiansystems/obelisk/pull/1004): Fix closure compiler sometimes crashing. Similar to #956, but for when it tries to report errors. (see: [closure-compiler#3720](https://github.com/google/closure-compiler/issues/3720))
  * [#956](https://github.com/obsidiansystems/obelisk/pull/956): Squelch closure-compiler warnings. They are not very helpful and can cause issues (see: [closure-compiler#3720](https://github.com/google/closure-compiler/issues/3720))
* nix
  * [#889](https://github.com/obsidiansystems/obelisk/pull/889): Remove override of `acme` module that pinned it to the version in `nixpkgs-20.03`. This is used for automatic https certificate provisioning.
  * [#968](https://github.com/obsidiansystems/obelisk/pull/968): Expose parts of the server derivation as subattributes. For example, the un-assetified frontend can be built alone with `nix-build -A exe.frontend`.
* CLI
  * [#784](https://github.com/obsidiansystems/obelisk/pull/784): Hint for users to take advantage of `ob shell --no-interpret` option for thunks
  * [#870](https://github.com/obsidiansystems/obelisk/pull/870): Host redirection added to `ob deploy`. Readme updated with tutorial for new functionality.
  * [#916](https://github.com/obsidiansystems/obelisk/pull/916): Add `check-known-hosts` option in `ob deploy init`.
  * [#931](https://github.com/obsidiansystems/obelisk/pull/931): Fix bug in `ob deploy init` where `ssh-keygen` was not found in nix store.
  * [#934](https://github.com/obsidiansystems/obelisk/pull/934), [#936](https://github.com/obsidiansystems/obelisk/pull/936): obelisk now always uses absolute paths when generating `.ghci` files for REPL and IDE support. This is a **BREAKING** change for some old tools that could not handle absolute paths properly. However, due to the behavior of cross-volume relative paths on certain platforms, such as modern MacOS, we cannot guarantee proper operation of obelisk with relative paths.
  * [#948](https://github.com/obsidiansystems/obelisk/pull/948): Obelisk now always invokes `bash` instead of the system-wide shell when it can. Some sub-programs, like `ghcid`, will still use the system-wide shell, which can cause subtle problems due to impurities.
  * [#949](https://github.com/obsidiansystems/obelisk/pull/949): Obelisk now configures its output and error streams to transliterate unsupported characters to a known-good replacement character.
  * [#951](https://github.com/obsidiansystems/obelisk/pull/951): Add `ob run --port` which allows the user to override the port on which the app is served, rather than always using the port configured in the route. This is compatible with the use of reverse proxies that do their own TLS termination, e.g. `ngrok`.
  * [#974](https://github.com/obsidiansystems/obelisk/pull/974): Fail `ob run` when invalid fields are present in `default-extensions`/`default-language`, or when Cabal files are otherwise invalid.
* obelisk-route
  * [#915](https://github.com/obsidiansystems/obelisk/pull/915): Add `routeLinkAttr` to `Obelisk.Route.Frontend`. This allows the creation of route links with additional, user-specified DOM attributes.
  * [#918](https://github.com/obsidiansystems/obelisk/pull/918): Add GHC 8.10.7 support for `obelisk-route`.
  * [#952](https://github.com/obsidiansystems/obelisk/pull/952): Add a `Semigroupoid` instance for the `Encoder` type, compatible with its existing `Category` instance.
  * [#957](https://github.com/obsidiansystems/obelisk/pull/957): `ob deploy` will now detect when the target machine needs to be rebooted after deployment, and automatically do so. This is necessary, for example, when the kernel has been updated.
* Javascript FFI
  * [#844](https://github.com/obsidiansystems/obelisk/pull/844): Jsaddle FFI example extended in skeleton (example project which is installed by `ob init`). Note the remark on minifier renaming in `skeleton/static/lib.js`
  * [#903](https://github.com/obsidiansystems/obelisk/pull/903): Added support for `externs.js`, a file which allows users to specify JavaScript identifiers which should be avoided by Closure Compiler during its minification step. See the [FAQ](FAQ.md#names-of-some-variables-in-all.js-(produced-by-ghcjs)-collide-with-already-existing-static-JS-files-in-my-project).
* Static Assets
  * [#922](https://github.com/obsidiansystems/obelisk/pull/922): Serve `.wasm` files with the correct MIME type.
  * [#930](https://github.com/obsidiansystems/obelisk/pull/930): Add an error to `ob run` when `static` is called with a path to a file that doesn't exist
  * [#940](https://github.com/obsidiansystems/obelisk/pull/940): Automatically restart the server when configuration is updated via `ob deploy push`.
  * [#959](https://github.com/obsidiansystems/obelisk/pull/959): Add an error to `ob run` when `staticFilePath` is called with a path to a file that doesn't exist
  * [#1011](https://github.com/obsidiansystems/obelisk/pull/1011): Update default iOS SDK to 15.0
  * [#835](https://github.com/obsidiansystems/obelisk/pull/835): Rebuild static assets in fewer circumstances:
    * Watch `frontend`, `backend`, `common`, and `static` instead of the project root to avoid spurious rebuilds when other files change
    * Don't call `nix show-derivation` to decide whether to rebuild since it seems to do about as much work as a no-op nix-build
    * Add a debug message indicating which file changes triggered the static file rebuild

## v1.0.0.0 - 2022-01-04

* Update reflex-platform to v0.9.2.0
  * This updated reflex-dom-core to [0.7](https://github.com/reflex-frp/reflex-dom/releases/tag/reflex-dom-core-0.7.0.0), which removes the `js` type parameter from `Prerender` (i.e., `Prerender js t m` becomes `Prerender t m`) and removes `HasJS` and `HasJSContext`. This resulted in changes to the following Obelisk modules:
    * `Obelisk.Configs`: `HasJSContext` and `HasJS` are no longer derived.
    * `Obelisk.Frontend`: `ObeliskWidget js t route m` no longer has the `js` type parameter. It is now `ObeliskWidget t route m`.
    * `Obelisk.Route.Frontend`: There are no longer `HasJSContext` or `HasJS` instances for `RoutedT`, `SetRouteT`, `RouteToUrlT`.
    * Various functions that were constrained to `Prerender js t m` have been updated to with the constraint `Prerender t m`.

## v0.9.4.0 - 2021-12-30

* Update reflex-platform to v0.9.0.0

## v0.9.3.0 - 2021-12-30

* Update reflex-platform to v0.8.0.3

## v0.9.2.1 - 2021-12-28

* Update reflex-platform to v0.7.2.0

## v0.9.2.0 - 2021-12-28

* Update reflex-platform to v0.7.1.0
* Fix bug [#790](https://github.com/obsidiansystems/obelisk/issues/790) which prevented CSS file loading on ios
* Use TemplateHaskell to determine asset file paths
  * Migration: All uses of `static @"some/path"` become `$(static "some/path")`. Instead of requiring `TypeApplications` and `DataKinds`, modules calling `static` must now enable `TemplateHaskell`.
  * Deprecation: Deprecate static asset modules generated via 'obelisk-asset-manifest-generate' in favor of modules generated via 'obelisk-asset-th-generate'. The new executable takes the same arguments as the old and should be a drop-in replacement. To preserve the old behavior, set `__deprecated.useObeliskAssetManifestGenerate = true;` in your obelisk project configuration.
  * Feature: Files added to the static directory while `ob run` is active no longer require `ob run` to be restarted
* Feature: When `staticFiles` is a derivation, as opposed to a regular directory, produce a symlink to the result of that derivation at `static.out` and have `ob run` serve static assets from that symlink. This makes it possible for the static asset derivation to be rebuilt and the new results served without restarting `ob run`.
* Feature: Rebuild static asset derivations while `ob run` is active as long as the change to the derivation is within the project folder. `ob run` now displays a message ("Static assets rebuilt and symlinked to static.out") whenever static assets have been rebuilt and the new static assets are being served.
* Feature: Add `staticFilePath` to `Obelisk.Generated.Static`. Like `static`, this uses TH to generate a reference to a file. Unlike `static`, this `staticFilePath` generates a path on the filesystem instead of URL path.
* Docs: Added [documentation](lib/route/docs/introduction.md) for obelisk-routes.

## v0.9.1.0

* [#801](https://github.com/obsidiansystems/obelisk/pull/801): Remove errors and warning for local packages without a library component
* [#812](https://github.com/obsidiansystems/obelisk/pull/812): Add support for `NoImplicitPrelude` and other extensions disabled via `No`
* Pinned version bumps:
  * reflex-platform [0.7.0.0](https://github.com/reflex-frp/reflex-platform/releases/tag/v0.7.0.0)
  * hnix 0.8.0
* [#787](https://github.com/obsidiansystems/obelisk/pull/787): Set `immutable` cache control directive when serving content-addressed static assets
* Use iOS SDK 13.2


## v0.9.0.1

* ([#810](https://github.com/obsidiansystems/obelisk/pull/810)) Fix loading of `all.js` in fully compiled web apps.

## v0.9.0.0

* **(Breaking change)** Backport nixpkgs upgrades to ACME/Let's Encrypt handling so that HTTPS deployments continue to work flawlessly. If your deployment is having trouble renewing [Let's Encrypt](https://letsencrypt.org/) certificates, upgrade to this version.
  * **IMPORTANT:** In order to use [Let's Encrypt](https://letsencrypt.org/) you must now accept their [terms of service](https://letsencrypt.org/repository/). To do that, add `terms.security.acme.acceptTerms = true;` to the `import ./.obelisk/impl {` section in your `default.nix`. The new skeleton application may serve as an [example](https://github.com/obsidiansystems/obelisk/blob/4759342ab3570888c027d4c58cb5694cb832d624/skeleton/default.nix#L13).
* Update reflex-platform dependency to v0.6.0.0
* ([#715](https://github.com/obsidiansystems/obelisk/pull/715)) In `Obelisk.Route` deprecate `isoEncoder` and `prismEncoder` in favor of more precisely named `viewEncoder` and `reviewEncoder` (respectively) and improve documentation regarding contravariance of `reviewEncoder`.
* ([#739](https://github.com/obsidiansystems/obelisk/pull/739)) Improve `ob shell` by allowing commands to be passed verbatim after a `--` argument. For example, `ob shell 'run command'` can now be written `ob shell -- run command`.
* ([#735](https://github.com/obsidiansystems/obelisk/pull/735)) Fix regression causing custom `Prelude`s to break `ob run`/`ob watch`/`ob repl`.
* ([#737](https://github.com/obsidiansystems/obelisk/pull/737)) Fix bug causing custom `Prelude`s to break `ob profile`.
* ([#752](https://github.com/obsidiansystems/obelisk/pull/752)) Fix the `ob` command-line tool to return non-zero exit code when underlying processes fail.
* ([#742](https://github.com/obsidiansystems/obelisk/pull/742), [#57](https://github.com/obsidiansystems/obelisk/pull/57), [#406](https://github.com/obsidiansystems/obelisk/pull/406)) Enable `-dedupe` and `-DGHCJS_BROWSER` in GHCJS builds to make JavaScript output considerably smaller leading to faster load/parse times and faster build times.
  * **Migration:** New Obelisk projects will automatically benefit from this change, but existing projects need to apply a change similar to [this one](https://github.com/obsidiansystems/obelisk/blob/371cb3302085601c5ec73e9574d51c8b95e3e493/skeleton/frontend/frontend.cabal#L32-L34).
* ([#742](https://github.com/obsidiansystems/obelisk/pull/742)) Update `reflex-platform` which includes:
    * A new version of GHCJS where `-dedupe` is fixed.

## v0.8.0.0

* ([#674](https://github.com/obsidiansystems/obelisk/pull/674), [#711](https://github.com/obsidiansystems/obelisk/pull/711)) Introduce a new thunk format to support accessing the thunk's source directly when packed. When packed, thunks have an additional file called `thunk.nix` and `default.nix` is now a thin wrapper around that.
* ([#665](https://github.com/obsidiansystems/obelisk/pull/665)) Add `--interpret` and `--no-interpret` options to `ob run`/`ob watch`/`ob repl`/`ob shell`. These options allow you to pick which paths will be pre-compiled by `nix` when entering the shell/session and which won't. For example `ob run --no-interpret dep` will ensure that any dependencies found in `./dep` will be built by `nix` before loading the rest of the project into the `ghci` session. The same configuration for `ob shell` will ensure that those packages are built and available in the `ghc` package database inside the shell.

  **NOTE:** `ob shell`'s default behavior is now different. By default it now behaves like `ob run`/`ob watch`/`ob repl` in that it does *not* pre-build any packages whose `.cabal` or `package.yaml` files are found in the project. To regain the previous behavior, use `ob shell --no-interpret . --interpret backend --interpret common --interpret frontend` from the project root.
* ([#695](https://github.com/obsidiansystems/obelisk/pull/695)) `ob deploy init` now requires that your obelisk project be a clean `git` checkout with pushed changes. It has always required that your obelisk project be a `git` repository, but it did not require that your local changes be committed and pushed. This new requirement is added to ensure users don't accidentally create a deployment pointing to an old version of the project.
* ([#705](https://github.com/obsidiansystems/obelisk/pull/705)) Add `Obelisk.Route.packTextEncoder` and generalize `Obelisk.Route.unpackTextEncoder` over any `Data.Text.Lens.IsText`.
* ([#712](https://github.com/obsidiansystems/obelisk/pull/712)) Update [`reflex-platform`](https://github.com/reflex-frp/reflex-platform) to version 0.5.3.0.
* ([#700](https://github.com/obsidiansystems/obelisk/pull/700)) Ensure `ob init` uses the thunk format of the target obelisk rather than the one currently running the init command. If a user had installed a version of obelisk with a new thunk format, a newly initialized skeleton of an older version would not be able to unpack its own `.obelisk/impl`.
* ([#693](https://github.com/obsidiansystems/obelisk/pull/693)) Fix a bug where some packages in `.attr-cache` directories would be incorrectly picked up and used instead of the correct ones when using `ob run`/`ob watch`/`ob repl`.
* ([#709](https://github.com/obsidiansystems/obelisk/pull/709)) Fix a bug in obelisk's preprocessor causing it to incorrectly skip files in some circumstances.
* ([#663](https://github.com/obsidiansystems/obelisk/pull/663)) Add **experimental** support for [`ghcide`](https://github.com/digital-asset/ghcide). See the README for more information.
* ([#714](https://github.com/obsidiansystems/obelisk/pull/714)) Miscellaneous improvements to CLI help and logging.

## v0.7.0.1

* Fix the version number for `ob` the command-line tool. ([#679](https://github.com/obsidiansystems/obelisk/pull/679))

## v0.7.0.0

* Fully support HTTP [Range](https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Range) requests on static assets to support Safari. ([#664](https://github.com/obsidiansystems/obelisk/pull/664))
* Support non-EC2 deployments. ([#658](https://github.com/obsidiansystems/obelisk/pull/658))
* Fix `ob deploy test android` to work. ([#645](https://github.com/obsidiansystems/obelisk/pull/645))
* Fix vulnerability where Android deployments would leave signing keys in the nix store which is world readable. ([#645](https://github.com/obsidiansystems/obelisk/pull/645)) (Thanks to [kmicklas](https://github.com/kmicklas) for the report.)
* Add `Obelisk.Backend.runBackendWith` to allow several customizations. ([#668](https://github.com/obsidiansystems/obelisk/pull/668), [#644](https://github.com/obsidiansystems/obelisk/pull/644))
* Add `ob profile` command to run Obelisk projects with profiling. `ob profile` works like `ob run`, but instead of using `ghci`, it builds an executable that is built with profiling enabled. ([#654](https://github.com/obsidiansystems/obelisk/pull/654))
* Obelisk's `default.nix` now exposes `mkAssets` function which is used to construct the assets served by an Obelisk application. ([#651](https://github.com/obsidiansystems/obelisk/pull/651))
* Bump reflex-platform to v0.5.2.0. ([#671](https://github.com/obsidiansystems/obelisk/pull/671))

## v0.6.0.0 - 2020-02-21

* Fix a bug in `Obelisk.Route.Frontend` where `routeLink`, `routeLinkDynAttr`, and `dynRouteLink` would not behave exactly like `<a href="...">` when run by JavaScript. These functions now scroll to the top of the page when the link is clicked. ([#540](https://github.com/obsidiansystems/obelisk/pull/540))
* Fix a bug in `ob run`/`ob watch`/`ob repl` where nested Obelisk projects would also be loaded into the session. These are now ignored. ([#652](https://github.com/obsidiansystems/obelisk/pull/652))
* Improve behavior of `ob run`/`ob watch`/`ob repl` when multiple packages with the same name are encountered. Obelisk now issues a warning and tells you which one it will use. ([#653](https://github.com/obsidiansystems/obelisk/pull/653))
* Removed `Obelisk.Backend.mkRouteToUrl` since it is easily written in terms of `Obelisk.Route.renderObeliskRoute`:

      mkRouteToUrl validFullEncoder (k :/ v) = renderObeliskRoute validFullEncoder (FullRoute_Frontend (ObeliskRoute_App k) :/ v)

* Add `Obelisk.Backend.renderAllJsPath` to expose URL path to `ghcjs/all.js`. ([#545](https://github.com/obsidiansystems/obelisk/pull/545))
* Add argument to `serveDefaultObeliskApp`, `serveObeliskApp`, and `serveGhcjsApp` to take the path to `all.js` instead of hard-coding it. ([#545](https://github.com/obsidiansystems/obelisk/pull/545))

## v0.5.0.0 - 2020-02-07

* Add `Obelisk.Route.(?/)`, a convenience function for constructing routes nested in `Maybe`. ([#457](https://github.com/obsidiansystems/obelisk/pull/457))
* Add local unpacked packages to the `ob run`, `ob watch`, and `ob repl` sessions. Any `.cabal` or hpack package inside the current obelisk project will be loaded into the session. For `ob run`/`ob watch` this means the session will automatically reload when you save a source file in any of those packages. For `ob repl` it means that `:r` will reload changes to any of those packages. There are some edge cases where this integration is still rough. Report any issues you encounter. ([#489](https://github.com/obsidiansystems/obelisk/pull/489))
* Add `ob hoogle` command to start a local [Hoogle](https://hoogle.haskell.org/) server for the project. ([#628](https://github.com/obsidiansystems/obelisk/pull/628))
* `ob thunk pack` will now attempt to automatically detect if the thunk is a private or public repo. To avoid this detection, specify `--private` or `--public` manually. ([#607](https://github.com/obsidiansystems/obelisk/pull/607))
* Fix a bug in the plain git thunk loader for thunks marked as 'private' when the revision is not in the default branch. ([#648](https://github.com/obsidiansystems/obelisk/pull/648))
* Improve handling of runtime nix dependencies. This may fix some issues encountered particularly by users on systems other than NixOS.

## v0.4.0.0 - 2020-01-10

* Bump reflex-platform which, notably, bumps nixpkgs to 19.09. ([#585](https://github.com/obsidiansystems/obelisk/pull/585))
* Add new thunk loader for Git repositories that supports `file://` Git remotes and supports private repositories via `builtins.fetchGit` for private repositories (when the `git.json` file specifies `"private": true`). ([#594](https://github.com/obsidiansystems/obelisk/pull/594))
* Add a new thunk loader for GitHub repositories that uses `builtins.fetchTarball` for public repositories to increase loader performance and uses `fetchFromGitHub` for private repositories (when the `github.json` file specifies `"private": true`). Note that `fetchFromGitHub` requires some Nix configuration for the Nix builder to access the repository. If `ob thunk pack` fails in this case, use `-v` to see Nix's helpful message. ([#594](https://github.com/obsidiansystems/obelisk/pull/594))
* Add `--public`/`--private` options to `ob thunk pack` to specify if a repository should be treated as a public or private. ([#594](https://github.com/obsidiansystems/obelisk/pull/594))
* Improve error messaging when a dependency doesn't have the expected `.cabal` or `package.yaml` file. ([#597](https://github.com/obsidiansystems/obelisk/pull/597))
* Improve the skeleton in small ways. ([#593](https://github.com/obsidiansystems/obelisk/pull/593), [#589](https://github.com/obsidiansystems/obelisk/pull/589))
* Fix `ob` commands to again support running from any subdirectory of an obelisk project ([#591](https://github.com/obsidiansystems/obelisk/pull/591))
* Add `reflex-platform-func` argument to Obelisk's `default.nix`. It defaults to its prior behavior of using the reflex-platform in in `dep`. ([#612](https://github.com/obsidiansystems/obelisk/pull/612))

## v0.3.0.0 - 2019-12-20

* Change the structure of Obelisk routes to use a designated
  `FullRoute` type. This combines frontend and backend routes into one
  structure. This is a **breaking** change which requires Obelisk apps
  to take specific migrations. They are:
    * Rewrite the implementation of `_backend_routeEncoder` in
      `Backend` to use `mkFullRouteEncoder` instead of
      `handleEncoder`. Specifically, the backend and frontend cases of
      the top-level `pathComponentEncoder` become the second and third
      arguments of `mkFullRouteEncoder` respectively, while the
      missing route becomes the first argument. An example of how to
      do this is available in [a reflex-examples
      commit](https://github.com/reflex-frp/reflex-examples/commits/28f566c3e7dc615578dc74297b7c620c1f13683e).
    * Replace type constructions of `InL` with `FullRoute_Backend` and
      `InR` with `FullRoute_Frontend`.
* Generalised `pathSegmentEncoder`, added `pathFieldEncoder`.
* Added some `Prism`s to the encoder library for manipulating `DSum`s.
* Add `ob doc` command, which lists paths to haddock documentation for specified packages.
* Bump reflex-platform so that obelisk now uses GHC 8.6.5 and the nixos-19.03 nixpkgs set.
* Add support in `obelisk-route` for single parameters in URL paths.
* Bump reflex-platform so that obelisk now uses reflex-dom 0.5.2.0.
* Use a `--pure` nix shell in `ob run` for parity with `ob repl` and more resilience against "works on my machine".
* Pin usages of `<nixpkgs>` in obelisk thunks, etc. to the nixpkgs used by the project's obelisk impl.
* Backport ACMEv2 support in obelisk server to regain LetsEncrypt account creation.
* Enable HTTPS in `ob run`.
* `ob run` now handles `ghci` errors better, and includes a custom `ghcid`
  version. As a result, you no longer need to have ghcid installed to
  use `ob run`, as we provide one for you.
* `ob` commands now complain less on systems with umasks other than `0022`.
* Ignore package environment files in `ob run` and `ob repl`.
* Add `Obelisk.Route.Frontend.routeLinkDynAttr`.

## v0.2.0.0 - 2019-8-17

* Configs become ByteStrings.
* FrontendConfigsT has been changed into ConfigsT and configs are made available via getConfig/getConfigs
  * The frontend will still only have access to configs that are placed in config/frontend and config/common, while the backend has access to the entire contents of the config directory via `Obelisk.ExecutableConfig.Lookup.getConfigs`.
* The backend no longer runs in BackendConfigsT.
* Add tabulation package. See Data.Tabulation for details.
* Add encoders for `DMap`, `HasFields` (cf. Data.Tabulation), and JSON.
* Use IP address for nginx proxy pass instead of localhost

## v0.1.1.0 - 2019-05-17

* Fix crashes of Android apps on 32-bit ARM devices.
* Provide a way to indicate acceptance of the Android SDK license by passing `config.android_sdk.accept_license = true;` in the arguments to the import of `.obelisk/impl` in the project's `default.nix`.
* Add `COMPLETE` pragma to `(:/)`. Using this pattern synonym should no longer generate spurious warnings about non-exhaustive pattern matching.
* Make asset path hashing strict (see `Obelisk.Asset.Gather`)
* Add the `ob shell` command to enter a nix shell for an obelisk project
* Allow skeleton's obelisk to be overridden. This changes the skeleton's default.nix interface: the arguments that it used to take are now part of the new "obelisk" argument.
* Removed `MonadIO` from `ObeliskWidget` to prevent accidental IO during prerendering. If you need to do IO in a widget it should be on the right hand side of a `prerender`.
* Significantly changed the interface to the "executable config" packages. `obelisk-executable-config-lookup` is a new internal package which looks up all configs in a platform-specific way. `obelisk-executable-frontend` and `obelisk-executable-backend` provide MTL-style monad classes (`HasFrontendConfigs` and `HasBackendConfigs`) which the frontend and backend, respectively, can use to look up configs. This replaces the old `get` function which ran in `IO`.
* Add a flag to force thunk packing even if there are unpushed changes in the unpacked thunk.


## v0.1.0.0 - 2019-03-29

* Use reflex-dom's `HydrationDomBuilder` to "hydrate" statically rendered DOM served by the Obelisk backend (rather than re-creating DOM and replacing it all).
* Add `HasCookies` and `CookiesT` to allow `ObeliskWidget`s to access cookies during static and "hydrated" DOM rendering.
