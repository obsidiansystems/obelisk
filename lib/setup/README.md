# obelisk-setup

Cabal `Setup.hs` hooks and the `obelisk-host` executable for Obelisk projects.
The plain Cabal hooks and native Sandstone host preparation share one
implementation in `Obelisk.Setup.Host`.

## Modules

### `Obelisk.Setup.Host`

Reusable host orchestration:

- `HostLayout` and `defaultHostLayout` describe the project's data, static, and
  frontend build directories.
- `HostPlan` covers static generation, frontend cross-builds with optimization,
  and backend data linking.
- `prepareStatic` runs `static/generate`, hashes the output, and writes
  `Obelisk.Generated.Static`.
- `buildFrontend`, `assembleFrontend`, and `prepareFrontend` handle the
  frontend. They cross-compile WASM or GHCJS, extract JSFFI bindings, copy the
  bootstrap and WASI shims, optionally optimize WASM, and link `frontend/data`.
- `linkStaticAssets`, `linkFrontendAssets`, and `linkBackend` create idempotent
  relative symlinks for the in-tree development data directories.
- `runHostPlan` runs static generation before cross-builds, then writes the data
  symlinks. It clears `CABAL_BUILD_BACKEND` before child work.
- `validateStaticModule` checks that host preparation supplied the generated
  module.
- `hostPrepared` is true only when an install-builder wrapper sets
  `OBELISK_SANDSTONE_HOST_PREPARED=1`.

### `Obelisk.Setup.Static`

The pre-build hook runs static generation and manifest generation through
`Obelisk.Setup.Host` on the host. It also links backend assets there. Under
`OBELISK_SANDSTONE_HOST_PREPARED=1`, the hook does not repeat host work. The
hook-only trigger contains no generated module. The separate Simple package
compiles the manifest supplied before source snapshotting.

### `Obelisk.Setup.Frontend.{Wasm,Js}`

The build hook cross-compiles the frontend in a background thread while the
wrapper package compiles. It then assembles and links the bundle through
`Obelisk.Setup.Host`. Under `OBELISK_SANDSTONE_HOST_PREPARED=1`, it only runs
the normal wrapper package build.

### `Obelisk.Setup.Backend`

Projects that still build `backend` as a custom package can use this
compatibility hook. It delegates `backend/data` linking to
`Obelisk.Setup.Host`. The skeleton's `backend` is `build-type: Simple`. The
static and frontend hook host paths provide those links.

### `Obelisk.Setup.Utils`

Shared utilities:

- `findProjectRoot` and `findProjectRootMaybe` search from the current
  directory upward for `cabal.project`.
- `symlink` and `symlinkRelative` create symlinks idempotently. They remove
  stale links and skip existing real directories.
- `crossCabalArgs`, `optLevelFlags`, and `strip`

## Executable

`obelisk-host` is native-only and performs host work before a native Sandstone
build:

```text
obelisk-host prepare --project-root PATH \
  [--static] \
  [--frontend wasm|js --optimization 0|1|2] \
  [--link-backend]
```

The tool runs static generation before frontend cross-builds, then writes the
data symlinks. It clears `CABAL_BUILD_BACKEND` before running child processes.
The Wasm dispatcher sets its own backend for the cross-build.

## Usage

Add `obelisk-setup` to your package's `custom-setup` dependencies:

```cabal
build-type: Custom

custom-setup
  setup-depends:
    base >= 4.7 && < 5,
    Cabal >= 3.0 && < 4,
    obelisk-setup
```

Then write a one-line `Setup.hs`:

```haskell
import Obelisk.Setup.Frontend.Wasm (main)
```

Use `Obelisk.Setup.Frontend.Js` for GHCJS, `Obelisk.Setup.Static` for static
generation, and `Obelisk.Setup.Backend` only for custom backend packages.
