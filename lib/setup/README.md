# obelisk-setup

Cabal `Setup.hs` hooks and the `obelisk-host` executable for Obelisk projects.
All host-side orchestration lives in `Obelisk.Setup.Host` so the plain Cabal
hooks and native Sandstone host preparation use one implementation.

## Modules

### `Obelisk.Setup.Host`

Reusable host orchestration:

- `HostLayout` / `defaultHostLayout` -- the project's data, static, and
  frontend build directories
- `HostPlan` -- static generation, frontend cross-builds with optimization,
  and backend data linking
- `prepareStatic` -- runs `static/generate`, hashes the output, and writes
  `Obelisk.Generated.Static`
- `buildFrontend` / `assembleFrontend` / `prepareFrontend` -- cross-compiles
  the WASM or GHCJS frontend, extracts JSFFI bindings, copies the bootstrap and
  WASI shims, optionally optimizes WASM, and links `frontend/data`
- `linkStaticAssets` / `linkFrontendAssets` / `linkBackend` -- idempotent
  relative symlinks for the in-tree development data directories
- `runHostPlan` -- runs static generation before cross-builds, then writes the
  data symlinks; clears `CABAL_BUILD_BACKEND` before child work
- `validateStaticModule` -- checks that host preparation supplied the
  generated module
- `hostPrepared` -- true only when `OBELISK_SANDSTONE_HOST_PREPARED=1` is
  explicitly set by an install-builder wrapper

### `Obelisk.Setup.Static`

Pre-build hook that runs static generation and manifest generation through
`Obelisk.Setup.Host` on the host, and links backend assets there too. Under
`OBELISK_SANDSTONE_HOST_PREPARED=1` it does not repeat host work. The hook-only
trigger contains no generated module; the separate Simple package compiles
the manifest supplied before source snapshotting.

### `Obelisk.Setup.Frontend.{Wasm,Js}`

Build hook that cross-compiles the frontend in a background thread while the
wrapper package compiles, then assembles and links the bundle through
`Obelisk.Setup.Host`. Under `OBELISK_SANDSTONE_HOST_PREPARED=1` it only runs
the normal wrapper package build.

### `Obelisk.Setup.Backend`

Compatibility hook for projects that still build `backend` as a custom
package. It delegates `backend/data` linking to `Obelisk.Setup.Host`; the
skeleton's `backend` is `build-type: Simple` and gets those links from the
static and frontend hook host paths.

### `Obelisk.Setup.Utils`

Shared utilities:

- `findProjectRoot` / `findProjectRootMaybe` -- walks up from the current
  directory to find `cabal.project`
- `symlink` / `symlinkRelative` -- idempotent symlink creation (removes stale
  links, skips existing real directories)
- `crossCabalArgs` / `optLevelFlags` / `strip`

## Executable

`obelisk-host` is native-only and stages host work before a native Sandstone
build:

```text
obelisk-host prepare --project-root PATH \
  [--static] \
  [--frontend wasm|js --optimization 0|1|2] \
  [--link-backend]
```

Static generation runs before frontend cross-builds, and data symlinks are
written afterwards. The tool clears `CABAL_BUILD_BACKEND` before running child
processes; the Wasm dispatcher sets its own backend for the cross-build.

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
