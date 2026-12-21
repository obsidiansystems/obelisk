# nix-haskell module that wires obelisk overrides into a project.
# Declares `obelisk.packages`, `obelisk.static`, `obelisk.frontend.js`, and `obelisk.frontend.wasm` options;
# `obelisk.frontend.target` selects which pipeline feeds the backend.
{ config, options, lib, pkgs, system, nix-haskell-patches, ... }:

let obeliskLib = import ./lib.nix {
      inherit system;
      inputs = config.inputs;
    };

    perDriver = obeliskLib.perDriver config;

    # The active driver's config namespace. Both drivers declare
    # `cross-exe` and `cross-compiler`.
    driverConfig = config.${config.obelisk.driver};

    assets = import ./assets.nix { nixpkgs = pkgs; };

    rawStatic = config.obelisk.static.path;

    # Hash and copy static files into a flat directory with cache-busting names.
    hashedStatic = if rawStatic != null
      then pkgs.runCommand "hashed-static" {
        LANG = "en_US.UTF-8";
        LOCALE_ARCHIVE = "${pkgs.glibcLocales}/lib/locale/locale-archive";
      } ''
        ${perDriver obeliskLib.obelisk-asset-manifest-generate} --module-only ${rawStatic} "$TMPDIR" Obelisk.Generated.Static $out
      ''
      else null;

    static = config.obelisk.static.compressed;

    frontendJs = config.obelisk.frontend.js.package;

    frontendWasm = config.obelisk.frontend.wasm.package;

    jsOptimization = config.obelisk.frontend.js.optimization;

    wasmOptimization = config.obelisk.frontend.wasm.optimization;

    # Select which frontend pipeline feeds the backend based on target.
    frontendOutput =
      if config.obelisk.frontend.target == "wasm"
      then { inherit (config.obelisk.frontend.wasm) optimized compressed; }
      else { inherit (config.obelisk.frontend.js) optimized compressed; };

    compressedFrontendJs = frontendOutput.compressed;

    names = config.obelisk.packages;

in {
  imports = [
    (import "${nix-haskell-patches}/js/splitmix" { drivers = [ "haskell-nix" ]; })
    (import "${nix-haskell-patches}/wasm/jsaddle-wasm" { })
  ];

  options.obelisk = {
    static = {
      path = lib.mkOption {
        type = lib.types.nullOr (lib.types.either lib.types.path lib.types.package);
        default = null;
        description = "Static assets path or derivation.";
        example = lib.literalExpression "import ./static { inherit pkgs; }";
      };

      compress = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Whether to compress static assets with zopfli/gzip.";
        example = false;
      };

      compressed = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        # Skip in nix-shell to avoid triggering asset generation.
        #
        # The pipeline must run over the *raw* tree: mkAssets serves each input
        # file under both its original name (an uncacheable redirect) and its
        # hashed name (immutable). The app references hashed names (via
        # Obelisk.Generated.Static, which hashes identically), so feeding the
        # already-hashed tree here would demote every URL the app emits to a
        # no-store redirect, defeating browser caching entirely.
        default = if lib.inNixShell then null
          else if rawStatic == null then null
          else if config.obelisk.static.compress
            then assets.mkAssets rawStatic
            else assets.mkAssetsWith assets.noEncodings rawStatic;
        defaultText = lib.literalExpression "assets.mkAssets rawStatic";
        description = "Static assets preprocessed for obelisk-asset-serve-wai, with optional compression.";
        example = lib.literalExpression ''pkgs.runCommand "static" {} "cp -r ''${./static-prebuilt} $out"'';
      };
    };

    config.path = lib.mkOption {
      type = lib.types.nullOr lib.types.path;
      default = null;
      description = ''
        Project config directory (with common/, frontend/, backend/ subtrees).
        Its common/ and frontend/ subtrees are bundled into the production
        server as public configs; backend/ is never bundled (it may hold
        secrets; supply those to the running server at runtime).
      '';
      example = lib.literalExpression "./config";
    };

    # The project's own packages, by the names their cabal files give them.
    packages =
      let str = args: lib.mkOption ({ type = lib.types.str; } // args);
      in {
        common.name = str {
          default = "common";
          description = "Name of the package shared by the frontend and the backend.";
        };

        common.dir = str {
          default = "common";
          description = "Directory of the common package, relative to the project root.";
        };

        frontend.name = str {
          default = "frontend";
          description = "Name of the frontend package.";
        };

        frontend.dir = str {
          default = "frontend";
          description = "Directory of the frontend package, relative to the project root.";
        };

        frontend.exe = str {
          default = names.frontend.name;
          defaultText = lib.literalExpression "config.obelisk.packages.frontend.name";
          description = "Executable of the frontend package that is cross-compiled to JS or WASM.";
          example = "app";
        };

        frontend-js.name = str {
          default = "${names.frontend.name}-js";
          defaultText = lib.literalExpression ''"''${config.obelisk.packages.frontend.name}-js"'';
          description = "Name of the package that carries the GHCJS frontend build.";
        };

        frontend-wasm.name = str {
          default = "${names.frontend.name}-wasm";
          defaultText = lib.literalExpression ''"''${config.obelisk.packages.frontend.name}-wasm"'';
          description = "Name of the package that carries the WASM frontend build.";
        };

        backend.name = str {
          default = "backend";
          description = "Name of the backend package.";
          example = "my-app-backend";
        };

        backend.dir = str {
          default = "backend";
          description = "Directory of the backend package, relative to the project root.";
          example = "server";
        };

        backend.exe = str {
          default = names.backend.name;
          defaultText = lib.literalExpression "config.obelisk.packages.backend.name";
          description = "Executable of the backend package that serves the app.";
          example = "server";
        };
      };

    driver = lib.mkOption {
      type = lib.types.enum [ "haskell-nix" "nixpkgs" ];
      default = "haskell-nix";
      description = ''
        The nix-haskell driver the project is built with. The nixpkgs driver
        has no wasm compiler of its own. It reaches the wasm target only
        through a ghc-wasm-meta bindist.
      '';
      example = "nixpkgs";
    };

    frontend.target = lib.mkOption {
      type = lib.types.enum [ "js" "wasm" ];
      default = perDriver { haskell-nix = "wasm"; nixpkgs = "js"; };
      defaultText = lib.literalExpression ''perDriver { haskell-nix = "wasm"; nixpkgs = "js"; }'';
      description = "Frontend compilation target.";
      example = "js";
    };

    frontend.js = {
      package = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        # Skip in nix-shell to avoid triggering cross-compilation builds.
        default = if lib.inNixShell then null
          else driverConfig.cross-exe { platform = "ghcjs"; package = names.frontend.name; exe = names.frontend.exe; };
        defaultText = lib.literalExpression ''cross-exe { platform = "ghcjs"; package = config.obelisk.packages.frontend.name; exe = config.obelisk.packages.frontend.exe; }'';
        description = "GHCJS-compiled frontend derivation.";
        example = lib.literalExpression ''config.haskell-nix.cross-exe { platform = "ghcjs"; package = "admin"; exe = "admin"; }'';
      };

      optimization = {
        enable = lib.mkOption {
          inherit (options.closure-compiler.enable) type default;
          description = "Whether to run closure-compiler on frontend JS.";
          example = false;
        };

        level = lib.mkOption {
          inherit (options.closure-compiler.level) type default;
          description = "Closure-compiler optimization level.";
          example = "SIMPLE";
        };

        externs = lib.mkOption {
          inherit (options.closure-compiler.externs) type default;
          description = "Files passed as --externs. The jsexe's own all.externs.js goes first.";
          example = lib.literalExpression "[ ./externs.js ]";
        };

        extraFlags = lib.mkOption {
          inherit (options.closure-compiler.extraFlags) type;
          default = [];
          description = "Flags added after the flags closure-compiler declares.";
          example = [ "--formatting PRETTY_PRINT" ];
        };
      };

      optimized = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default =
          if frontendJs == null then null
          else config.js-optimize {
            platform = "ghcjs";
            package = names.frontend.name;
            exe = names.frontend.exe;
            jsexe = "${frontendJs}/bin/${names.frontend.exe}.jsexe";
          };
        defaultText = lib.literalExpression ''js-optimize { jsexe = "''${package}/bin/''${config.obelisk.packages.frontend.exe}.jsexe"; }'';
        description = "Closure-compiled frontend jsexe.";
        example = lib.literalExpression ''config.js-optimize { platform = "ghcjs"; package = "admin"; exe = "admin"; jsexe = "''${adminJs}/bin/admin.jsexe"; }'';
      };

      compress = lib.mkOption {
        type = lib.types.bool;
        default = config.obelisk.static.compress;
        description = "Whether to compress frontend JS with brotli/gzip.";
        example = false;
      };

      compressed = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default =
          let jsexe = config.obelisk.frontend.js.optimized;
          in if jsexe == null then null
            else if config.obelisk.frontend.js.compress
            then assets.mkAssets jsexe
            else assets.mkAssetsWith assets.noEncodings jsexe;
        defaultText = lib.literalExpression "assets.mkAssets optimized";
        description = "Compressed frontend jsexe for obelisk-asset-serve-wai.";
        example = lib.literalExpression "assets.mkAssetsWith assets.noEncodings config.obelisk.frontend.js.optimized";
      };
    };

    frontend.wasm = {
      package = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        # Skip in nix-shell to avoid triggering cross-compilation builds.
        default = if lib.inNixShell then null
          else driverConfig.cross-exe { platform = "wasi32"; package = names.frontend.name; exe = names.frontend.exe; };
        defaultText = lib.literalExpression ''cross-exe { platform = "wasi32"; package = config.obelisk.packages.frontend.name; exe = config.obelisk.packages.frontend.exe; }'';
        description = "WASM-compiled frontend derivation.";
        example = lib.literalExpression ''config.haskell-nix.cross-exe { platform = "wasi32"; package = "admin"; exe = "admin"; }'';
      };

      optimization = {
        enable = lib.mkOption {
          inherit (options.wasm-opt.enable) type default;
          description = "Whether to run wasm-opt on frontend WASM.";
          example = false;
        };

        level = lib.mkOption {
          inherit (options.wasm-opt.level) type default;
          description = "wasm-opt optimization level (-O).";
          example = "z";
        };

        extraFlags = lib.mkOption {
          inherit (options.wasm-opt.extraFlags) type default;
          description = "Flags passed to wasm-opt after the level. They replace the declared flags.";
          example = [ "--converge" ];
        };
      };

      optimized = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default =
          let wasmBin = "${frontendWasm}/bin/${names.frontend.exe}.wasm";

              # wasm-optimize copies the binary when the optimizer is off.
              optimizedWasm = config.wasm-optimize {
                platform = "wasi32";
                package = names.frontend.name;
                exe = names.frontend.exe;
                wasm = wasmBin;
              };

              # The bindings come from the linked binary, not the optimized one.
              jsffi = config.wasm-jsffi {
                ghc = driverConfig.cross-compiler "wasi32";
                wasm = wasmBin;
              };

          in if frontendWasm == null then null
            else pkgs.runCommand "frontend.jsexe.wasm" {} ''
              mkdir -p $out
              cp ${optimizedWasm} $out/frontend.wasm
              cp ${jsffi} $out/ghc_wasm_jsffi.js
              cp ${../lib/setup/data/shim.js} $out/all.js
              cp ${obeliskLib.wasi-shim}/dist/*.js $out/
              mv $out/index.js $out/wasi-shim.js
            '';
        defaultText = lib.literalExpression "wasm-optimize and wasm-jsffi, with the wasi shim";
        description = "Optimized WASM frontend jsexe directory.";
        example = lib.literalExpression ''pkgs.runCommand "frontend.jsexe.wasm" {} "cp -r ''${./dist-wasm} $out"'';
      };

      compress = lib.mkOption {
        type = lib.types.bool;
        default = config.obelisk.static.compress;
        description = "Whether to compress frontend WASM with brotli/gzip.";
        example = false;
      };

      compressed = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default =
          let jsexe = config.obelisk.frontend.wasm.optimized;
          in if jsexe == null then null
            else if config.obelisk.frontend.wasm.compress
            then assets.mkAssets jsexe
            else assets.mkAssetsWith assets.noEncodings jsexe;
        defaultText = lib.literalExpression "assets.mkAssets optimized";
        description = "Compressed WASM frontend for obelisk-asset-serve-wai.";
        example = lib.literalExpression "assets.mkAssetsWith assets.noEncodings config.obelisk.frontend.wasm.optimized";
      };
    };
  };

  config = {
    _module.args.obeliskLib = obeliskLib;

    overlays = [
      (final: prev: {
        inputs.pkgs = prev.inputs.pkgs.appendOverlays (builtins.attrValues (import ./overlays.nix));
      })
    ];

    inherit (obeliskLib) extraCabalProject;
    # source-repository-packages disabled; using optional-packages in cabal.project instead.
    # inherit (obeliskLib) source-repository-packages;

    optimizations.all = lib.mkDefault true;

    # The obelisk options give the bundle optimizers their top layer. A
    # project can still set any field directly, at any layer.
    closure-compiler = {
      enable = lib.mkDefault jsOptimization.enable;
      level = lib.mkDefault jsOptimization.level;
      externs = lib.mkDefault jsOptimization.externs;

      # This value replaces the declared flags, and the obelisk option adds
      # to them. The declaration therefore goes first.
      extraFlags = lib.mkDefault
        (options.closure-compiler.extraFlags.default ++ jsOptimization.extraFlags);
    };

    wasm-opt = {
      enable = lib.mkDefault wasmOptimization.enable;
      level = lib.mkDefault wasmOptimization.level;
      extraFlags = lib.mkDefault wasmOptimization.extraFlags;
    };

    # The name puts a bundle on the tree. For a javascript target, the
    # haskell.nix driver also installs <exe>.jsexe.
    packages.${names.frontend.name}.components.exes.${names.frontend.exe} = {};

    haskell-nix.overrides = [
      (obeliskLib.mkBuildTypeOverride names).haskell-nix
      (obeliskLib.frontendDataOverride.haskell-nix { static = hashedStatic; compressedStatic = static; inherit names; })
      (obeliskLib.backendDataOverride.haskell-nix {
        static = hashedStatic;
        compressedStatic = static;
        frontendJs = frontendOutput.optimized;
        inherit compressedFrontendJs names;
      })
      (obeliskLib.staticManifestOverride.haskell-nix { static = rawStatic; })
    ];

    nixpkgs.packages = lib.mkMerge [
      (obeliskLib.mkBuildTypeOverride names).nixpkgs
      (obeliskLib.frontendDataOverride.nixpkgs { static = hashedStatic; compressedStatic = static; inherit names; })
      (obeliskLib.backendDataOverride.nixpkgs {
        static = hashedStatic;
        compressedStatic = static;
        frontendJs = frontendOutput.optimized;
        inherit compressedFrontendJs names;
      })
      (obeliskLib.staticManifestOverride.nixpkgs { static = rawStatic; })
      {
        # without a solver, the arch-conditional flag stanzas of cabal.project
        # cannot be followed; assign the flags for this driver directly
        reflex-dom.flags = {
          use-warp = true;
          webkit2gtk = false;
        };
      }
    ];

    # The `if !(arch(javascript) || arch(wasm32))` stanza of cabal.project,
    # restated for the driver that cannot read it. The warp backend brings
    # in basement, whose cbits recognize no wasi target and stop the build.
    # A platform states the flag over the driver-wide value above.
    nixpkgs.platforms.wasi32.packages.reflex-dom.flags.use-warp = lib.mkDefault false;

    # the nixpkgs driver does not interpret the `packages:` field of
    # cabal.project; the skeleton layout every obelisk project starts from.
    # The directories come from `obelisk.packages`, unless the project sets
    # a package's subdir.
    nixpkgs.options.packages =
      let packages = config.nixpkgs.options.packages;
      in {
        ${names.common.name}.subdir = lib.mkDefault names.common.dir;
        ${names.frontend.name}.subdir = lib.mkDefault names.frontend.dir;
        ${names.backend.name}.subdir = lib.mkDefault names.backend.dir;
        ${names.frontend-js.name}.subdir = lib.mkDefault "${packages.${names.frontend.name}.subdir}/js";
        ${names.frontend-wasm.name}.subdir = lib.mkDefault "${packages.${names.frontend.name}.subdir}/wasm";
        obelisk-generated-static.subdir = lib.mkDefault "static/generated";
        obelisk-generated-static-custom.subdir = lib.mkDefault "${packages.obelisk-generated-static.subdir}/custom";
      };

    shell.nativeBuildInputs = [
      (pkgs.writeShellApplication {
        name = "ob-run";
        runtimeInputs = [ pkgs.inotify-tools ];
        text = builtins.readFile ../scripts/ob-run;
      })
      (pkgs.writeShellApplication {
        name = "ob-repl";
        text = builtins.readFile ../scripts/ob-repl;
      })
      (pkgs.writeShellApplication {
        name = "ob-watch";
        runtimeInputs = [ pkgs.haskellPackages.ghcid ];
        text = builtins.readFile ../scripts/ob-watch;
      })
      (pkgs.writeShellApplication {
        name = "ob-hoogle";
        text = builtins.readFile ../scripts/ob-hoogle;
      })
      (pkgs.writeShellApplication {
        name = "ob-deploy";
        runtimeInputs = [ pkgs.openssh ];
        text = builtins.readFile ../scripts/ob-deploy;
      })
      (pkgs.writeShellApplication {
        name = "ob-init";
        runtimeInputs = [ pkgs.git ];
        text = builtins.readFile ../scripts/ob-init;
      })
    ];

    shell.shellHook = ''
      export OBELISK_WASI_SHIM="${obeliskLib.wasi-shim}"
      export OBELISK_SKELETON="${obeliskLib.skeleton}"
      # Where `ob-init --link` points deps/obelisk: this working tree, so a
      # linked scaffold tracks it. The skeleton above is a store copy of
      # skeleton/ alone, so ob-init cannot derive obelisk from its parent.
      export OBELISK_SRC="${toString obeliskLib.src}"
      # The package names ob-run, ob-repl, ob-watch and the cabal Setup.hs
      # hooks build, from `obelisk.packages`.
      export OBELISK_COMMON_PACKAGE="${names.common.name}"
      export OBELISK_FRONTEND_PACKAGE="${names.frontend.name}"
      export OBELISK_FRONTEND_EXE="${names.frontend.exe}"
      export OBELISK_BACKEND_PACKAGE="${names.backend.name}"
      export OBELISK_BACKEND_EXE="${names.backend.exe}"
      # The directories ob-run watches, from `obelisk.packages`.
      export OBELISK_COMMON_DIR="${names.common.dir}"
      export OBELISK_FRONTEND_DIR="${names.frontend.dir}"
      export OBELISK_BACKEND_DIR="${names.backend.dir}"

      echo ""
      echo "=== ob-run ==="
      echo ""
      ob-run --help
      echo ""
      echo "=== ob-repl ==="
      echo ""
      ob-repl --help
      echo ""
      echo "=== ob-watch ==="
      echo ""
      ob-watch --help
      echo ""
      echo "=== ob-hoogle ==="
      echo ""
      ob-hoogle --help
      echo ""
      echo "=== ob-deploy ==="
      echo ""
      ob-deploy --help
      echo ""
      echo "=== ob-init ==="
      echo ""
      ob-init --help
      echo ""

      export HOOGLE_PIDFILE="''${TMPDIR:-/tmp}/ob-hoogle.pid"
      HOOGLE_REFSFILE="''${TMPDIR:-/tmp}/ob-hoogle.refs"
      echo $$ >> "$HOOGLE_REFSFILE"
      _obelisk_stop_hoogle() {
        sed -i "/^$$\$/d" "$HOOGLE_REFSFILE"
        if [ ! -s "$HOOGLE_REFSFILE" ] && [ -f "$HOOGLE_PIDFILE" ]; then
          kill "$(cat "$HOOGLE_PIDFILE")" 2>/dev/null
          rm -f "$HOOGLE_PIDFILE" "$HOOGLE_REFSFILE"
        fi
      }
      # Keep the EXIT trap that is already set: direnv exports the
      # environment of the shell from its own EXIT trap, so replacing it
      # leaves a direnv environment without the shell. `trap -p` prints the
      # trap as: trap -- 'COMMAND' EXIT.
      _obelisk_save_exit_trap() {
        eval "set -- $(trap -p EXIT)"
        _obelisk_previous_exit_trap=''${3:-}
      }
      _obelisk_save_exit_trap
      trap '_obelisk_stop_hoogle; eval "$_obelisk_previous_exit_trap"' EXIT
    '';
  };
}
