# The cross LLVM wrappers splice the versioned scope, not the
# `llvmPackages` alias. Override that scope so both the target packages and
# the Wasm stdenv's C++ compiler use the rebuilt runtime.
final: prev:
let
  pic = _: llvmPrev: {
    libcxx =
      if llvmPrev.stdenv.hostPlatform.isWasm
      then llvmPrev.libcxx.overrideAttrs (old: {
        # libcxx and libcxxabi are targets in this single runtimes build.
        # Initializing every target's POSITION_INDEPENDENT_CODE property makes
        # both static archives PIC before libcxxabi is merged into libc++.a.
        cmakeFlags = old.cmakeFlags ++ [
          (final.lib.cmakeBool "CMAKE_POSITION_INDEPENDENT_CODE" true)
        ];
      })
      else llvmPrev.libcxx;
  };

  # haskell.nix calls final.llvmPackages_21.override for its Wasm source
  # patches. overrideScope alone would discard that overridable interface.
  override = args: (prev.llvmPackages_21.override args).overrideScope pic;
in {
  llvmPackages_21 = final.lib.makeOverridable
    (final.lib.mirrorFunctionArgs prev.llvmPackages_21.override override)
    { };
}
